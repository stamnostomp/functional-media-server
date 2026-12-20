// lt_wrapper.cpp — thin extern "C" wrapper around libtorrent-rasterbar.
//
// Phases 1-2 of docs/libtorrent-integration.org: session lifecycle,
// magnet/.torrent add, status polling, rate limits, listen port, session
// stats, trackers, and storage moves for the Haskell FFI layer. Built
// against the pinned libtorrent 2.0 series (nixpkgs
// libtorrent-rasterbar-2_0_x, v2.0.15). libtorrent 2.x has no C API,
// hence this wrapper.
//
// Rules:
//  - No C++ exception may cross the extern "C" boundary: every function
//    catches everything and reports via lt_last_error / return codes.
//  - Returned strings are malloc'd (free with lt_free_string).
//  - lt_status_t / lt_session_stats_t layouts are contractually shared
//    with the Haskell Storable instances in FMS.Modules.Torrent.FFI;
//    the static_asserts below fail the build if they ever drift.
//  - No lt::aux::* internals (phase 1 build lesson): public API + std
//    only. session_status/session::status() are ABI-1-only in 2.0.x, so
//    session stats go through post_session_stats()/session_stats_alert.

#include "lt_wrapper.h"

#include <libtorrent/add_torrent_params.hpp>
#include <libtorrent/alert.hpp>
#include <libtorrent/alert_types.hpp>
#include <libtorrent/announce_entry.hpp>
#include <libtorrent/error_code.hpp>
#include <libtorrent/magnet_uri.hpp>
#include <libtorrent/session.hpp>
#include <libtorrent/session_params.hpp>
#include <libtorrent/session_stats.hpp>
#include <libtorrent/settings_pack.hpp>
#include <libtorrent/sha1_hash.hpp>
#include <libtorrent/storage_defs.hpp>
#include <libtorrent/torrent_flags.hpp>
#include <libtorrent/torrent_handle.hpp>
#include <libtorrent/torrent_info.hpp>
#include <libtorrent/torrent_status.hpp>

#include <algorithm>
#include <cctype>
#include <chrono>
#include <cstddef>
#include <cstdint>
#include <cstdlib>
#include <cstring>
#include <exception>
#include <memory>
#include <string>
#include <thread>
#include <vector>

namespace lt = libtorrent;

// ---------------------------------------------------------------------------
// Layout contract with FMS.Modules.Torrent.FFI (Storable LtStatus).
// ---------------------------------------------------------------------------
static_assert(sizeof(int) == 4, "lt_status_t assumes 32-bit int");
static_assert(sizeof(double) == 8, "lt_status_t assumes 64-bit double");
static_assert(sizeof(lt_status_t) == 1632, "lt_status_t size drifted from Haskell Storable instance");
static_assert(offsetof(lt_status_t, info_hash) == 0, "lt_status_t.info_hash offset drifted");
static_assert(offsetof(lt_status_t, name) == 48, "lt_status_t.name offset drifted");
static_assert(offsetof(lt_status_t, save_path) == 560, "lt_status_t.save_path offset drifted");
static_assert(offsetof(lt_status_t, progress) == 1584, "lt_status_t.progress offset drifted");
static_assert(offsetof(lt_status_t, total_done) == 1592, "lt_status_t.total_done offset drifted");
static_assert(offsetof(lt_status_t, total_size) == 1600, "lt_status_t.total_size offset drifted");
static_assert(offsetof(lt_status_t, state) == 1608, "lt_status_t.state offset drifted");
static_assert(offsetof(lt_status_t, download_rate) == 1612, "lt_status_t.download_rate offset drifted");
static_assert(offsetof(lt_status_t, upload_rate) == 1616, "lt_status_t.upload_rate offset drifted");
static_assert(offsetof(lt_status_t, num_seeds) == 1620, "lt_status_t.num_seeds offset drifted");
static_assert(offsetof(lt_status_t, num_peers) == 1624, "lt_status_t.num_peers offset drifted");
static_assert(offsetof(lt_status_t, eta) == 1628, "lt_status_t.eta offset drifted");

// Layout contract with FMS.Modules.Torrent.FFI (Storable LtSessionStats).
static_assert(sizeof(lt_session_stats_t) == 40, "lt_session_stats_t size drifted from Haskell Storable instance");
static_assert(offsetof(lt_session_stats_t, total_download) == 0, "lt_session_stats_t.total_download offset drifted");
static_assert(offsetof(lt_session_stats_t, total_upload) == 8, "lt_session_stats_t.total_upload offset drifted");
static_assert(offsetof(lt_session_stats_t, download_rate) == 16, "lt_session_stats_t.download_rate offset drifted");
static_assert(offsetof(lt_session_stats_t, upload_rate) == 20, "lt_session_stats_t.upload_rate offset drifted");
static_assert(offsetof(lt_session_stats_t, num_peers) == 24, "lt_session_stats_t.num_peers offset drifted");
static_assert(offsetof(lt_session_stats_t, num_torrents) == 28, "lt_session_stats_t.num_torrents offset drifted");
static_assert(offsetof(lt_session_stats_t, dht_nodes) == 32, "lt_session_stats_t.dht_nodes offset drifted");
static_assert(offsetof(lt_session_stats_t, dht_torrents) == 36, "lt_session_stats_t.dht_torrents offset drifted");

struct lt_session_s {
  std::unique_ptr<lt::session> session;
  std::string save_path;
};

namespace {

thread_local std::string g_last_error;

void set_error(std::string const& msg) { g_last_error = msg; }

// malloc'd copy of a std::string (caller frees with lt_free_string).
char* dup_string(std::string const& s) {
  char* p = static_cast<char*>(std::malloc(s.size() + 1));
  if (p != nullptr) std::memcpy(p, s.c_str(), s.size() + 1);
  return p;
}

// Truncation-safe copy into a fixed-size NUL-terminated field.
void copy_field(char* dst, std::size_t cap, std::string const& src) {
  std::size_t const n = std::min(src.size(), cap - 1);
  std::memcpy(dst, src.data(), n);
  dst[n] = '\0';
}

// Hex SHA-1 of a handle (v1 hash; truncated v2 hash for v2-only torrents).
// Manual hex encoding avoids relying on libtorrent internal span/to_hex APIs.
std::string info_hash_hex(lt::torrent_handle const& h) {
  lt::sha1_hash const ih = h.info_hash();
  static const char hexdigits[] = "0123456789abcdef";
  std::string result;
  result.reserve(40);
  for (int i = 0; i < 20; ++i) {
    unsigned char byte = static_cast<unsigned char>(ih.data()[i]);
    result += hexdigits[(byte >> 4) & 0x0f];
    result += hexdigits[byte & 0x0f];
  }
  return result;
}

// Find a torrent by hex info-hash (case-insensitive). Linear scan is fine
// at media-server scale and avoids parsing hex back into sha1_hash.
lt::torrent_handle find_handle(lt_session_t* s, char const* hash) {
  if (hash == nullptr) return lt::torrent_handle{};
  std::string want(hash);
  std::transform(want.begin(), want.end(), want.begin(),
                 [](unsigned char c) { return static_cast<char>(std::tolower(c)); });
  for (lt::torrent_handle const& h : s->session->get_torrents()) {
    if (h.is_valid() && info_hash_hex(h) == want) return h;
  }
  return lt::torrent_handle{};
}

void fill_status(lt_status_t* out, lt::torrent_handle const& h) {
  // status() defaults to status_flags_t::all(), which includes name and
  // save_path queries.
  lt::torrent_status const st = h.status();
  std::memset(out, 0, sizeof(*out));
  copy_field(out->info_hash, sizeof(out->info_hash), info_hash_hex(h));
  copy_field(out->name, sizeof(out->name), st.name);
  copy_field(out->save_path, sizeof(out->save_path), st.save_path);
  out->progress = static_cast<double>(st.progress);
  out->total_done = static_cast<double>(st.total_done);
  out->total_size = static_cast<double>(st.total_wanted);
  out->state = static_cast<int>(st.state);
  out->download_rate = st.download_payload_rate;
  out->upload_rate = st.upload_payload_rate;
  out->num_seeds = st.num_seeds;
  out->num_peers = st.num_peers;
  out->eta = -1;
  if (st.download_payload_rate > 0 && st.total_wanted > st.total_wanted_done) {
    out->eta = static_cast<int>((st.total_wanted - st.total_wanted_done)
                                / st.download_payload_rate);
  }
}

}  // namespace

extern "C" {

lt_session_t* lt_session_create(char const* download_dir, int listen_port) {
  try {
    lt::settings_pack pack;
    int const port = (listen_port > 0 && listen_port < 65536) ? listen_port : 6881;
    std::string const interfaces =
        "0.0.0.0:" + std::to_string(port) + ",[::]:" + std::to_string(port);
    pack.set_str(lt::settings_pack::listen_interfaces, interfaces);
    // Sensible defaults for running behind gluetun (VPN): DHT on, port
    // mapping off (the VPN forwards the port), encryption preferred.
    pack.set_bool(lt::settings_pack::enable_dht, true);
    pack.set_bool(lt::settings_pack::enable_upnp, false);
    pack.set_bool(lt::settings_pack::enable_natpmp, false);
    pack.set_int(lt::settings_pack::out_enc_policy, lt::settings_pack::pe_enabled);
    pack.set_int(lt::settings_pack::in_enc_policy, lt::settings_pack::pe_enabled);
    // Only error alerts: we poll status directly, and an unconsumed alert
    // queue would grow without bound. lt_get_torrents drains it anyway.
    pack.set_int(lt::settings_pack::alert_mask,
                 static_cast<int>(lt::alert_category::error));

    lt::session_params params;
    params.settings = std::move(pack);
    std::unique_ptr<lt_session_s> s(new lt_session_s());
    s->session.reset(new lt::session(params));
    s->save_path = (download_dir != nullptr && download_dir[0] != '\0')
                       ? download_dir
                       : ".";
    return s.release();
  } catch (std::exception const& e) {
    set_error(std::string("lt_session_create: ") + e.what());
    return nullptr;
  } catch (...) {
    set_error("lt_session_create: unknown exception");
    return nullptr;
  }
}

void lt_session_destroy(lt_session_t* s) {
  if (s == nullptr) return;
  try {
    // ~session() stops the network threads and may block briefly.
    delete s;
  } catch (...) {
    // Never let an exception escape into the Haskell RTS / GC finalizer.
  }
}

char* lt_add_magnet(lt_session_t* s, char const* magnet, char const* save_path) {
  if (s == nullptr || magnet == nullptr) {
    set_error("lt_add_magnet: null argument");
    return nullptr;
  }
  try {
    lt::error_code ec;
    lt::add_torrent_params atp = lt::parse_magnet_uri(magnet, ec);
    if (ec) {
      set_error("lt_add_magnet: parse_magnet_uri: " + ec.message());
      return nullptr;
    }
    atp.save_path = (save_path != nullptr && save_path[0] != '\0')
                        ? save_path
                        : s->save_path;
    lt::torrent_handle const h = s->session->add_torrent(atp, ec);
    if (ec) {
      set_error("lt_add_magnet: add_torrent: " + ec.message());
      return nullptr;
    }
    char* result = dup_string(info_hash_hex(h));
    if (result == nullptr) set_error("lt_add_magnet: out of memory");
    return result;
  } catch (std::exception const& e) {
    set_error(std::string("lt_add_magnet: ") + e.what());
    return nullptr;
  } catch (...) {
    set_error("lt_add_magnet: unknown exception");
    return nullptr;
  }
}

char* lt_add_torrent_file(lt_session_t* s, char const* path, char const* save_path) {
  if (s == nullptr || path == nullptr) {
    set_error("lt_add_torrent_file: null argument");
    return nullptr;
  }
  try {
    lt::error_code ec;
    lt::torrent_info const ti(path, ec);
    if (ec) {
      set_error("lt_add_torrent_file: torrent_info: " + ec.message());
      return nullptr;
    }
    lt::add_torrent_params atp;
    atp.ti = std::make_shared<lt::torrent_info>(ti);
    atp.save_path = (save_path != nullptr && save_path[0] != '\0')
                        ? save_path
                        : s->save_path;
    lt::torrent_handle const h = s->session->add_torrent(atp, ec);
    if (ec) {
      set_error("lt_add_torrent_file: add_torrent: " + ec.message());
      return nullptr;
    }
    char* result = dup_string(info_hash_hex(h));
    if (result == nullptr) set_error("lt_add_torrent_file: out of memory");
    return result;
  } catch (std::exception const& e) {
    set_error(std::string("lt_add_torrent_file: ") + e.what());
    return nullptr;
  } catch (...) {
    set_error("lt_add_torrent_file: unknown exception");
    return nullptr;
  }
}

int lt_torrent_count(lt_session_t* s) {
  if (s == nullptr) return 0;
  try {
    int n = 0;
    for (lt::torrent_handle const& h : s->session->get_torrents()) {
      if (h.is_valid()) ++n;
    }
    return n;
  } catch (...) {
    return 0;
  }
}

lt_status_t* lt_get_torrents(lt_session_t* s, int* out_count) {
  if (out_count != nullptr) *out_count = 0;
  if (s == nullptr) {
    set_error("lt_get_torrents: null session");
    return nullptr;
  }
  try {
    // Drain the alert queue so it cannot grow without bound while we
    // poll status instead of consuming alerts.
    std::vector<lt::alert*> alerts;
    s->session->pop_alerts(&alerts);

    std::vector<lt_status_t> statuses;
    for (lt::torrent_handle const& h : s->session->get_torrents()) {
      if (!h.is_valid()) continue;
      lt_status_t st;
      fill_status(&st, h);
      statuses.push_back(st);
    }
    // Always return a non-NULL allocation on success so that NULL
    // unambiguously means error (malloc(0) may legitimately be NULL).
    std::size_t const alloc_n = std::max<std::size_t>(statuses.size(), 1);
    lt_status_t* arr =
        static_cast<lt_status_t*>(std::malloc(sizeof(lt_status_t) * alloc_n));
    if (arr == nullptr) {
      set_error("lt_get_torrents: out of memory");
      return nullptr;
    }
    if (!statuses.empty()) {
      std::memcpy(arr, statuses.data(), sizeof(lt_status_t) * statuses.size());
    }
    if (out_count != nullptr) *out_count = static_cast<int>(statuses.size());
    return arr;
  } catch (std::exception const& e) {
    set_error(std::string("lt_get_torrents: ") + e.what());
    return nullptr;
  } catch (...) {
    set_error("lt_get_torrents: unknown exception");
    return nullptr;
  }
}

void lt_free_torrents(lt_status_t* arr) { std::free(arr); }

int lt_get_torrent(lt_session_t* s, char const* info_hash, lt_status_t* out) {
  if (s == nullptr || out == nullptr) {
    set_error("lt_get_torrent: null argument");
    return -1;
  }
  try {
    lt::torrent_handle const h = find_handle(s, info_hash);
    if (!h.is_valid()) return 1;
    fill_status(out, h);
    return 0;
  } catch (std::exception const& e) {
    set_error(std::string("lt_get_torrent: ") + e.what());
    return -1;
  } catch (...) {
    set_error("lt_get_torrent: unknown exception");
    return -1;
  }
}

int lt_pause_torrent(lt_session_t* s, char const* info_hash) {
  if (s == nullptr) {
    set_error("lt_pause_torrent: null session");
    return -1;
  }
  try {
    lt::torrent_handle const h = find_handle(s, info_hash);
    if (!h.is_valid()) return 1;
    // Clear auto_managed too, so the queue manager cannot auto-resume a
    // manually paused torrent ("force stopped" in libtorrent terms).
    h.unset_flags(lt::torrent_flags::auto_managed);
    h.set_flags(lt::torrent_flags::paused);
    return 0;
  } catch (std::exception const& e) {
    set_error(std::string("lt_pause_torrent: ") + e.what());
    return -1;
  } catch (...) {
    set_error("lt_pause_torrent: unknown exception");
    return -1;
  }
}

int lt_resume_torrent(lt_session_t* s, char const* info_hash) {
  if (s == nullptr) {
    set_error("lt_resume_torrent: null session");
    return -1;
  }
  try {
    lt::torrent_handle const h = find_handle(s, info_hash);
    if (!h.is_valid()) return 1;
    h.unset_flags(lt::torrent_flags::paused);
    h.set_flags(lt::torrent_flags::auto_managed);
    return 0;
  } catch (std::exception const& e) {
    set_error(std::string("lt_resume_torrent: ") + e.what());
    return -1;
  } catch (...) {
    set_error("lt_resume_torrent: unknown exception");
    return -1;
  }
}

int lt_remove_torrent(lt_session_t* s, char const* info_hash, int delete_files) {
  if (s == nullptr) {
    set_error("lt_remove_torrent: null session");
    return -1;
  }
  try {
    lt::torrent_handle const h = find_handle(s, info_hash);
    if (!h.is_valid()) return 1;
    s->session->remove_torrent(
        h, delete_files ? lt::session::delete_files : lt::remove_flags_t{});
    return 0;
  } catch (std::exception const& e) {
    set_error(std::string("lt_remove_torrent: ") + e.what());
    return -1;
  } catch (...) {
    set_error("lt_remove_torrent: unknown exception");
    return -1;
  }
}

int lt_force_reannounce(lt_session_t* s, char const* info_hash) {
  if (s == nullptr) {
    set_error("lt_force_reannounce: null session");
    return -1;
  }
  try {
    lt::torrent_handle const h = find_handle(s, info_hash);
    if (!h.is_valid()) return 1;
    h.force_reannounce();
    return 0;
  } catch (std::exception const& e) {
    set_error(std::string("lt_force_reannounce: ") + e.what());
    return -1;
  } catch (...) {
    set_error("lt_force_reannounce: unknown exception");
    return -1;
  }
}

int lt_torrent_set_trackers(lt_session_t* s, char const* info_hash,
                            char const* const* trackers, int count) {
  if (s == nullptr) {
    set_error("lt_torrent_set_trackers: null session");
    return -1;
  }
  if (count < 0 || (count > 0 && trackers == nullptr)) {
    set_error("lt_torrent_set_trackers: bad tracker array");
    return -1;
  }
  try {
    lt::torrent_handle const h = find_handle(s, info_hash);
    if (!h.is_valid()) return 1;
    for (int i = 0; i < count; ++i) {
      if (trackers[i] == nullptr || trackers[i][0] == '\0') continue;
      // add_tracker is additive: existing trackers are kept and
      // duplicates are ignored by libtorrent.
      h.add_tracker(lt::announce_entry(std::string(trackers[i])));
    }
    return 0;
  } catch (std::exception const& e) {
    set_error(std::string("lt_torrent_set_trackers: ") + e.what());
    return -1;
  } catch (...) {
    set_error("lt_torrent_set_trackers: unknown exception");
    return -1;
  }
}

int lt_torrent_move_storage(lt_session_t* s, char const* info_hash,
                            char const* new_path) {
  if (s == nullptr || new_path == nullptr || new_path[0] == '\0') {
    set_error("lt_torrent_move_storage: null argument");
    return -1;
  }
  try {
    lt::torrent_handle const h = find_handle(s, info_hash);
    if (!h.is_valid()) return 1;
    // Default move_flags_t::always_replace_files: the move proceeds
    // asynchronously on libtorrent's disk thread.
    h.move_storage(new_path);
    return 0;
  } catch (std::exception const& e) {
    set_error(std::string("lt_torrent_move_storage: ") + e.what());
    return -1;
  } catch (...) {
    set_error("lt_torrent_move_storage: unknown exception");
    return -1;
  }
}

int lt_set_rate_limits(lt_session_t* s, int download_bps, int upload_bps) {
  if (s == nullptr) {
    set_error("lt_set_rate_limits: null session");
    return -1;
  }
  try {
    lt::settings_pack pack;
    // libtorrent: 0 = unlimited.
    pack.set_int(lt::settings_pack::download_rate_limit,
                 download_bps > 0 ? download_bps : 0);
    pack.set_int(lt::settings_pack::upload_rate_limit,
                 upload_bps > 0 ? upload_bps : 0);
    s->session->apply_settings(pack);
    return 0;
  } catch (std::exception const& e) {
    set_error(std::string("lt_set_rate_limits: ") + e.what());
    return -1;
  } catch (...) {
    set_error("lt_set_rate_limits: unknown exception");
    return -1;
  }
}

int lt_set_dht(lt_session_t* s, int enable) {
  if (s == nullptr) {
    set_error("lt_set_dht: null session");
    return -1;
  }
  try {
    lt::settings_pack pack;
    pack.set_bool(lt::settings_pack::enable_dht, enable != 0);
    s->session->apply_settings(pack);
    return 0;
  } catch (std::exception const& e) {
    set_error(std::string("lt_set_dht: ") + e.what());
    return -1;
  } catch (...) {
    set_error("lt_set_dht: unknown exception");
    return -1;
  }
}

int lt_set_upload_limit(lt_session_t* s, int upload_bps) {
  if (s == nullptr) {
    set_error("lt_set_upload_limit: null session");
    return -1;
  }
  try {
    lt::settings_pack pack;
    // libtorrent: 0 = unlimited.
    pack.set_int(lt::settings_pack::upload_rate_limit,
                 upload_bps > 0 ? upload_bps : 0);
    s->session->apply_settings(pack);
    return 0;
  } catch (std::exception const& e) {
    set_error(std::string("lt_set_upload_limit: ") + e.what());
    return -1;
  } catch (...) {
    set_error("lt_set_upload_limit: unknown exception");
    return -1;
  }
}

int lt_set_download_limit(lt_session_t* s, int download_bps) {
  if (s == nullptr) {
    set_error("lt_set_download_limit: null session");
    return -1;
  }
  try {
    lt::settings_pack pack;
    // libtorrent: 0 = unlimited.
    pack.set_int(lt::settings_pack::download_rate_limit,
                 download_bps > 0 ? download_bps : 0);
    s->session->apply_settings(pack);
    return 0;
  } catch (std::exception const& e) {
    set_error(std::string("lt_set_download_limit: ") + e.what());
    return -1;
  } catch (...) {
    set_error("lt_set_download_limit: unknown exception");
    return -1;
  }
}

int lt_set_listen_port(lt_session_t* s, int port) {
  if (s == nullptr) {
    set_error("lt_set_listen_port: null session");
    return -1;
  }
  if (port <= 0 || port >= 65536) {
    set_error("lt_set_listen_port: port out of range (1-65535): "
              + std::to_string(port));
    return -1;
  }
  try {
    lt::settings_pack pack;
    std::string const interfaces =
        "0.0.0.0:" + std::to_string(port) + ",[::]:" + std::to_string(port);
    pack.set_str(lt::settings_pack::listen_interfaces, interfaces);
    s->session->apply_settings(pack);
    return 0;
  } catch (std::exception const& e) {
    set_error(std::string("lt_set_listen_port: ") + e.what());
    return -1;
  } catch (...) {
    set_error("lt_set_listen_port: unknown exception");
    return -1;
  }
}

int lt_get_session_stats(lt_session_t* s, lt_session_stats_t* out) {
  if (s == nullptr || out == nullptr) {
    set_error("lt_get_session_stats: null argument");
    return -1;
  }
  try {
    // Metric indices are constant for a given libtorrent version;
    // resolve them once (thread-safe static init). -1 = metric absent.
    static int const idx_recv = lt::find_metric_idx("net.recv_payload_bytes");
    static int const idx_sent = lt::find_metric_idx("net.sent_payload_bytes");
    static int const idx_peers = lt::find_metric_idx("peer.num_peers_connected");
    static int const idx_dht_nodes = lt::find_metric_idx("dht.dht_nodes");
    static int const idx_dht_torrents = lt::find_metric_idx("dht.dht_torrents");

    // session_stats_alert bypasses the alert_mask filter (it is only
    // posted in response to this call), so the error-only mask from
    // lt_session_create needs no change.
    s->session->post_session_stats();

    // Wait for the alert, copying the counters out immediately: alert
    // pointers are invalidated by the next pop_alerts call.
    std::vector<std::int64_t> counters;
    bool got = false;
    auto const deadline =
        std::chrono::steady_clock::now() + std::chrono::seconds(2);
    while (!got) {
      std::vector<lt::alert*> alerts;
      s->session->pop_alerts(&alerts);
      for (lt::alert* a : alerts) {
        if (lt::session_stats_alert const* sa =
                lt::alert_cast<lt::session_stats_alert>(a)) {
          auto const c = sa->counters();
          counters.assign(c.begin(), c.end());
          got = true;
        }
      }
      if (got) break;
      if (std::chrono::steady_clock::now() >= deadline) {
        set_error("lt_get_session_stats: timed out waiting for session_stats_alert");
        return -1;
      }
      std::this_thread::sleep_for(std::chrono::milliseconds(5));
    }

    auto value = [&counters](int idx) -> std::int64_t {
      if (idx < 0 || static_cast<std::size_t>(idx) >= counters.size()) return 0;
      return counters[static_cast<std::size_t>(idx)];
    };

    std::memset(out, 0, sizeof(*out));
    out->total_download = static_cast<double>(value(idx_recv));
    out->total_upload = static_cast<double>(value(idx_sent));
    out->num_peers = static_cast<int>(value(idx_peers));
    out->dht_nodes = static_cast<int>(value(idx_dht_nodes));
    out->dht_torrents = static_cast<int>(value(idx_dht_torrents));

    // Rates and torrent count: the stats metrics have no rate gauges,
    // so sum the per-torrent payload rates synchronously.
    int n = 0;
    for (lt::torrent_handle const& h : s->session->get_torrents()) {
      if (!h.is_valid()) continue;
      ++n;
      lt::torrent_status const st = h.status();
      out->download_rate += st.download_payload_rate;
      out->upload_rate += st.upload_payload_rate;
    }
    out->num_torrents = n;
    return 0;
  } catch (std::exception const& e) {
    set_error(std::string("lt_get_session_stats: ") + e.what());
    return -1;
  } catch (...) {
    set_error("lt_get_session_stats: unknown exception");
    return -1;
  }
}

char const* lt_last_error(void) { return g_last_error.c_str(); }

void lt_free_string(char* s) { std::free(s); }

}  // extern "C"