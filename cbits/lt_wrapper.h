/*
 * lt_wrapper.h — thin C ABI over libtorrent-rasterbar's C++ API.
 *
 * libtorrent 2.x ships no C API, so cbits/lt_wrapper.cpp wraps the C++
 * API in extern "C" functions for the Haskell FFI layer
 * (FMS.Modules.Torrent.FFI). See docs/libtorrent-integration.org.
 *
 * Conventions:
 *  - lt_session_t is an opaque handle; create with lt_session_create,
 *    destroy with lt_session_destroy (the Haskell side attaches it as a
 *    ForeignPtr finalizer).
 *  - Functions returning char* allocate with malloc; free them with
 *    lt_free_string. lt_last_error returns a thread-local buffer that
 *    must NOT be freed.
 *  - int-returning operations: 0 = success, 1 = torrent not found,
 *    -1 = error (details in lt_last_error).
 *  - No C++ exception ever crosses this boundary.
 */
#ifndef FMS_LT_WRAPPER_H
#define FMS_LT_WRAPPER_H

#ifdef __cplusplus
extern "C" {
#endif

typedef struct lt_session_s lt_session_t;

/*
 * Read-only torrent status snapshot. The layout is mirrored by the
 * Storable instance in FMS.Modules.Torrent.FFI; lt_wrapper.cpp enforces
 * it with static_asserts. Field order/sizes are chosen so the struct
 * has no internal padding on LP64 platforms (48 + 512 + 1024 = 1584,
 * which is 8-aligned for the doubles).
 */
typedef struct lt_status_s {
  char info_hash[48];    /* hex SHA-1 (40 chars) + NUL, padded           */
  char name[512];        /* torrent name ("" until metadata is fetched)  */
  char save_path[1024];  /* download directory                           */
  double progress;       /* 0.0 .. 1.0                                   */
  double total_done;     /* bytes downloaded (wanted files)              */
  double total_size;     /* bytes wanted (total_wanted)                  */
  int state;             /* libtorrent torrent_status::state_t (1..7)    */
  int download_rate;     /* payload bytes/sec                            */
  int upload_rate;       /* payload bytes/sec                            */
  int num_seeds;
  int num_peers;
  int eta;               /* seconds, -1 = unknown                        */
} lt_status_t;

/* Session lifecycle. download_dir is the default save path; listen_port
 * <= 0 or >= 65536 falls back to 6881. Returns NULL on failure. */
lt_session_t* lt_session_create(const char* download_dir, int listen_port);
void lt_session_destroy(lt_session_t* s);

/* Add a magnet URI. save_path may be NULL (uses the session default).
 * Returns a malloc'd hex info-hash string, or NULL on failure. Adding a
 * duplicate magnet succeeds and returns the existing torrent's hash. */
char* lt_add_magnet(lt_session_t* s, const char* magnet, const char* save_path);

/* Number of torrents in the session. */
int lt_torrent_count(lt_session_t* s);

/* Snapshot all torrents. On success returns a malloc'd array of
 * *out_count entries (always non-NULL, even for 0 torrents) — free it
 * with lt_free_torrents. Returns NULL on failure. Also drains the
 * session alert queue so it cannot grow unbounded. */
lt_status_t* lt_get_torrents(lt_session_t* s, int* out_count);
void lt_free_torrents(lt_status_t* arr);

/* Snapshot one torrent by hex info-hash into *out.
 * 0 = ok, 1 = not found, -1 = error. */
int lt_get_torrent(lt_session_t* s, const char* info_hash, lt_status_t* out);

/* Per-torrent operations by hex info-hash. 0/1/-1 as above. */
int lt_pause_torrent(lt_session_t* s, const char* info_hash);
int lt_resume_torrent(lt_session_t* s, const char* info_hash);
int lt_remove_torrent(lt_session_t* s, const char* info_hash, int delete_files);
int lt_force_reannounce(lt_session_t* s, const char* info_hash);

/* Session settings. Rate limits are bytes/sec; <= 0 means unlimited. */
int lt_set_rate_limits(lt_session_t* s, int download_bps, int upload_bps);
int lt_set_dht(lt_session_t* s, int enable);

/* Thread-local description of the last failure ("" if none). The
 * returned pointer is valid until the next failing call on the same
 * thread; do NOT free it. */
const char* lt_last_error(void);

/* Free a malloc'd string returned by this library (e.g. lt_add_magnet). */
void lt_free_string(char* s);

#ifdef __cplusplus
}
#endif

#endif /* FMS_LT_WRAPPER_H */