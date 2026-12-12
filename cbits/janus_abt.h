#ifndef JANUS_ABT_H
#define JANUS_ABT_H

#include <stddef.h>
#include <stdint.h>

typedef void (*janus_abt_worker_fn)(int32_t worker_id, int64_t chunk_lo, int64_t chunk_hi, void *ctx);

/* CUDA-compatible 3D grid / block / thread coordinates for Argobots ULT grids. */
typedef struct janus_abt_dim3 {
  uint32_t x;
  uint32_t y;
  uint32_t z;
} janus_abt_dim3;

typedef struct janus_abt_grid_config {
  janus_abt_dim3 gridDim;
  janus_abt_dim3 blockDim;
  size_t shared_mem_bytes;
} janus_abt_grid_config;

typedef struct janus_abt_thread_ctx {
  janus_abt_dim3 blockIdx;
  janus_abt_dim3 blockDim;
  janus_abt_dim3 threadIdx;
  janus_abt_dim3 gridDim;
  uint32_t warp_size;
  uint32_t lane_id;
  uint32_t warp_id;
  uint32_t _pad0;
  uint8_t *shared_mem;
  void *warp_buf;
  void *warp_barrier;
  void *block_barrier;
  void *grid_barrier;
} janus_abt_thread_ctx;

typedef void (*janus_abt_grid_fn)(const janus_abt_thread_ctx *tctx, void *ctx);

int janus_abt_init(int num_xstreams);
void janus_abt_finalize(void);
int janus_abt_set_num_xstreams(int num_xstreams);
int janus_abt_num_xstreams(void);
void janus_abt_parallel_for(int64_t lo, int64_t hi, int64_t min_grain, void *ctx, janus_abt_worker_fn worker);
void janus_abt_launch_grid(const janus_abt_grid_config *cfg, void *ctx, janus_abt_grid_fn kernel);
void janus_abt_sync_warp(const janus_abt_thread_ctx *tctx);
void janus_abt_sync_block(const janus_abt_thread_ctx *tctx);
void janus_abt_sync_grid(const janus_abt_thread_ctx *tctx);
uint64_t janus_abt_get_grid_launch_count(void);
void janus_abt_reset_grid_launch_count(void);
uint64_t janus_abt_get_pfor_launch_count(void);
void janus_abt_reset_pfor_launch_count(void);
uint64_t janus_abt_get_thread_grid_launch_count(void);
uint64_t janus_abt_get_thread_pfor_launch_count(void);
int janus_abt_query_libdir(char *buf, int cap);
void *janus_abt_scratch_acquire(size_t bytes);
void janus_abt_scratch_release(void *ptr);

#endif /* JANUS_ABT_H */
