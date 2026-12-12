#define _GNU_SOURCE
#include "janus_abt.h"
#include <abt.h>
#include <dlfcn.h>
#include <pthread.h>
#include <sched.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>

#if defined(__x86_64__) || defined(__i386__)
#include <immintrin.h>
#define JANUS_CPU_PAUSE() _mm_pause()
#else
#define JANUS_CPU_PAUSE() __asm__ __volatile__("" ::: "memory")
#endif

#define JANUS_ABT_MAX_XSTREAMS 128
#define JANUS_SPIN_IDLE_ITERS 15000
#define JANUS_SCRATCH_MAX_SLOTS 128
#define JANUS_SCRATCH_MAX_CACHED_BYTES (64ULL * 1024ULL * 1024ULL)
#define JANUS_ABT_DEFAULT_ULT_STACK_BYTES (256ULL * 1024ULL)
#define JANUS_ABT_WARP_SIZE 32u
#define JANUS_ABT_WARP_BUF_BYTES 512u
#define JANUS_ABT_BARRIER_SPIN_ITERS 256

typedef struct {
  int32_t worker_id;
  int64_t lo;
  int64_t hi;
  void *ctx;
  janus_abt_worker_fn worker;
} janus_abt_chunk_arg;

/* Cache-line-isolated hybrid spin-before-wait worker slot for sub-microsecond
   top-level parallel_for barriers without burning idle CPU. */
typedef struct __attribute__((aligned(64))) {
  uint64_t seq;          /* atomic: odd = work ready, even = done */
  int32_t worker_id;
  int64_t lo;
  int64_t hi;
  void *ctx;
  janus_abt_worker_fn worker;
  int sleeping;          /* atomic: 1 if parked in pthread_cond_wait */
  int shutdown;          /* atomic: 1 on teardown */
  int cpu_id;
  int core_key;
  int started;
  pthread_mutex_t mu;
  pthread_cond_t cv;
  pthread_t thread;
} janus_spin_slot;

static pthread_mutex_t g_abt_mutex = PTHREAD_MUTEX_INITIALIZER;
static int g_abt_initialized = 0;
static int g_num_xstreams = 1;  /* total xstreams including primary ES 0 */
static int g_num_workers = 1;   /* logical parallelism exposed (physical cores by default) */
static ABT_xstream g_xstreams[JANUS_ABT_MAX_XSTREAMS];
static ABT_pool g_pools[JANUS_ABT_MAX_XSTREAMS];
static ABT_sched g_scheds[JANUS_ABT_MAX_XSTREAMS];
static ABT_thread_attr g_grid_ult_attr = ABT_THREAD_ATTR_NULL;
static int g_xstream_cpu[JANUS_ABT_MAX_XSTREAMS];
static int g_xstream_core_key[JANUS_ABT_MAX_XSTREAMS];
static int g_cpu_core_key[1024];
static int g_cpu_core_key_init = 0;

static uint64_t g_grid_launch_count = 0;
static uint64_t g_pfor_launch_count = 0;
static _Thread_local uint64_t t_grid_launch_count = 0;
static _Thread_local uint64_t t_pfor_launch_count = 0;
static _Thread_local uint64_t *t_parent_pfor_counter = NULL;
static int64_t g_active_grid_ults = 0;

static janus_spin_slot g_spin_slots[JANUS_ABT_MAX_XSTREAMS];
static int g_spin_count = 0;
static int g_spin_pool_busy = 0;
static _Thread_local int t_in_spin_worker = 0;

/* Persistent 64-byte-aligned scratch buffer pool to eliminate per-call
   mmap/munmap soft page faults for BLIS packing panels. */
typedef struct {
  void *ptr;
  size_t cap;
  int in_use;
} janus_scratch_slot;

static pthread_mutex_t g_scratch_mutex = PTHREAD_MUTEX_INITIALIZER;
static janus_scratch_slot g_scratch_slots[JANUS_SCRATCH_MAX_SLOTS];

void *janus_abt_scratch_acquire(size_t bytes) {
  size_t req = (bytes == 0) ? 64u : ((bytes + 63u) & ~(size_t)63u);
  if (req > JANUS_SCRATCH_MAX_CACHED_BYTES) {
    return aligned_alloc(64u, req);
  }
  pthread_mutex_lock(&g_scratch_mutex);
  int best_idx = -1;
  size_t best_cap = (size_t)-1;
  int empty_idx = -1;
  int evict_idx = -1;
  for (int i = 0; i < JANUS_SCRATCH_MAX_SLOTS; ++i) {
    if (g_scratch_slots[i].in_use) continue;
    if (g_scratch_slots[i].ptr == NULL) {
      if (empty_idx < 0) empty_idx = i;
    } else if (g_scratch_slots[i].cap >= req) {
      if (g_scratch_slots[i].cap < best_cap) {
        best_cap = g_scratch_slots[i].cap;
        best_idx = i;
      }
    } else {
      if (evict_idx < 0) evict_idx = i;
    }
  }
  if (best_idx >= 0) {
    g_scratch_slots[best_idx].in_use = 1;
    void *p = g_scratch_slots[best_idx].ptr;
    pthread_mutex_unlock(&g_scratch_mutex);
    return p;
  }
  int slot_idx = (empty_idx >= 0) ? empty_idx : evict_idx;
  if (slot_idx >= 0) {
    void *old_ptr = g_scratch_slots[slot_idx].ptr;
    g_scratch_slots[slot_idx].ptr = NULL;
    g_scratch_slots[slot_idx].cap = 0;
    g_scratch_slots[slot_idx].in_use = 1;
    pthread_mutex_unlock(&g_scratch_mutex);
    if (old_ptr != NULL) {
      free(old_ptr);
    }
    void *p = aligned_alloc(64u, req);
    pthread_mutex_lock(&g_scratch_mutex);
    if (p != NULL) {
      g_scratch_slots[slot_idx].ptr = p;
      g_scratch_slots[slot_idx].cap = req;
      g_scratch_slots[slot_idx].in_use = 1;
    } else {
      g_scratch_slots[slot_idx].in_use = 0;
    }
    pthread_mutex_unlock(&g_scratch_mutex);
    return p;
  }
  pthread_mutex_unlock(&g_scratch_mutex);
  return aligned_alloc(64u, req);
}

void janus_abt_scratch_release(void *ptr) {
  if (ptr == NULL) return;
  pthread_mutex_lock(&g_scratch_mutex);
  for (int i = 0; i < JANUS_SCRATCH_MAX_SLOTS; ++i) {
    if (g_scratch_slots[i].ptr == ptr) {
      g_scratch_slots[i].in_use = 0;
      pthread_mutex_unlock(&g_scratch_mutex);
      return;
    }
  }
  pthread_mutex_unlock(&g_scratch_mutex);
  free(ptr);
}

static int read_sysfs_int(const char *path, int fallback) {
  FILE *f = fopen(path, "r");
  if (!f) return fallback;
  int v = fallback;
  if (fscanf(f, "%d", &v) != 1) v = fallback;
  fclose(f);
  return v;
}

/* Build a physical-core-first CPU ordering from the process's affinity mask so
   worker threads cover all distinct physical cores first (avoiding SMT
   hyperthread collisions on L1/L2 caches and FMA execution ports).
   Returns total available CPUs and writes distinct physical core count to *out_phys. */
static int build_physical_core_order(int *out_cpus, int *out_keys, int max_out, int *out_phys) {
  cpu_set_t mask;
  CPU_ZERO(&mask);
  int have_mask = (sched_getaffinity(0, sizeof(mask), &mask) == 0);
  long nprocs = sysconf(_SC_NPROCESSORS_ONLN);
  int limit = (nprocs > 0 && nprocs < 1024) ? (int)nprocs : 64;

  int avail_cpus[1024];
  int avail_keys[1024];
  int n_avail = 0;
  for (int c = 0; c < limit; ++c) {
    if (have_mask && !CPU_ISSET(c, &mask)) continue;
    char pbuf[128];
    snprintf(pbuf, sizeof(pbuf), "/sys/devices/system/cpu/cpu%d/topology/physical_package_id", c);
    int pkg = read_sysfs_int(pbuf, 0);
    snprintf(pbuf, sizeof(pbuf), "/sys/devices/system/cpu/cpu%d/topology/core_id", c);
    int cid = read_sysfs_int(pbuf, c);
    int key = (pkg << 16) | (cid & 0xffff);
    g_cpu_core_key[c] = key;
    avail_cpus[n_avail] = c;
    avail_keys[n_avail] = key;
    n_avail++;
  }
  g_cpu_core_key_init = 1;

  int used[1024];
  memset(used, 0, sizeof(used));
  int count = 0;

  /* Pass 1: one logical CPU per distinct physical core */
  for (int i = 0; i < n_avail && count < max_out; ++i) {
    int key = avail_keys[i];
    int seen = 0;
    for (int j = 0; j < count; ++j) {
      if (out_keys[j] == key) { seen = 1; break; }
    }
    if (!seen) {
      out_cpus[count] = avail_cpus[i];
      out_keys[count] = key;
      used[i] = 1;
      count++;
    }
  }
  if (out_phys) *out_phys = (count > 0) ? count : 1;
  /* Pass 2: remaining SMT sibling CPUs */
  for (int i = 0; i < n_avail && count < max_out; ++i) {
    if (!used[i]) {
      out_cpus[count] = avail_cpus[i];
      out_keys[count] = avail_keys[i];
      count++;
    }
  }
  return count;
}

static void *spin_worker_main(void *raw) {
  janus_spin_slot *slot = (janus_spin_slot *)raw;
  t_in_spin_worker = 1;
  if (slot->cpu_id >= 0) {
    cpu_set_t set;
    CPU_ZERO(&set);
    CPU_SET(slot->cpu_id, &set);
    (void)pthread_setaffinity_np(pthread_self(), sizeof(set), &set);
  }

  uint64_t expected = 1;
  for (;;) {
    int ready = 0;
    for (int spin = 0; spin < JANUS_SPIN_IDLE_ITERS; ++spin) {
      if (__atomic_load_n(&slot->seq, __ATOMIC_ACQUIRE) == expected) {
        ready = 1;
        break;
      }
      if (__atomic_load_n(&slot->shutdown, __ATOMIC_ACQUIRE)) {
        return NULL;
      }
      JANUS_CPU_PAUSE();
    }
    if (!ready) {
      pthread_mutex_lock(&slot->mu);
      __atomic_store_n(&slot->sleeping, 1, __ATOMIC_SEQ_CST);
      while (__atomic_load_n(&slot->seq, __ATOMIC_SEQ_CST) != expected &&
             !__atomic_load_n(&slot->shutdown, __ATOMIC_SEQ_CST)) {
        pthread_cond_wait(&slot->cv, &slot->mu);
      }
      __atomic_store_n(&slot->sleeping, 0, __ATOMIC_RELEASE);
      pthread_mutex_unlock(&slot->mu);
      if (__atomic_load_n(&slot->shutdown, __ATOMIC_ACQUIRE) &&
          __atomic_load_n(&slot->seq, __ATOMIC_ACQUIRE) != expected) {
        return NULL;
      }
    }
    slot->worker(slot->worker_id, slot->lo, slot->hi, slot->ctx);
    __atomic_store_n(&slot->seq, expected + 1, __ATOMIC_RELEASE);
    expected += 2;
  }
}

static void teardown_spin_pool_locked(void) {
  int cnt = g_spin_count;
  for (int i = 0; i < cnt; ++i) {
    if (!g_spin_slots[i].started) continue;
    pthread_mutex_lock(&g_spin_slots[i].mu);
    __atomic_store_n(&g_spin_slots[i].shutdown, 1, __ATOMIC_RELEASE);
    pthread_cond_signal(&g_spin_slots[i].cv);
    pthread_mutex_unlock(&g_spin_slots[i].mu);
  }
  for (int i = 0; i < cnt; ++i) {
    if (!g_spin_slots[i].started) continue;
    pthread_join(g_spin_slots[i].thread, NULL);
    pthread_cond_destroy(&g_spin_slots[i].cv);
    pthread_mutex_destroy(&g_spin_slots[i].mu);
    g_spin_slots[i].started = 0;
  }
  __atomic_store_n(&g_spin_count, 0, __ATOMIC_RELEASE);
}

static void setup_spin_pool_locked(int workers, const int *cpu_order, const int *core_keys, int n_cpus) {
  int cnt = (workers < JANUS_ABT_MAX_XSTREAMS) ? workers : JANUS_ABT_MAX_XSTREAMS;
  int started = 0;
  for (int i = 0; i < cnt; ++i) {
    janus_spin_slot *s = &g_spin_slots[i];
    memset(s, 0, sizeof(*s));
    s->cpu_id = (n_cpus > 0) ? cpu_order[i % n_cpus] : -1;
    s->core_key = (n_cpus > 0) ? core_keys[i % n_cpus] : -1;
    pthread_mutex_init(&s->mu, NULL);
    pthread_cond_init(&s->cv, NULL);
    if (pthread_create(&s->thread, NULL, spin_worker_main, s) == 0) {
      s->started = 1;
      started++;
    } else {
      pthread_cond_destroy(&s->cv);
      pthread_mutex_destroy(&s->mu);
      break;
    }
  }
  __atomic_store_n(&g_spin_count, started, __ATOMIC_RELEASE);
}

static int clamp_xstreams(int n) {
  if (n <= 0) {
    long procs = sysconf(_SC_NPROCESSORS_ONLN);
    n = (procs > 0) ? (int)procs : 1;
  }
  if (n < 1) n = 1;
  if (n > JANUS_ABT_MAX_XSTREAMS) n = JANUS_ABT_MAX_XSTREAMS;
  return n;
}

static void janus_abt_trampoline(void *raw) {
  janus_abt_chunk_arg *arg = (janus_abt_chunk_arg *)raw;
  arg->worker(arg->worker_id, arg->lo, arg->hi, arg->ctx);
}

static void teardown_xstreams_locked(void) {
  if (!g_abt_initialized) {
    return;
  }
  teardown_spin_pool_locked();
  int n = g_num_xstreams;
  for (int i = 1; i < n; ++i) {
    if (g_xstreams[i] != ABT_XSTREAM_NULL) {
      ABT_xstream_join(g_xstreams[i]);
      ABT_xstream_free(&g_xstreams[i]);
    }
  }
  for (int i = 0; i < n; ++i) {
    g_xstreams[i] = ABT_XSTREAM_NULL;
    g_scheds[i] = ABT_SCHED_NULL;
    g_pools[i] = ABT_POOL_NULL;
  }
  if (g_grid_ult_attr != ABT_THREAD_ATTR_NULL) {
    ABT_thread_attr_free(&g_grid_ult_attr);
    g_grid_ult_attr = ABT_THREAD_ATTR_NULL;
  }
  ABT_finalize();
  __atomic_store_n(&g_num_xstreams, 1, __ATOMIC_RELEASE);
  __atomic_store_n(&g_abt_initialized, 0, __ATOMIC_RELEASE);
}

static int setup_xstreams_locked(int requested) {
  int cpu_order[JANUS_ABT_MAX_XSTREAMS];
  int core_keys[JANUS_ABT_MAX_XSTREAMS];
  int n_phys = 1;
  int n_cpus = build_physical_core_order(cpu_order, core_keys, JANUS_ABT_MAX_XSTREAMS, &n_phys);
  int workers = (requested <= 0) ? n_phys : clamp_xstreams(requested);
  if (workers < 1) workers = 1;
  int n = (workers + 1 <= JANUS_ABT_MAX_XSTREAMS) ? (workers + 1) : JANUS_ABT_MAX_XSTREAMS;
  if (ABT_init(0, NULL) != ABT_SUCCESS) {
    return -1;
  }
  for (int i = 0; i < n; ++i) {
    g_xstreams[i] = ABT_XSTREAM_NULL;
    g_pools[i] = ABT_POOL_NULL;
    g_scheds[i] = ABT_SCHED_NULL;
    g_xstream_cpu[i] = -1;
    g_xstream_core_key[i] = -1;
  }
  for (int i = 0; i < n; ++i) {
    if (ABT_pool_create_basic(ABT_POOL_FIFO, ABT_POOL_ACCESS_MPMC, ABT_TRUE, &g_pools[i]) != ABT_SUCCESS) {
      ABT_finalize();
      return -1;
    }
  }
  for (int i = 0; i < n; ++i) {
    if (ABT_sched_create_basic(ABT_SCHED_BASIC_WAIT, 1, &g_pools[i], ABT_SCHED_CONFIG_NULL, &g_scheds[i]) != ABT_SUCCESS) {
      ABT_finalize();
      return -1;
    }
  }
  if (ABT_xstream_self(&g_xstreams[0]) != ABT_SUCCESS) {
    ABT_finalize();
    return -1;
  }
  if (ABT_xstream_set_main_sched(g_xstreams[0], g_scheds[0]) != ABT_SUCCESS) {
    ABT_finalize();
    return -1;
  }
  for (int i = 1; i < n; ++i) {
    if (ABT_xstream_create(g_scheds[i], &g_xstreams[i]) != ABT_SUCCESS) {
      for (int j = 1; j < i; ++j) {
        ABT_xstream_join(g_xstreams[j]);
        ABT_xstream_free(&g_xstreams[j]);
      }
      ABT_finalize();
      return -1;
    }
    if (n_cpus > 0) {
      int idx = (i - 1) % n_cpus;
      int target_cpu = cpu_order[idx];
      if (ABT_xstream_set_cpubind(g_xstreams[i], target_cpu) == ABT_SUCCESS) {
        g_xstream_cpu[i] = target_cpu;
        g_xstream_core_key[i] = core_keys[idx];
      }
    }
  }
  setup_spin_pool_locked(workers, cpu_order, core_keys, n_cpus);
  g_grid_ult_attr = ABT_THREAD_ATTR_NULL;
  if (ABT_thread_attr_create(&g_grid_ult_attr) == ABT_SUCCESS) {
    size_t stack_bytes = (size_t)JANUS_ABT_DEFAULT_ULT_STACK_BYTES;
    const char *env_stack = getenv("JANUS_ABT_ULT_STACK_BYTES");
    if (env_stack != NULL && env_stack[0] != '\0') {
      unsigned long long parsed = strtoull(env_stack, NULL, 10);
      if (parsed >= 65536ULL && parsed <= 8ULL * 1024ULL * 1024ULL) {
        stack_bytes = (size_t)parsed;
      }
    }
    ABT_thread_attr_set_stacksize(g_grid_ult_attr, stack_bytes);
  }
  __atomic_store_n(&g_num_xstreams, n, __ATOMIC_RELEASE);
  __atomic_store_n(&g_num_workers, workers, __ATOMIC_RELEASE);
  __atomic_store_n(&g_abt_initialized, 1, __ATOMIC_RELEASE);
  return workers;
}

int janus_abt_init(int num_xstreams) {
  pthread_mutex_lock(&g_abt_mutex);
  int res;
  if (g_abt_initialized) {
    res = g_num_workers;
  } else {
    res = setup_xstreams_locked(num_xstreams);
  }
  pthread_mutex_unlock(&g_abt_mutex);
  return res;
}

void janus_abt_finalize(void) {
  pthread_mutex_lock(&g_abt_mutex);
  teardown_xstreams_locked();
  pthread_mutex_unlock(&g_abt_mutex);
}

int janus_abt_set_num_xstreams(int num_xstreams) {
  int target = clamp_xstreams(num_xstreams);
  pthread_mutex_lock(&g_abt_mutex);
  if (g_abt_initialized) {
    if (g_num_workers == target) {
      pthread_mutex_unlock(&g_abt_mutex);
      return target;
    }
    /* If we already have enough dedicated xstreams alive, adjust active worker
       count atomically without tearing down ABT_finalize() across GHC threads! */
    if (target < g_num_xstreams) {
      __atomic_store_n(&g_num_workers, target, __ATOMIC_RELEASE);
      pthread_mutex_unlock(&g_abt_mutex);
      return target;
    }
    teardown_xstreams_locked();
  }
  int res = setup_xstreams_locked(target);
  pthread_mutex_unlock(&g_abt_mutex);
  return res;
}

int janus_abt_num_xstreams(void) {
  if (!__atomic_load_n(&g_abt_initialized, __ATOMIC_ACQUIRE)) {
    janus_abt_init(0);
  }
  return __atomic_load_n(&g_num_workers, __ATOMIC_ACQUIRE);
}

void janus_abt_parallel_for(
    int64_t lo,
    int64_t hi,
    int64_t min_grain,
    void *ctx,
    janus_abt_worker_fn worker) {
  if (lo >= hi || worker == NULL) {
    return;
  }
  __atomic_add_fetch(&g_pfor_launch_count, 1ULL, __ATOMIC_RELAXED);
  __atomic_add_fetch(&t_pfor_launch_count, 1ULL, __ATOMIC_RELAXED);
  if (t_parent_pfor_counter != NULL) {
    __atomic_add_fetch(t_parent_pfor_counter, 1ULL, __ATOMIC_RELAXED);
  }
  if (!__atomic_load_n(&g_abt_initialized, __ATOMIC_ACQUIRE)) {
    if (janus_abt_init(0) <= 0) {
      worker(0, lo, hi, ctx);
      return;
    }
  }
  int64_t total = hi - lo;
  int64_t grain = (min_grain > 0) ? min_grain : 1;
  int n_es = __atomic_load_n(&g_num_xstreams, __ATOMIC_ACQUIRE);
  int n_workers = __atomic_load_n(&g_num_workers, __ATOMIC_ACQUIRE);
  if (n_workers <= 1 || n_es <= 1 || total <= grain) {
    worker(0, lo, hi, ctx);
    return;
  }
  int64_t max_chunks64 = (total + grain - 1) / grain;
  int n_chunks = (max_chunks64 < (int64_t)n_workers) ? (int)max_chunks64 : n_workers;
  if (n_chunks <= 1) {
    worker(0, lo, hi, ctx);
    return;
  }

  janus_abt_chunk_arg args[JANUS_ABT_MAX_XSTREAMS];
  int64_t base_sz = total / n_chunks;
  int64_t rem = total % n_chunks;
  int64_t cur = lo;
  for (int c = 0; c < n_chunks; ++c) {
    int64_t sz = base_sz + (c < rem ? 1 : 0);
    args[c].worker_id = (int32_t)c;
    args[c].lo = cur;
    args[c].hi = cur + sz;
    args[c].ctx = ctx;
    args[c].worker = worker;
    cur += sz;
  }

  /* Fast path: sub-microsecond hybrid spin-before-wait core-pinned worker pool
     for top-level calls (neither inside a spin worker nor inside a secondary Argobots ES). */
  int spin_cnt = __atomic_load_n(&g_spin_count, __ATOMIC_ACQUIRE);
  if (!t_in_spin_worker && spin_cnt >= n_chunks - 1) {
    int self_rank_chk = 0;
    int in_secondary_es =
        (ABT_self_get_xstream_rank(&self_rank_chk) == ABT_SUCCESS && self_rank_chk > 0);
    if (!in_secondary_es && __atomic_exchange_n(&g_spin_pool_busy, 1, __ATOMIC_ACQUIRE) == 0) {
      int caller_core = -1;
      if (g_cpu_core_key_init) {
        int cur_cpu = sched_getcpu();
        if (cur_cpu >= 0 && cur_cpu < 1024) {
          caller_core = g_cpu_core_key[cur_cpu];
        }
      }
      int sel[JANUS_ABT_MAX_XSTREAMS];
      int n_sel = 0;
      for (int i = 0; i < spin_cnt && n_sel < n_chunks - 1; ++i) {
        if (caller_core < 0 || g_spin_slots[i].core_key != caller_core) {
          sel[n_sel++] = i;
        }
      }
      for (int i = 0; i < spin_cnt && n_sel < n_chunks - 1; ++i) {
        if (caller_core >= 0 && g_spin_slots[i].core_key == caller_core) {
          sel[n_sel++] = i;
        }
      }

      uint64_t done_seq[JANUS_ABT_MAX_XSTREAMS];
      for (int c = 1; c < n_chunks; ++c) {
        janus_spin_slot *s = &g_spin_slots[sel[c - 1]];
        s->worker_id = args[c].worker_id;
        s->lo = args[c].lo;
        s->hi = args[c].hi;
        s->ctx = ctx;
        s->worker = worker;
        uint64_t cur_seq = __atomic_load_n(&s->seq, __ATOMIC_RELAXED);
        uint64_t work_seq = cur_seq + 1;
        done_seq[c] = work_seq + 1;
        __atomic_store_n(&s->seq, work_seq, __ATOMIC_SEQ_CST);
        if (__atomic_load_n(&s->sleeping, __ATOMIC_SEQ_CST)) {
          pthread_mutex_lock(&s->mu);
          pthread_cond_signal(&s->cv);
          pthread_mutex_unlock(&s->mu);
        }
      }

      /* Execute chunk 0 directly on the calling thread */
      worker(args[0].worker_id, args[0].lo, args[0].hi, ctx);

      /* Spin-wait for all dispatched workers to complete */
      for (int c = 1; c < n_chunks; ++c) {
        janus_spin_slot *s = &g_spin_slots[sel[c - 1]];
        uint64_t target = done_seq[c];
        int spins = 0;
        while (__atomic_load_n(&s->seq, __ATOMIC_ACQUIRE) != target) {
          JANUS_CPU_PAUSE();
          if (++spins >= 4096) {
            spins = 0;
            sched_yield();
          }
        }
      }
      __atomic_store_n(&g_spin_pool_busy, 0, __ATOMIC_RELEASE);
      return;
    }
  }

  /* Nested or concurrent-outer fallback: dispatch strictly across Argobots
     secondary execution streams (1..n_es-1), never onto primary ES 0. */
  ABT_thread threads[JANUS_ABT_MAX_XSTREAMS];
  for (int c = 0; c < n_chunks; ++c) {
    threads[c] = ABT_THREAD_NULL;
  }

  int self_rank = 0;
  int in_es = (ABT_self_get_xstream_rank(&self_rank) == ABT_SUCCESS && self_rank > 0);

  int caller_core = -1;
  if (!in_es && g_cpu_core_key_init) {
    int cur_cpu = sched_getcpu();
    if (cur_cpu >= 0 && cur_cpu < 1024) {
      caller_core = g_cpu_core_key[cur_cpu];
    }
  }
  int selected_pools[JANUS_ABT_MAX_XSTREAMS];
  int n_sel = 0;
  if (!in_es) {
    for (int p = 1; p < n_es && n_sel < n_chunks - 1; ++p) {
      if (caller_core < 0 || g_xstream_core_key[p] != caller_core) {
        selected_pools[n_sel++] = p;
      }
    }
    for (int p = 1; p < n_es && n_sel < n_chunks - 1; ++p) {
      if (caller_core >= 0 && g_xstream_core_key[p] == caller_core) {
        selected_pools[n_sel++] = p;
      }
    }
  }

  for (int c = 1; c < n_chunks; ++c) {
    int pool_idx = in_es
                       ? (1 + ((self_rank + c - 1) % (n_es - 1)))
                       : selected_pools[(c - 1) % n_sel];
    int rc = ABT_thread_create(
        g_pools[pool_idx],
        janus_abt_trampoline,
        &args[c],
        ABT_THREAD_ATTR_NULL,
        &threads[c]);
    if (rc != ABT_SUCCESS) {
      threads[c] = ABT_THREAD_NULL;
      worker(args[c].worker_id, args[c].lo, args[c].hi, ctx);
    }
  }

  worker(args[0].worker_id, args[0].lo, args[0].hi, ctx);

  for (int c = 1; c < n_chunks; ++c) {
    if (threads[c] != ABT_THREAD_NULL) {
      ABT_thread_free(&threads[c]);
    }
  }
}

/* ============================================================================
 * CUDA-Emulating Argobots ULT Grid Launch & Yielding Barriers
 * ============================================================================ */

static inline size_t janus_align64(size_t n) {
  return (n + 63u) & ~(size_t)63u;
}

typedef struct __attribute__((aligned(64))) janus_abt_barrier {
  uint32_t count;
  uint32_t arrived;       /* atomic */
  uint64_t gen;           /* atomic monotonic generation */
  int use_abt_barrier;
  ABT_barrier abt_bar;
} janus_abt_barrier;

static void janus_abt_barrier_init(janus_abt_barrier *b, uint32_t count, int use_abt_bar) {
  b->count = count;
  b->arrived = 0u;
  b->gen = 0ULL;
  b->use_abt_barrier = (use_abt_bar && count > 1u) ? 1 : 0;
  b->abt_bar = ABT_BARRIER_NULL;
  if (b->use_abt_barrier) {
    if (ABT_barrier_create(count, &b->abt_bar) != ABT_SUCCESS) {
      b->use_abt_barrier = 0;
      b->abt_bar = ABT_BARRIER_NULL;
    }
  }
}

static void janus_abt_barrier_destroy(janus_abt_barrier *b) {
  if (b->use_abt_barrier && b->abt_bar != ABT_BARRIER_NULL) {
    ABT_barrier_free(&b->abt_bar);
    b->abt_bar = ABT_BARRIER_NULL;
  }
}

static inline void janus_abt_barrier_wait_impl(janus_abt_barrier *b) {
  if (b == NULL || b->count <= 1u) {
    __asm__ __volatile__("" ::: "memory");
    return;
  }
  if (b->use_abt_barrier) {
    ABT_barrier_wait(b->abt_bar);
    return;
  }
  uint64_t my_gen = __atomic_load_n(&b->gen, __ATOMIC_RELAXED);
  if (__atomic_add_fetch(&b->arrived, 1u, __ATOMIC_ACQ_REL) == b->count) {
    __atomic_store_n(&b->arrived, 0u, __ATOMIC_RELAXED);
    __atomic_store_n(&b->gen, my_gen + 1ULL, __ATOMIC_RELEASE);
  } else {
    int spins = 0;
    while (__atomic_load_n(&b->gen, __ATOMIC_ACQUIRE) == my_gen) {
      if (spins < JANUS_ABT_BARRIER_SPIN_ITERS) {
        JANUS_CPU_PAUSE();
        ++spins;
      } else {
        ABT_thread_yield();
      }
    }
  }
}

void janus_abt_sync_warp(const janus_abt_thread_ctx *tctx) {
  if (tctx == NULL) {
    return;
  }
  janus_abt_barrier_wait_impl((janus_abt_barrier *)tctx->warp_barrier);
}

void janus_abt_sync_block(const janus_abt_thread_ctx *tctx) {
  if (tctx == NULL) {
    return;
  }
  janus_abt_barrier_wait_impl((janus_abt_barrier *)tctx->block_barrier);
}

void janus_abt_sync_grid(const janus_abt_thread_ctx *tctx) {
  if (tctx == NULL) {
    return;
  }
  janus_abt_barrier_wait_impl((janus_abt_barrier *)tctx->grid_barrier);
}

typedef struct janus_abt_grid_state {
  uint64_t remaining;     /* atomic */
  int done;
  int released;           /* atomic: 1 once last ULT has unlocked done_mu */
  pthread_mutex_t done_mu;
  pthread_cond_t done_cv;
  void *user_ctx;
  janus_abt_grid_fn kernel;
  uint64_t *caller_pfor_counter;
} janus_abt_grid_state;

typedef struct janus_abt_grid_ult_arg {
  janus_abt_thread_ctx tctx;
  janus_abt_grid_state *state;
} janus_abt_grid_ult_arg;

static void janus_abt_grid_trampoline(void *raw) {
  janus_abt_grid_ult_arg *arg = (janus_abt_grid_ult_arg *)raw;
  janus_abt_grid_state *st = arg->state;
  uint64_t *prev_parent = t_parent_pfor_counter;
  t_parent_pfor_counter = st->caller_pfor_counter;
  st->kernel(&arg->tctx, st->user_ctx);
  t_parent_pfor_counter = prev_parent;
  if (__atomic_sub_fetch(&st->remaining, 1ULL, __ATOMIC_ACQ_REL) == 0ULL) {
    pthread_mutex_lock(&st->done_mu);
    st->done = 1;
    pthread_cond_signal(&st->done_cv);
    pthread_mutex_unlock(&st->done_mu);
    __atomic_store_n(&st->released, 1, __ATOMIC_RELEASE);
  }
}

void janus_abt_launch_grid(
    const janus_abt_grid_config *cfg,
    void *ctx,
    janus_abt_grid_fn kernel) {
  if (cfg == NULL || kernel == NULL) {
    return;
  }
  uint32_t gx = cfg->gridDim.x;
  uint32_t gy = cfg->gridDim.y;
  uint32_t gz = cfg->gridDim.z;
  uint32_t bx = cfg->blockDim.x;
  uint32_t by = cfg->blockDim.y;
  uint32_t bz = cfg->blockDim.z;
  if (gx == 0u || gy == 0u || gz == 0u || bx == 0u || by == 0u || bz == 0u) {
    return;
  }

  __atomic_add_fetch(&g_grid_launch_count, 1ULL, __ATOMIC_RELAXED);
  __atomic_add_fetch(&t_grid_launch_count, 1ULL, __ATOMIC_RELAXED);

  uint64_t grid_size = (uint64_t)gx * (uint64_t)gy * (uint64_t)gz;
  uint64_t block_size = (uint64_t)bx * (uint64_t)by * (uint64_t)bz;
  uint64_t total_threads = grid_size * block_size;

  /* Zero-overhead serial fast path for (1,1,1) x (1,1,1) grids. */
  if (total_threads == 1ULL) {
    __attribute__((aligned(64))) uint8_t local_warp_buf[64];
    __attribute__((aligned(64))) uint8_t local_smem[4096];
    uint8_t *smem_ptr = NULL;
    int heap_smem = 0;
    if (cfg->shared_mem_bytes > 0u) {
      if (cfg->shared_mem_bytes <= sizeof(local_smem)) {
        smem_ptr = local_smem;
      } else {
        smem_ptr = (uint8_t *)janus_abt_scratch_acquire(cfg->shared_mem_bytes);
        heap_smem = 1;
      }
    }
    janus_abt_thread_ctx tctx;
    tctx.blockIdx.x = 0u;
    tctx.blockIdx.y = 0u;
    tctx.blockIdx.z = 0u;
    tctx.blockDim.x = 1u;
    tctx.blockDim.y = 1u;
    tctx.blockDim.z = 1u;
    tctx.threadIdx.x = 0u;
    tctx.threadIdx.y = 0u;
    tctx.threadIdx.z = 0u;
    tctx.gridDim.x = 1u;
    tctx.gridDim.y = 1u;
    tctx.gridDim.z = 1u;
    tctx.warp_size = 1u;
    tctx.lane_id = 0u;
    tctx.warp_id = 0u;
    tctx._pad0 = 0u;
    tctx.shared_mem = smem_ptr;
    tctx.warp_buf = (void *)local_warp_buf;
    tctx.warp_barrier = NULL;
    tctx.block_barrier = NULL;
    tctx.grid_barrier = NULL;
    kernel(&tctx, ctx);
    if (heap_smem && smem_ptr != NULL) {
      janus_abt_scratch_release(smem_ptr);
    }
    return;
  }

  if (!__atomic_load_n(&g_abt_initialized, __ATOMIC_ACQUIRE)) {
    if (janus_abt_init(0) <= 0) {
      /* Fallback if Argobots could not initialize: cannot emulate >1 thread with barriers. */
      return;
    }
  }

  int n_es = __atomic_load_n(&g_num_xstreams, __ATOMIC_ACQUIRE);
  int n_workers = __atomic_load_n(&g_num_workers, __ATOMIC_ACQUIRE);
  int avail_sec = n_es - 1;
  if (avail_sec < 1) {
    return;
  }
  int active_es = (n_workers > 0 && n_workers < avail_sec) ? n_workers : avail_sec;
  if (active_es < 1) {
    active_es = 1;
  }

  int64_t active_after = __atomic_add_fetch(&g_active_grid_ults, (int64_t)total_threads, __ATOMIC_ACQ_REL);
  int use_abt_bar = (active_after > (int64_t)active_es || total_threads > (uint64_t)active_es) ? 1 : 0;

  uint64_t warps_per_block = (block_size + (uint64_t)JANUS_ABT_WARP_SIZE - 1ULL) / (uint64_t)JANUS_ABT_WARP_SIZE;
  uint64_t total_warps = grid_size * warps_per_block;

  size_t smem_stride = (cfg->shared_mem_bytes == 0u) ? 0u : janus_align64(cfg->shared_mem_bytes);
  size_t total_smem_bytes = (size_t)grid_size * smem_stride;
  size_t warp_buf_stride = (block_size == 1ULL) ? 64u : (size_t)JANUS_ABT_WARP_BUF_BYTES;
  size_t total_warp_buf_bytes = (size_t)total_warps * warp_buf_stride;
  size_t grid_bar_bytes = janus_align64(sizeof(janus_abt_barrier));
  size_t block_bars_bytes = (block_size > 1ULL) ? janus_align64((size_t)grid_size * sizeof(janus_abt_barrier)) : 0u;
  size_t warp_bars_bytes = (block_size > 1ULL) ? janus_align64((size_t)total_warps * sizeof(janus_abt_barrier)) : 0u;
  size_t ult_args_bytes = janus_align64((size_t)total_threads * sizeof(janus_abt_grid_ult_arg));

  size_t arena_bytes =
      total_smem_bytes +
      total_warp_buf_bytes +
      grid_bar_bytes +
      block_bars_bytes +
      warp_bars_bytes +
      ult_args_bytes;

  uint8_t *arena = (uint8_t *)janus_abt_scratch_acquire(arena_bytes);
  if (arena == NULL) {
    __atomic_sub_fetch(&g_active_grid_ults, (int64_t)total_threads, __ATOMIC_ACQ_REL);
    return;
  }

  size_t off = 0u;
  uint8_t *smem_base = (total_smem_bytes > 0u) ? (arena + off) : NULL;
  off += total_smem_bytes;
  uint8_t *warp_buf_base = arena + off;
  off += total_warp_buf_bytes;
  janus_abt_barrier *grid_bar = (janus_abt_barrier *)(arena + off);
  off += grid_bar_bytes;
  janus_abt_barrier *block_bars = (block_bars_bytes > 0u) ? (janus_abt_barrier *)(arena + off) : NULL;
  off += block_bars_bytes;
  janus_abt_barrier *warp_bars = (warp_bars_bytes > 0u) ? (janus_abt_barrier *)(arena + off) : NULL;
  off += warp_bars_bytes;
  janus_abt_grid_ult_arg *ult_args = (janus_abt_grid_ult_arg *)(arena + off);

  janus_abt_barrier_init(grid_bar, (uint32_t)total_threads, use_abt_bar);
  if (block_bars != NULL) {
    for (uint64_t b = 0ULL; b < grid_size; ++b) {
      janus_abt_barrier_init(&block_bars[b], (uint32_t)block_size, use_abt_bar);
    }
  }
  if (warp_bars != NULL) {
    for (uint64_t b = 0ULL; b < grid_size; ++b) {
      for (uint64_t w = 0ULL; w < warps_per_block; ++w) {
        uint64_t w_global = b * warps_per_block + w;
        uint64_t rem_lanes = block_size - w * (uint64_t)JANUS_ABT_WARP_SIZE;
        uint32_t lanes = (rem_lanes >= (uint64_t)JANUS_ABT_WARP_SIZE)
                             ? JANUS_ABT_WARP_SIZE
                             : (uint32_t)rem_lanes;
        janus_abt_barrier_init(&warp_bars[w_global], lanes, use_abt_bar);
      }
    }
  }

  janus_abt_grid_state state;
  state.remaining = total_threads;
  state.done = 0;
  state.released = 0;
  pthread_mutex_init(&state.done_mu, NULL);
  pthread_cond_init(&state.done_cv, NULL);
  state.user_ctx = ctx;
  state.kernel = kernel;
  state.caller_pfor_counter = &t_pfor_launch_count;

  ABT_thread_attr ult_attr = g_grid_ult_attr;

  uint64_t linear_tid = 0ULL;
  for (uint32_t bz_i = 0u; bz_i < gz; ++bz_i) {
    for (uint32_t by_i = 0u; by_i < gy; ++by_i) {
      for (uint32_t bx_i = 0u; bx_i < gx; ++bx_i) {
        uint64_t b_linear = ((uint64_t)bz_i * (uint64_t)gy + (uint64_t)by_i) * (uint64_t)gx + (uint64_t)bx_i;
        uint8_t *blk_smem = (smem_base != NULL) ? (smem_base + (size_t)b_linear * smem_stride) : NULL;
        void *blk_bar = (block_bars != NULL) ? (void *)&block_bars[b_linear] : NULL;
        uint32_t t_in_blk = 0u;
        for (uint32_t tz_i = 0u; tz_i < bz; ++tz_i) {
          for (uint32_t ty_i = 0u; ty_i < by; ++ty_i) {
            for (uint32_t tx_i = 0u; tx_i < bx; ++tx_i) {
              uint32_t w_local = t_in_blk / JANUS_ABT_WARP_SIZE;
              uint32_t lane = t_in_blk % JANUS_ABT_WARP_SIZE;
              uint64_t w_global = b_linear * warps_per_block + (uint64_t)w_local;
              uint64_t rem_lanes = block_size - (uint64_t)w_local * (uint64_t)JANUS_ABT_WARP_SIZE;
              uint32_t w_lanes = (rem_lanes >= (uint64_t)JANUS_ABT_WARP_SIZE)
                                     ? JANUS_ABT_WARP_SIZE
                                     : (uint32_t)rem_lanes;

              janus_abt_grid_ult_arg *uarg = &ult_args[linear_tid];
              uarg->tctx.blockIdx.x = bx_i;
              uarg->tctx.blockIdx.y = by_i;
              uarg->tctx.blockIdx.z = bz_i;
              uarg->tctx.blockDim.x = bx;
              uarg->tctx.blockDim.y = by;
              uarg->tctx.blockDim.z = bz;
              uarg->tctx.threadIdx.x = tx_i;
              uarg->tctx.threadIdx.y = ty_i;
              uarg->tctx.threadIdx.z = tz_i;
              uarg->tctx.gridDim.x = gx;
              uarg->tctx.gridDim.y = gy;
              uarg->tctx.gridDim.z = gz;
              uarg->tctx.warp_size = w_lanes;
              uarg->tctx.lane_id = lane;
              uarg->tctx.warp_id = w_local;
              uarg->tctx._pad0 = 0u;
              uarg->tctx.shared_mem = blk_smem;
              uarg->tctx.warp_buf = (void *)(warp_buf_base + (size_t)w_global * warp_buf_stride);
              uarg->tctx.warp_barrier = (warp_bars != NULL && w_lanes > 1u) ? (void *)&warp_bars[w_global] : NULL;
              uarg->tctx.block_barrier = blk_bar;
              uarg->tctx.grid_barrier = (void *)grid_bar;
              uarg->state = &state;

              int pool_idx = 1 + (int)(linear_tid % (uint64_t)active_es);
              int rc = ABT_thread_create(
                  g_pools[pool_idx],
                  janus_abt_grid_trampoline,
                  uarg,
                  ult_attr,
                  NULL);
              if (rc != ABT_SUCCESS) {
                janus_abt_grid_trampoline(uarg);
              }
              ++t_in_blk;
              ++linear_tid;
            }
          }
        }
      }
    }
  }

  /* Wait for all grid ULTs to finish without deadlocking nested ES callers. */
  int self_rank = 0;
  int caller_in_sec_es =
      (ABT_self_get_xstream_rank(&self_rank) == ABT_SUCCESS && self_rank > 0);
  if (caller_in_sec_es) {
    while (!__atomic_load_n(&state.released, __ATOMIC_ACQUIRE)) {
      ABT_thread_yield();
    }
  } else {
    int spins = 0;
    while (!__atomic_load_n(&state.released, __ATOMIC_ACQUIRE) && spins < 4096) {
      JANUS_CPU_PAUSE();
      ++spins;
    }
    if (!__atomic_load_n(&state.released, __ATOMIC_ACQUIRE)) {
      pthread_mutex_lock(&state.done_mu);
      while (!state.done) {
        pthread_cond_wait(&state.done_cv, &state.done_mu);
      }
      pthread_mutex_unlock(&state.done_mu);
      while (!__atomic_load_n(&state.released, __ATOMIC_ACQUIRE)) {
        JANUS_CPU_PAUSE();
      }
    }
  }

  pthread_cond_destroy(&state.done_cv);
  pthread_mutex_destroy(&state.done_mu);

  if (warp_bars != NULL) {
    for (uint64_t w = 0ULL; w < total_warps; ++w) {
      janus_abt_barrier_destroy(&warp_bars[w]);
    }
  }
  if (block_bars != NULL) {
    for (uint64_t b = 0ULL; b < grid_size; ++b) {
      janus_abt_barrier_destroy(&block_bars[b]);
    }
  }
  janus_abt_barrier_destroy(grid_bar);

  __atomic_sub_fetch(&g_active_grid_ults, (int64_t)total_threads, __ATOMIC_ACQ_REL);
  janus_abt_scratch_release(arena);
}

uint64_t janus_abt_get_grid_launch_count(void) {
  return __atomic_load_n(&g_grid_launch_count, __ATOMIC_ACQUIRE);
}

void janus_abt_reset_grid_launch_count(void) {
  __atomic_store_n(&g_grid_launch_count, 0ULL, __ATOMIC_RELEASE);
}

uint64_t janus_abt_get_pfor_launch_count(void) {
  return __atomic_load_n(&g_pfor_launch_count, __ATOMIC_ACQUIRE);
}

void janus_abt_reset_pfor_launch_count(void) {
  __atomic_store_n(&g_pfor_launch_count, 0ULL, __ATOMIC_RELEASE);
}

uint64_t janus_abt_get_thread_grid_launch_count(void) {
  return __atomic_load_n(&t_grid_launch_count, __ATOMIC_ACQUIRE);
}

uint64_t janus_abt_get_thread_pfor_launch_count(void) {
  return __atomic_load_n(&t_pfor_launch_count, __ATOMIC_ACQUIRE);
}

int janus_abt_query_libdir(char *buf, int cap) {
  if (!buf || cap <= 1) return 0;
  const void *sym = dlsym(RTLD_DEFAULT, "ABT_init");
  if (!sym) {
    sym = (const void *)&ABT_init;
  }
  Dl_info info;
  if (dladdr(sym, &info) && info.dli_fname) {
    const char *slash = strrchr(info.dli_fname, '/');
    if (slash) {
      int len = (int)(slash - info.dli_fname);
      if (len > 0 && len < cap) {
        memcpy(buf, info.dli_fname, (size_t)len);
        buf[len] = '\0';
        return len;
      }
    }
  }
  return 0;
}
