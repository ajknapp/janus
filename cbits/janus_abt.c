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

#define JANUS_ABT_MAX_XSTREAMS 128

typedef struct {
  int32_t worker_id;
  int64_t lo;
  int64_t hi;
  void *ctx;
  janus_abt_worker_fn worker;
} janus_abt_chunk_arg;

static pthread_mutex_t g_abt_mutex = PTHREAD_MUTEX_INITIALIZER;
static int g_abt_initialized = 0;
static int g_num_xstreams = 1;  /* total xstreams including primary ES 0 */
static int g_num_workers = 1;   /* logical parallelism exposed (physical cores by default) */
static ABT_xstream g_xstreams[JANUS_ABT_MAX_XSTREAMS];
static ABT_pool g_pools[JANUS_ABT_MAX_XSTREAMS];
static ABT_sched g_scheds[JANUS_ABT_MAX_XSTREAMS];
static int g_xstream_cpu[JANUS_ABT_MAX_XSTREAMS];
static int g_xstream_core_key[JANUS_ABT_MAX_XSTREAMS];
static int g_cpu_core_key[1024];
static int g_cpu_core_key_init = 0;

static int read_sysfs_int(const char *path, int fallback) {
  FILE *f = fopen(path, "r");
  if (!f) return fallback;
  int v = fallback;
  if (fscanf(f, "%d", &v) != 1) v = fallback;
  fclose(f);
  return v;
}

/* Build a physical-core-first CPU ordering from the process's affinity mask so
   secondary Argobots xstreams cover all distinct physical cores first (avoiding
   SMT hyperthread collisions on L1/L2 caches and FMA execution ports).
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
  int n = g_num_xstreams;
  for (int i = 1; i < n; ++i) {
    if (g_xstreams[i] != ABT_XSTREAM_NULL) {
      ABT_xstream_join(g_xstreams[i]);
      ABT_xstream_free(&g_xstreams[i]);
    }
  }
  /* Reset primary xstream back to a default scheduler before freeing custom scheds/pools
     only if we are tearing down completely; ABT_finalize will release primary ES. */
  for (int i = 0; i < n; ++i) {
    g_xstreams[i] = ABT_XSTREAM_NULL;
    g_scheds[i] = ABT_SCHED_NULL;
    g_pools[i] = ABT_POOL_NULL;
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
  /* Allocate 1 primary ES (0) + `workers` dedicated core-pinned secondary ES (1..workers)
     so external OS-thread callers (e.g. GHC RTS) can always dispatch `workers - 1` chunks
     onto distinct physical cores disjoint from the caller's own core with ZERO SMT stealing! */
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
  /* Each execution stream polls ONLY its own dedicated core-pinned pool so
     idle/sibling xstreams never steal work onto a conflicting physical core! */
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
  ABT_thread threads[JANUS_ABT_MAX_XSTREAMS];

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
    threads[c] = ABT_THREAD_NULL;
    cur += sz;
  }

  /* Detect whether the caller is already executing inside an Argobots ES.
     - If inside an ES: dispatch chunks 1..n_chunks-1 round-robin across all ES pools,
       run chunk 0 locally, and cooperatively join via ABT_thread_free (nested-safe!).
     - If called from an external OS thread (e.g. a GHC RTS worker): dispatch chunks
       1..n_chunks-1 onto active secondary ES pools (1..n_es-1), run chunk 0 directly
       on the calling OS thread, and join all spawned ULTs. */
  int self_rank = 0;
  int in_es = (ABT_self_get_xstream_rank(&self_rank) == ABT_SUCCESS);

  /* When called from an external OS thread (e.g. GHC RTS worker), avoid
     dispatching onto the secondary xstream pinned to the caller's own physical
     core so all n_chunks workers run on distinct physical cores! */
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
    /* Never dispatch into g_pools[0] (the primary ES is an external GHC thread
       that does not run a background Argobots scheduler loop): dispatch nested
       calls strictly across active secondary pools 1..n_es-1! */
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
      /* Fallback: execute inline on failure */
      threads[c] = ABT_THREAD_NULL;
      worker(args[c].worker_id, args[c].lo, args[c].hi, ctx);
    }
  }

  /* Execute chunk 0 on the calling thread / ULT */
  worker(args[0].worker_id, args[0].lo, args[0].hi, ctx);

  /* Join and release all spawned ULTs */
  for (int c = 1; c < n_chunks; ++c) {
    if (threads[c] != ABT_THREAD_NULL) {
      ABT_thread_free(&threads[c]);
    }
  }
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
