#define _GNU_SOURCE
#include "janus_hw.h"

#include <ctype.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>

#if defined(__x86_64__) || defined(__i386__)
#include <cpuid.h>
#endif

static int read_first_line(const char *path, char *buf, size_t cap) {
  FILE *f = fopen(path, "r");
  if (!f) return 0;
  int ok = fgets(buf, (int)cap, f) != NULL;
  fclose(f);
  if (ok) {
    size_t n = strlen(buf);
    while (n > 0 && (buf[n - 1] == '\n' || buf[n - 1] == '\r' || buf[n - 1] == ' '))
      buf[--n] = '\0';
  }
  return ok;
}

static int32_t parse_cache_size(const char *s) {
  char *end = NULL;
  long long v = strtoll(s, &end, 10);
  if (v <= 0) return 0;
  if (end) {
    if (*end == 'K' || *end == 'k') v *= 1024LL;
    else if (*end == 'M' || *end == 'm') v *= 1024LL * 1024LL;
    else if (*end == 'G' || *end == 'g') v *= 1024LL * 1024LL * 1024LL;
  }
  if (v > 2147483647LL) v = 2147483647LL;
  return (int32_t)v;
}

static void query_sysfs_caches(JanusCPUHwInfo *out) {
  char path[256];
  char buf[128];
  for (int idx = 0; idx < 16; ++idx) {
    snprintf(path, sizeof(path), "/sys/devices/system/cpu/cpu0/cache/index%d/level", idx);
    if (!read_first_line(path, buf, sizeof(buf))) continue;
    int level = atoi(buf);

    snprintf(path, sizeof(path), "/sys/devices/system/cpu/cpu0/cache/index%d/type", idx);
    if (!read_first_line(path, buf, sizeof(buf))) continue;
    int is_data = (strcmp(buf, "Data") == 0 || strcmp(buf, "Unified") == 0);
    if (!is_data) continue;

    snprintf(path, sizeof(path), "/sys/devices/system/cpu/cpu0/cache/index%d/size", idx);
    if (!read_first_line(path, buf, sizeof(buf))) continue;
    int32_t sz = parse_cache_size(buf);

    int32_t line = 64;
    snprintf(path, sizeof(path), "/sys/devices/system/cpu/cpu0/cache/index%d/coherency_line_size", idx);
    if (read_first_line(path, buf, sizeof(buf))) {
      int l = atoi(buf);
      if (l > 0) line = l;
    }

    if (level == 1 && sz > 0) {
      out->l1d_size_bytes = sz;
      out->l1d_line_bytes = line;
    } else if (level == 2 && sz > 0) {
      out->l2_size_bytes = sz;
      out->l2_line_bytes = line;
    } else if (level == 3 && sz > 0) {
      out->l3_size_bytes = sz;
      out->l3_line_bytes = line;
    }
  }
}

#if defined(__x86_64__) || defined(__i386__)
static void query_cpuid_caches_fallback(JanusCPUHwInfo *out) {
  unsigned int eax = 0, ebx = 0, ecx = 0, edx = 0;
  unsigned int max_leaf = __get_cpuid_max(0, NULL);
  if (max_leaf < 4) return;
  for (unsigned int sub = 0; sub < 16; ++sub) {
    __cpuid_count(4, sub, eax, ebx, ecx, edx);
    unsigned int ctype = eax & 0x1Fu;
    if (ctype == 0) break;
    /* 1 = Data, 3 = Unified */
    if (ctype != 1 && ctype != 3) continue;
    unsigned int level = (eax >> 5) & 0x7u;
    unsigned int line_sz = (ebx & 0xFFFu) + 1u;
    unsigned int parts   = ((ebx >> 12) & 0x3FFu) + 1u;
    unsigned int ways    = ((ebx >> 22) & 0x3FFu) + 1u;
    unsigned int sets    = ecx + 1u;
    uint64_t total = (uint64_t)line_sz * (uint64_t)parts * (uint64_t)ways * (uint64_t)sets;
    if (total > 2147483647ULL) total = 2147483647ULL;
    if (level == 1 && out->l1d_size_bytes <= 0) {
      out->l1d_size_bytes = (int32_t)total;
      out->l1d_line_bytes = (int32_t)line_sz;
    } else if (level == 2 && out->l2_size_bytes <= 0) {
      out->l2_size_bytes = (int32_t)total;
      out->l2_line_bytes = (int32_t)line_sz;
    } else if (level == 3 && out->l3_size_bytes <= 0) {
      out->l3_size_bytes = (int32_t)total;
      out->l3_line_bytes = (int32_t)line_sz;
    }
  }
}
#endif

static int32_t query_physical_cores(int32_t logical) {
  int32_t seen_pkg[512];
  int32_t seen_core[512];
  int count = 0;
  char path[256], buf[64];
  int max_c = logical < 512 ? logical : 512;
  for (int c = 0; c < max_c; ++c) {
    snprintf(path, sizeof(path), "/sys/devices/system/cpu/cpu%d/topology/physical_package_id", c);
    int32_t pkg = 0;
    if (read_first_line(path, buf, sizeof(buf))) pkg = atoi(buf);
    snprintf(path, sizeof(path), "/sys/devices/system/cpu/cpu%d/topology/core_id", c);
    if (!read_first_line(path, buf, sizeof(buf))) continue;
    int32_t cid = atoi(buf);
    int dup = 0;
    for (int j = 0; j < count; ++j) {
      if (seen_pkg[j] == pkg && seen_core[j] == cid) {
        dup = 1;
        break;
      }
    }
    if (!dup && count < 512) {
      seen_pkg[count] = pkg;
      seen_core[count] = cid;
      count++;
    }
  }
  return count > 0 ? count : (logical > 0 ? logical : 1);
}

static void query_cpuinfo(JanusCPUHwInfo *out) {
  char buf[256];
  if (read_first_line("/sys/devices/system/cpu/cpu0/cpufreq/cpuinfo_max_freq", buf, sizeof(buf))) {
    double khz = atof(buf);
    if (khz > 100000.0) out->clock_ghz = khz / 1.0e6;
  }
  FILE *f = fopen("/proc/cpuinfo", "r");
  if (!f) return;
  while (fgets(buf, (int)sizeof(buf), f)) {
    if (out->model_name[0] == '\0' && strncmp(buf, "model name", 10) == 0) {
      char *col = strchr(buf, ':');
      if (col) {
        col++;
        while (*col == ' ' || *col == '\t') col++;
        size_t n = strlen(col);
        while (n > 0 && (col[n - 1] == '\n' || col[n - 1] == '\r')) n--;
        if (n >= sizeof(out->model_name)) n = sizeof(out->model_name) - 1;
        memcpy(out->model_name, col, n);
        out->model_name[n] = '\0';
      }
    } else if (out->clock_ghz <= 0.0 && strncmp(buf, "cpu MHz", 7) == 0) {
      char *col = strchr(buf, ':');
      if (col) {
        double mhz = atof(col + 1);
        if (mhz > 100.0) out->clock_ghz = mhz / 1000.0;
      }
    }
  }
  fclose(f);
}

void janus_hw_query_cpu(JanusCPUHwInfo *out) {
  if (!out) return;
  memset(out, 0, sizeof(*out));
  long ncpu = sysconf(_SC_NPROCESSORS_ONLN);
  out->num_logical_cpus = (ncpu > 0) ? (int32_t)ncpu : 1;
  out->num_physical_cores = query_physical_cores(out->num_logical_cpus);
  query_sysfs_caches(out);
#if defined(__x86_64__) || defined(__i386__)
  query_cpuid_caches_fallback(out);
#endif
  query_cpuinfo(out);

  if (out->l1d_size_bytes <= 0) out->l1d_size_bytes = 32 * 1024;
  if (out->l1d_line_bytes <= 0) out->l1d_line_bytes = 64;
  if (out->l2_size_bytes <= 0)  out->l2_size_bytes  = 256 * 1024;
  if (out->l2_line_bytes <= 0)  out->l2_line_bytes  = 64;
  if (out->l3_size_bytes <= 0)  out->l3_size_bytes  = 16 * 1024 * 1024;
  if (out->l3_line_bytes <= 0)  out->l3_line_bytes  = 64;
  if (out->clock_ghz <= 0.0)    out->clock_ghz      = 3.0;
  if (out->model_name[0] == '\0') {
    snprintf(out->model_name, sizeof(out->model_name), "x86_64-cpu");
  }
}
