#ifndef JANUS_HW_H
#define JANUS_HW_H

#include <stdint.h>

#ifdef __cplusplus
extern "C" {
#endif

typedef struct JanusCPUHwInfo {
  int32_t num_logical_cpus;
  int32_t num_physical_cores;
  int32_t l1d_size_bytes;
  int32_t l1d_line_bytes;
  int32_t l2_size_bytes;
  int32_t l2_line_bytes;
  int32_t l3_size_bytes;
  int32_t l3_line_bytes;
  double  clock_ghz;
  char    model_name[128];
} JanusCPUHwInfo;

void janus_hw_query_cpu(JanusCPUHwInfo *out);

#ifdef __cplusplus
}
#endif

#endif /* JANUS_HW_H */
