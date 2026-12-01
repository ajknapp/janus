#ifndef JANUS_HIGHS_H
#define JANUS_HIGHS_H

#include <stdint.h>

#ifdef __cplusplus
extern "C" {
#endif

/* Normalized solver return status codes */
#define JANUS_HIGHS_OK_OPTIMAL            0
#define JANUS_HIGHS_OK_TIMELIMIT_FEASIBLE 1
#define JANUS_HIGHS_INFEASIBLE            2
#define JANUS_HIGHS_UNBOUNDED             3
#define JANUS_HIGHS_TIMELIMIT_NO_SOL      4
#define JANUS_HIGHS_ERROR                -1

/* Optimization sense */
#define JANUS_HIGHS_MINIMIZE  1
#define JANUS_HIGHS_MAXIMIZE -1

/* Variable integrality */
#define JANUS_HIGHS_VAR_CONTINUOUS 0
#define JANUS_HIGHS_VAR_INTEGER    1

typedef struct {
  int32_t status;
  int32_t model_status;
  double  objective;
} janus_highs_result;

/* Solve an LP or MILP specified in Compressed Sparse Row (CSR) format using HiGHS.
 *
 * - a_start has length num_row (starting offset of each row in a_index/a_value)
 * - a_index has length num_nz (column indices)
 * - a_value has length num_nz (coefficients)
 * - integrality has length num_col (JANUS_HIGHS_VAR_CONTINUOUS or JANUS_HIGHS_VAR_INTEGER),
 *   or NULL for pure LP
 * - out_col_value has length num_col (filled when status is OK_OPTIMAL or OK_TIMELIMIT_FEASIBLE)
 */
int32_t janus_highs_solve_mip(
    int32_t num_col,
    int32_t num_row,
    int32_t num_nz,
    int32_t sense,
    double offset,
    const double *col_cost,
    const double *col_lower,
    const double *col_upper,
    const double *row_lower,
    const double *row_upper,
    const int32_t *a_start,
    const int32_t *a_index,
    const double *a_value,
    const int32_t *integrality,
    int32_t num_init_sol,
    const int32_t *init_sol_idx,
    const double *init_sol_val,
    double time_limit_sec,
    double mip_rel_gap,
    int32_t num_threads,
    int32_t quiet,
    double *out_col_value,
    janus_highs_result *out_result);

const char *janus_highs_version(void);

#ifdef __cplusplus
}
#endif

#endif /* JANUS_HIGHS_H */
