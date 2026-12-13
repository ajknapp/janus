#ifndef JANUS_HIGHS_H
#define JANUS_HIGHS_H

#include <stdint.h>

#ifdef __cplusplus
extern "C" {
#endif

/* Normalized solver return status codes */
#define JANUS_HIGHS_OK_OPTIMAL             0
#define JANUS_HIGHS_OK_TIMELIMIT_FEASIBLE  1
#define JANUS_HIGHS_INFEASIBLE             2
#define JANUS_HIGHS_UNBOUNDED              3
#define JANUS_HIGHS_TIMELIMIT_NO_SOL       4
#define JANUS_HIGHS_OK_WORKLIMIT_FEASIBLE  5
#define JANUS_HIGHS_WORKLIMIT_NO_SOL       6
#define JANUS_HIGHS_ERROR                 -1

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
  double  mip_gap;
  double  solve_time_ms;
  int64_t mip_node_count;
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
    int32_t max_mip_nodes,
    int32_t max_simplex_iters,
    int32_t num_threads,
    int32_t quiet,
    double *out_col_value,
    janus_highs_result *out_result);

/* Incrementally solve for up to max_k distinct solutions over binary variables
 * cut_var_idx[0 .. num_cut_vars-1] by adding binary no-good cuts via
 * Highs_addRow on a single HiGHS model instance.
 *
 * - out_col_values has length max_k * num_col (row-major by solution k)
 * - out_results has length max_k
 * Returns the number of feasible solutions found in [0, max_k], or -1 on error.
 */
int32_t janus_highs_solve_mip_topk(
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
    int32_t max_k,
    int32_t num_cut_vars,
    const int32_t *cut_var_idx,
    double time_limit_sec,
    double mip_rel_gap,
    int32_t max_mip_nodes,
    int32_t max_simplex_iters,
    int32_t num_threads,
    int32_t quiet,
    double *out_col_values,
    janus_highs_result *out_results);

const char *janus_highs_version(void);

#ifdef __cplusplus
}
#endif

#endif /* JANUS_HIGHS_H */
