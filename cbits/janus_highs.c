#include "janus_highs.h"
#include <interfaces/highs_c_api.h>
#include <pthread.h>
#include <stdlib.h>
#include <string.h>

/* HiGHS uses an internal global HighsTaskExecutor singleton that is not
 * safe for concurrent Highs_run() calls from multiple OS threads. Serialize
 * solver invocations so pure Haskell solveMILP is 100% thread-safe under -N. */
static pthread_mutex_t janus_highs_mutex = PTHREAD_MUTEX_INITIALIZER;

const char *janus_highs_version(void) {
  return Highs_version();
}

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
    janus_highs_result *out_result) {
  if (!out_result) {
    return JANUS_HIGHS_ERROR;
  }
  out_result->status = JANUS_HIGHS_ERROR;
  out_result->model_status = (int32_t)kHighsModelStatusNotset;
  out_result->objective = 0.0;

  if (num_col <= 0) {
    out_result->status = JANUS_HIGHS_OK_OPTIMAL;
    out_result->model_status = (int32_t)kHighsModelStatusOptimal;
    out_result->objective = offset;
    return JANUS_HIGHS_OK_OPTIMAL;
  }

  pthread_mutex_lock(&janus_highs_mutex);
  void *highs = Highs_create();
  if (!highs) {
    pthread_mutex_unlock(&janus_highs_mutex);
    return JANUS_HIGHS_ERROR;
  }

  if (quiet) {
    Highs_setBoolOptionValue(highs, "output_flag", 0);
    Highs_setBoolOptionValue(highs, "log_to_console", 0);
  }
  if (time_limit_sec > 0.0) {
    Highs_setDoubleOptionValue(highs, "time_limit", time_limit_sec);
  }
  if (mip_rel_gap >= 0.0) {
    Highs_setDoubleOptionValue(highs, "mip_rel_gap", mip_rel_gap);
  }
  if (num_threads > 0) {
    Highs_setIntOptionValue(highs, "threads", (HighsInt)num_threads);
  }
  Highs_setIntOptionValue(highs, "random_seed", (HighsInt)0);

  /* Convert int32_t index/integrality arrays to HighsInt safely regardless of HIGHSINT64 */
  HighsInt *h_start = NULL;
  HighsInt *h_index = NULL;
  HighsInt *h_integ = NULL;
  int has_integer = 0;

  if (num_row > 0) {
    h_start = (HighsInt *)malloc((size_t)num_row * sizeof(HighsInt));
    if (!h_start) goto cleanup_oom;
    for (int32_t i = 0; i < num_row; ++i) {
      h_start[i] = (HighsInt)a_start[i];
    }
  }
  if (num_nz > 0) {
    h_index = (HighsInt *)malloc((size_t)num_nz * sizeof(HighsInt));
    if (!h_index) goto cleanup_oom;
    for (int32_t i = 0; i < num_nz; ++i) {
      h_index[i] = (HighsInt)a_index[i];
    }
  }
  if (integrality != NULL) {
    h_integ = (HighsInt *)malloc((size_t)num_col * sizeof(HighsInt));
    if (!h_integ) goto cleanup_oom;
    for (int32_t i = 0; i < num_col; ++i) {
      if (integrality[i] == JANUS_HIGHS_VAR_INTEGER) {
        h_integ[i] = kHighsVarTypeInteger;
        has_integer = 1;
      } else {
        h_integ[i] = kHighsVarTypeContinuous;
      }
    }
  }

  HighsInt h_sense = (sense == JANUS_HIGHS_MAXIMIZE)
                         ? kHighsObjSenseMaximize
                         : kHighsObjSenseMinimize;
  HighsInt pass_status;
  if (has_integer) {
    pass_status = Highs_passMip(
        highs,
        (HighsInt)num_col,
        (HighsInt)num_row,
        (HighsInt)num_nz,
        kHighsMatrixFormatRowwise,
        h_sense,
        offset,
        col_cost,
        col_lower,
        col_upper,
        row_lower,
        row_upper,
        h_start,
        h_index,
        a_value,
        h_integ);
  } else {
    pass_status = Highs_passLp(
        highs,
        (HighsInt)num_col,
        (HighsInt)num_row,
        (HighsInt)num_nz,
        kHighsMatrixFormatRowwise,
        h_sense,
        offset,
        col_cost,
        col_lower,
        col_upper,
        row_lower,
        row_upper,
        h_start,
        h_index,
        a_value);
  }

  if (pass_status == kHighsStatusError) {
    goto cleanup_done;
  }

  /* Optional sparse primal warm-start so HiGHS immediately starts with a valid
   * incumbent (never returning no-solution on time limit) and focuses search on
   * improving upon classic vertical fusion. */
  if (has_integer && num_init_sol > 0 && init_sol_idx != NULL && init_sol_val != NULL) {
    HighsInt *h_init_idx = (HighsInt *)malloc((size_t)num_init_sol * sizeof(HighsInt));
    if (h_init_idx != NULL) {
      for (int32_t i = 0; i < num_init_sol; ++i) {
        h_init_idx[i] = (HighsInt)init_sol_idx[i];
      }
      Highs_setSparseSolution(highs, (HighsInt)num_init_sol, h_init_idx, init_sol_val);
      free(h_init_idx);
    }
  }

  HighsInt run_status = Highs_run(highs);
  HighsInt model_status = Highs_getModelStatus(highs);
  out_result->model_status = (int32_t)model_status;

  if (run_status == kHighsStatusError) {
    out_result->status = JANUS_HIGHS_ERROR;
    goto cleanup_done;
  }

  if (model_status == kHighsModelStatusOptimal) {
    if (out_col_value != NULL) {
      Highs_getSolution(highs, out_col_value, NULL, NULL, NULL);
    }
    out_result->objective = Highs_getObjectiveValue(highs);
    out_result->status = JANUS_HIGHS_OK_OPTIMAL;
  } else if (model_status == kHighsModelStatusTimeLimit ||
             model_status == kHighsModelStatusIterationLimit ||
             model_status == kHighsModelStatusSolutionLimit ||
             model_status == kHighsModelStatusObjectiveBound ||
             model_status == kHighsModelStatusObjectiveTarget) {
    HighsInt primal_status = kHighsSolutionStatusNone;
    Highs_getIntInfoValue(highs, "primal_solution_status", &primal_status);
    if (primal_status == kHighsSolutionStatusFeasible) {
      if (out_col_value != NULL) {
        Highs_getSolution(highs, out_col_value, NULL, NULL, NULL);
      }
      out_result->objective = Highs_getObjectiveValue(highs);
      out_result->status = JANUS_HIGHS_OK_TIMELIMIT_FEASIBLE;
    } else {
      out_result->status = JANUS_HIGHS_TIMELIMIT_NO_SOL;
    }
  } else if (model_status == kHighsModelStatusInfeasible) {
    out_result->status = JANUS_HIGHS_INFEASIBLE;
  } else if (model_status == kHighsModelStatusUnbounded ||
             model_status == kHighsModelStatusUnboundedOrInfeasible) {
    out_result->status = JANUS_HIGHS_UNBOUNDED;
  } else {
    out_result->status = JANUS_HIGHS_ERROR;
  }

cleanup_done:
  free(h_start);
  free(h_index);
  free(h_integ);
  Highs_destroy(highs);
  pthread_mutex_unlock(&janus_highs_mutex);
  return out_result->status;

cleanup_oom:
  free(h_start);
  free(h_index);
  free(h_integ);
  Highs_destroy(highs);
  pthread_mutex_unlock(&janus_highs_mutex);
  out_result->status = JANUS_HIGHS_ERROR;
  return JANUS_HIGHS_ERROR;
}
