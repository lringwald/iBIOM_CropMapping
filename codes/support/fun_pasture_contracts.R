##### PASTURE PIPELINE SPECIALIZED HELPERS (2D IPF Solver, Reference Constants, GWP)
##### Shared pipeline contracts/IO live in codes/support/fun_contracts.R.

if (!exists("ensure_cascade_engine", mode = "function")) {
  source("codes/support/fun_contracts.R")
}

pasture_country_rds_path <- function(result_tag, nuts0_id, year) {
  country_rds_path(result_tag, "pasture", nuts0_id, year)
}

pasture_country_fail_path <- function(result_tag, nuts0_id, year) {
  country_fail_path(result_tag, "pasture", nuts0_id, year)
}

#' 2D Iterative Proportional Fitting strictly via cascadecore::fienberg()
solve_ipf_2d <- function(seed_mat, row_targets, col_targets,
                         rel_tol = 1e-9, abs_tol = 1e-12, max_iter = 500L) {
  MIN_EXP <- 1e-12
  ensure_cascade_engine()

  nr <- nrow(seed_mat)
  nc <- ncol(seed_mat)
  if (length(row_targets) != nr || length(col_targets) != nc) {
    stop("[IPF] Dimension mismatch between seed_mat and targets.")
  }
  row_targets <- as.numeric(row_targets)
  col_targets <- as.numeric(col_targets)
  tot_r <- sum(row_targets)
  tot_c <- sum(col_targets)
  if (tot_r <= 0 || tot_c <= 0) {
    stop("[IPF] Non-positive total row or column target.")
  }
  if (abs(tot_r - tot_c) > max(1e-6 * max(tot_r, tot_c), 1e-6)) {
    stop(sprintf("[IPF] Infeasible marginal totals: sum(row)=%.6f vs sum(col)=%.6f", tot_r, tot_c))
  }

  S0 <- matrix(as.numeric(seed_mat), nrow = nr, ncol = nc)
  S0[is.na(S0) | S0 < 0] <- 0

  active_rows <- row_targets > 0
  active_cols <- col_targets > 0
  S0[!active_rows, ] <- 0
  S0[, !active_cols] <- 0

  active_mask <- outer(active_rows, active_cols, "&")
  S0[active_mask] <- pmax(S0[active_mask], MIN_EXP)

  rs <- rowSums(S0)
  S0[active_rows, ] <- sweep(S0[active_rows, , drop = FALSE], 1L, rs[active_rows], "/")

  f_res <- cascadecore::fienberg(
    start_mat   = S0,
    target_from = row_targets,
    target_to   = col_targets,
    max.iter    = as.integer(max_iter),
    tol.optim   = abs_tol,
    tol.gain    = 1e-14,
    min.iter    = 1L,
    tol.margin  = rel_tol
  )

  X <- sweep(f_res$adjusted_matrix, 1L, row_targets, `*`)
  X[!active_rows, ] <- 0
  X[, !active_cols] <- 0
  if (!is.null(colnames(seed_mat))) colnames(X) <- colnames(seed_mat)

  final_row_rel <- max(abs(rowSums(X) - row_targets) / pmax(row_targets, 1e-12))
  final_col_rel <- max(abs(colSums(X) - col_targets) / pmax(col_targets, 1e-12))
  final_row_abs <- max(abs(rowSums(X) - row_targets))
  final_col_abs <- max(abs(colSums(X) - col_targets))

  stop_label <- if (isTRUE(f_res$converged)) {
    "converged (cascadecore::fienberg)"
  } else {
    paste0("cascadecore::fienberg: ", f_res$stop.reason)
  }

  if (final_row_rel > 1e-4 && final_row_abs > 1e-4) {
    stop(sprintf("[IPF] Row convergence FAILED (max rel=%.3e, abs=%.3e, reason=%s)",
                 final_row_rel, final_row_abs, stop_label))
  }
  if (final_col_rel > 1e-4 && final_col_abs > 1e-4) {
    stop(sprintf("[IPF] Col convergence FAILED (max rel=%.3e, abs=%.3e, reason=%s)",
                 final_col_rel, final_col_abs, stop_label))
  }

  list(
    alloc                = X,
    stop_reason          = stop_label,
    iterations           = as.integer(f_res$iter),
    converged            = isTRUE(f_res$converged),
    margin_error         = as.numeric(f_res$margin_error),
    fienberg_stop_reason = as.character(f_res$stop.reason),
    max_row_rel          = final_row_rel,
    max_col_rel          = final_col_rel,
    max_row_abs          = final_row_abs,
    max_col_abs          = final_col_abs,
    engine               = "cascadecore::fienberg"
  )
}

#' Load reference constants CSV as named numeric list
load_pasture_constants <- function(path) {
  check_file_hydrated(path, check_magic = FALSE)
  df <- utils::read.csv(path, stringsAsFactors = FALSE)
  setNames(as.numeric(df$value), df$param)
}

#' Resolve GWP100 pair for CH4 and N2O from GWP_VERSION
resolve_gwp <- function(gwp_version, consts) {
  switch(
    toupper(gwp_version),
    "AR6" = c(ch4 = consts[["GWP_CH4_AR6"]], n2o = consts[["GWP_N2O_AR6"]]),
    "AR5" = c(ch4 = consts[["GWP_CH4_AR5"]], n2o = consts[["GWP_N2O_AR5"]]),
    "AR4" = c(ch4 = consts[["GWP_CH4_AR4"]], n2o = consts[["GWP_N2O_AR4"]]),
    stop(sprintf("Unsupported GWP_VERSION '%s'; allowed: AR6, AR5, AR4.", gwp_version))
  )
}
