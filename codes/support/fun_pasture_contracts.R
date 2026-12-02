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
  n_bad_seed <- sum(is.na(S0) | S0 < 0)
  if (n_bad_seed > 0L) {
    warning(sprintf("[IPF] seed_mat had %d NA/negative entries; clamped to 0.", n_bad_seed))
    S0[is.na(S0) | S0 < 0] <- 0
  }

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

  if (!isTRUE(f_res$converged)) {
    warning(sprintf("[IPF] cascadecore::fienberg did not fully converge (stop.reason=%s, row_rel=%.3e, col_rel=%.3e)",
                    as.character(f_res$stop.reason), final_row_rel, final_col_rel))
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

#' Load reference constants CSV as named numeric vector
load_pasture_constants <- function(path) {
  dt <- load_lookup_csv(path, req_cols = c("param", "value"), key_cols = "param")
  vals <- suppressWarnings(as.numeric(dt$value))
  if (anyNA(vals)) {
    bad_p <- as.character(dt$param[is.na(vals)])
    stop(sprintf("[PastureConstants] Non-numeric value(s) for param(s): %s", paste(bad_p, collapse = ", ")))
  }
  stats::setNames(vals, as.character(dt$param))
}

#' Map NUTS 2021 codes to NUTS 2016 using the checked-in crosswalk CSV
harmonize_nuts2_2021_to_2016 <- function(
    ids,
    xwalk_path = "codes/support/dictionaries/nuts2_2021_to_2016_crosswalk.csv"
) {
  cw <- load_lookup_csv(xwalk_path, req_cols = c("nuts2_2021", "nuts2_2016"), key_cols = "nuts2_2021")
  cw_map <- stats::setNames(as.character(cw$nuts2_2016), as.character(cw$nuts2_2021))
  x <- as.character(ids)
  m <- !is.na(x) & x %in% names(cw_map)
  if (any(m)) x[m] <- unname(cw_map[x[m]])
  x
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

#' Harmonize legacy Eurostat NUTS2 codes (NUTS 2006/2010/2013) to NUTS 2016 when absent from target_nuts2_ids
harmonize_legacy_nuts2_to_2016 <- function(
    dt,
    target_nuts2_ids,
    xwalk_path = "codes/support/dictionaries/nuts2_legacy_to_2016_crosswalk.csv",
    val_col = "heads_fss",
    group_cols = NULL,
    sum_cols = NULL
) {
  out <- data.table::copy(data.table::as.data.table(dt))
  if (nrow(out) == 0L) {
    return(out)
  }
  if (!"nuts2_id" %in% names(out)) {
    stop("[NUTS2Harmonize] Input table is missing required column 'nuts2_id'.")
  }
  if (!file.exists(xwalk_path)) {
    stop("[NUTS2Harmonize] Legacy NUTS2 crosswalk file not found: ", xwalk_path)
  }
  cw <- load_lookup_csv(xwalk_path, req_cols = c("nuts2_legacy", "nuts2_2016"), key_cols = "nuts2_legacy")
  target_set <- unique(as.character(target_nuts2_ids[!is.na(target_nuts2_ids) & nzchar(target_nuts2_ids)]))
  cw_map <- stats::setNames(as.character(cw$nuts2_2016), as.character(cw$nuts2_legacy))

  remap_idx <- which(!(out$nuts2_id %in% target_set) & (out$nuts2_id %in% names(cw_map)))
  if (length(remap_idx) == 0L) {
    return(out)
  }
  out[remap_idx, nuts2_id := unname(cw_map[nuts2_id])]

  by_cols <- unique(c(group_cols, "nuts2_id"))
  by_cols <- by_cols[by_cols %in% names(out)]
  if (!val_col %in% names(out) || anyDuplicated(out[, ..by_cols]) == 0L) {
    return(out)
  }
  all_sum_cols <- intersect(unique(c(val_col, sum_cols, "nuts2_share")), names(out))
  all_sum_cols <- all_sum_cols[vapply(all_sum_cols, function(cl) is.numeric(out[[cl]]), logical(1))]
  if (!val_col %in% all_sum_cols) all_sum_cols <- c(val_col, all_sum_cols)
  other_cols <- setdiff(names(out), c(by_cols, all_sum_cols))

  agg_vals <- out[, lapply(.SD, function(x) {
    if (all(is.na(x))) NA_real_ else sum(x, na.rm = TRUE)
  }), by = by_cols, .SDcols = all_sum_cols]
  if (length(other_cols) > 0L) {
    meta_vals <- out[, lapply(.SD, function(x) {
      x_ok <- x[!is.na(x)]
      if (length(x_ok) > 0L) x_ok[1L] else x[1L]
    }), by = by_cols, .SDcols = other_cols]
    agg_vals <- merge(agg_vals, meta_vals, by = by_cols, all.x = TRUE, sort = FALSE)
  }
  agg_vals[, names(out), with = FALSE]
}
