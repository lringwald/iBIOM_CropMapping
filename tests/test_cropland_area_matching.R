#!/usr/bin/env Rscript
# =============================================================================
# Contract & edge-case tests for codes/09_area_matching.R (cascadecore::downscale)
# =============================================================================

suppressPackageStartupMessages({
  library(data.table)
  library(dplyr)
})

source("./codes/support/fun_contracts.R")
source("./codes/support/fun_area_balance_check.R")
ensure_cascade_engine()

run_area_matching_case <- function(name, crop_area, targets_area, save_priors,
                                   curr_year = "2000", curr_nuts0 = "AT", expect_warning = NULL) {
  cat(sprintf("\n--- Test Case: %s ---\n", name))
  env <- new.env(parent = globalenv())
  env$crop_area    <- crop_area
  env$targets_area <- targets_area
  env$save_priors  <- save_priors
  env$curr_year    <- curr_year
  env$curr_nuts0   <- curr_nuts0

  warn_msgs <- character()
  withCallingHandlers(
    sys.source("./codes/09_area_matching.R", envir = env),
    warning = function(w) {
      warn_msgs <<- c(warn_msgs, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )

  if (!is.null(expect_warning)) {
    stopifnot(any(grepl(expect_warning, warn_msgs, fixed = FALSE)))
  }

  req_objs <- c("area_alloc", "area_alloc_result", "other_agri_res",
                "ds_targets", "prior_kl_div", "max_cell_err", "max_target_rel_err")
  miss <- setdiff(req_objs, ls(envir = env))
  if (length(miss) > 0L) stop("Missing output object(s): ", paste(miss, collapse = ", "))

  stopifnot(is.character(env$area_alloc$grid_id), is.character(env$area_alloc$crop_code), is.numeric(env$area_alloc$area_km2))
  stopifnot(!anyNA(env$area_alloc$area_km2), all(env$area_alloc$area_km2 >= 0))
  stopifnot("oth_agr_km2" %in% names(env$other_agri_res))
  stopifnot(is.data.frame(env$other_agri_res), is.data.frame(env$area_alloc_result))

  check_area_balance(env$area_alloc, crop_area, tol = 1e-6)

  chk_t <- data.table::as.data.table(env$ds_targets)[, .(crop_code, target = target_area_km2)]
  alloc_sums <- env$area_alloc[, .(alloc = sum(area_km2)), by = crop_code]
  chk_t <- merge(chk_t, alloc_sums, by = "crop_code", all.x = TRUE)
  chk_t[is.na(alloc), alloc := 0]
  chk_t[, rel_err := ifelse(target > 0, abs(alloc - target) / target, abs(alloc))]
  max_rel <- if (nrow(chk_t) > 0L) max(chk_t$rel_err) else 0
  if (max_rel > 1e-4) {
    stop(sprintf("Target conservation failed in '%s': max_rel_err=%.3e", name, max_rel))
  }

  cat(sprintf("  PASS [%s]: max_rel_err=%.3e  OthAgr=%.4f  D_KL=%.4f  n_rows=%d\n",
              name, max_rel, sum(env$other_agri_res$oth_agr_km2),
              if (is.na(env$prior_kl_div)) 0 else env$prior_kl_div, nrow(env$area_alloc)))
  invisible(env)
}

set.seed(2026)
n <- 200L
cells <- paste0("1kmE300", seq_len(n), "N2800")
base_areas <- data.table::data.table(
  grid_id  = cells,
  nuts_id  = "AT11",
  area_km2 = runif(n, 0.2, 1.0)
)
tot <- sum(base_areas$area_km2)

p_mat <- matrix(runif(n * 4L), nrow = n, dimnames = list(cells, c("Whea", "Barl", "Corn", "OthAgr")))
p_mat <- p_mat / rowSums(p_mat)
priors_base <- data.table::data.table(grid_id = cells, p_mat)

## 1. Normal multi-crop + 1 zero-target crop
run_area_matching_case(
  "1. Multi-crop + zero-target crop",
  crop_area    = base_areas,
  targets_area = data.frame(crop_code = c("Whea", "Barl", "Corn", "Rice"), target_area_km2 = c(0.35, 0.25, 0.15, 0) * tot),
  save_priors  = priors_base
)

## 2. Exact saturation (OthAgr == 0)
e2 <- run_area_matching_case(
  "2. Exact saturation (OthAgr = 0)",
  crop_area    = base_areas,
  targets_area = data.frame(crop_code = c("Whea", "Barl", "Corn"), target_area_km2 = c(0.50, 0.30, 0.20) * tot),
  save_priors  = priors_base
)
stopifnot(sum(e2$other_agri_res$oth_agr_km2) < 1e-4)

## 3. Over-target rescaling (sum(targets) > tot_area)
e3 <- run_area_matching_case(
  "3. Over-target rescaling",
  crop_area      = base_areas,
  targets_area   = data.frame(crop_code = c("Whea", "Barl", "Corn"), target_area_km2 = c(0.60, 0.40, 0.20) * tot),
  save_priors    = priors_base,
  expect_warning = "OthAgr smaller than 0"
)
stopifnot(abs(sum(e3$targets_area$target_area_km2) - tot) <= 1e-6)

## 4. Single active crop (p == 1)
run_area_matching_case(
  "4. Single active crop",
  crop_area    = base_areas,
  targets_area = data.frame(crop_code = c("Whea"), target_area_km2 = 0.60 * tot),
  save_priors  = priors_base
)

## 5. Sparse/degenerate priors: cells with OthAgr=1, all-zero row, missing cell in priors, zero-area cell
areas_sparse <- rbind(
  base_areas,
  data.table::data.table(grid_id = "1kmE9999N9999", nuts_id = "AT11", area_km2 = 0)
)
priors_sparse <- data.table::copy(priors_base)[1:195]
priors_sparse[1:40, `:=`(Whea = 0, Barl = 0, Corn = 0, OthAgr = 1)]
priors_sparse[41, `:=`(Whea = 0, Barl = 0, Corn = 0, OthAgr = 0)]
priors_sparse[, Rice := 0]
run_area_matching_case(
  "5. Sparse/degenerate priors & zero-area cell",
  crop_area      = areas_sparse,
  targets_area   = data.frame(crop_code = c("Whea", "Barl", "Corn", "Rice"), target_area_km2 = c(0.30, 0.25, 0.15, 0.05) * tot),
  save_priors    = priors_sparse,
  expect_warning = "zero prior everywhere"
)

## 6. All-zero targets (100% OthAgr)
e6 <- run_area_matching_case(
  "6. All-zero targets (100% OthAgr)",
  crop_area    = base_areas,
  targets_area = data.frame(crop_code = c("Whea", "Barl"), target_area_km2 = c(0, 0)),
  save_priors  = priors_base
)
stopifnot(abs(sum(e6$other_agri_res$oth_agr_km2) - tot) < 1e-8)
stopifnot(all(c("Whea", "Barl", "OthAgr") %in% names(e6$area_alloc_result)))

cat("\nALL 6 CROPLAND AREA-MATCHING TESTS PASSED.\n")
