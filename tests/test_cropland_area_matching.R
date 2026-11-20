#!/usr/bin/env Rscript
# =============================================================================
# Contract & edge-case tests for codes/09_area_matching.R (cascadecore::downscale)
# =============================================================================

suppressPackageStartupMessages({
  library(data.table)
  library(dplyr)
})

source("./codes/support/fun_area_balance_check.R")
source("./codes/support/fun_pasture_contracts.R")
ensure_cascade_engine()

run_area_matching_case <- function(name, crop.area, targets.area, save.priors, curr.year = "2000", expect_warning = NULL) {
  cat(sprintf("\n--- Test Case: %s ---\n", name))
  env <- new.env(parent = globalenv())
  env$crop.area <- crop.area
  env$targets.area <- targets.area
  env$save.priors <- save.priors
  env$curr.year <- curr.year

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

  ## Required downstream objects exist
  req_objs <- c("result", "result.table", "other.agri.res", "final.alloc",
                "col_sums_DS", "ds.targets", "ds.start.areas", "test")
  miss <- setdiff(req_objs, ls(envir = env))
  if (length(miss) > 0L) stop("Missing output object(s): ", paste(miss, collapse = ", "))

  ## Contract types on result
  stopifnot(is.character(env$result$ns), is.character(env$result$lu.to), is.numeric(env$result$sum_value))
  stopifnot(!anyNA(env$result$sum_value), all(env$result$sum_value >= 0))
  stopifnot("OthAgr" %in% names(env$other.agri.res))
  stopifnot(is.data.frame(env$other.agri.res), is.data.frame(env$final.alloc))

  ## Area balance check via repo's fun_area_balance_check.R
  alloc_for_chk <- env$result[, .(CELLCODE = ns, value = sum_value)]
  check_area_balance(alloc_for_chk, crop.area, tol = 1e-6)

  ## Target fulfilment check for every crop in ds.targets (uses potentially rescaled targets)
  chk_t <- data.table::as.data.table(env$ds.targets)[, .(lu.to, target = value)]
  alloc_sums <- env$result[, .(alloc = sum(sum_value)), by = lu.to]
  chk_t <- merge(chk_t, alloc_sums, by = "lu.to", all.x = TRUE)
  chk_t[is.na(alloc), alloc := 0]
  chk_t[, rel_err := ifelse(target > 0, abs(alloc - target) / target, abs(alloc))]
  max_rel <- if (nrow(chk_t) > 0L) max(chk_t$rel_err) else 0
  if (max_rel > 1e-4) {
    stop(sprintf("Target conservation failed in '%s': max_rel_err=%.3e", name, max_rel))
  }

  cat(sprintf("  PASS [%s]: max_rel_err=%.3e  OthAgr=%.4f  n_rows_result=%d\n",
              name, max_rel, sum(env$other.agri.res$OthAgr), nrow(env$result)))
  invisible(env)
}

set.seed(2026)
n <- 200L
cells <- paste0("1kmE300", seq_len(n), "N2800")
base_areas <- data.table::data.table(
  CELLCODE = cells,
  NUTS_ID = "AT11",
  total_area = runif(n, 0.2, 1.0)
)
tot <- sum(base_areas$total_area)

p_mat <- matrix(runif(n * 4L), nrow = n, dimnames = list(cells, c("Whea", "Barl", "Corn", "OthAgr")))
p_mat <- p_mat / rowSums(p_mat)
priors_base <- data.table::data.table(CELLCODE = cells, p_mat)

## 1. Normal multi-crop + 1 zero-target crop
run_area_matching_case(
  "1. Multi-crop + zero-target crop",
  crop.area = base_areas,
  targets.area = data.frame(GLOBIOM = c("Whea", "Barl", "Corn", "Rice"), value = c(0.35, 0.25, 0.15, 0) * tot),
  save.priors = priors_base
)

## 2. Exact saturation (OthAgr == 0)
e2 <- run_area_matching_case(
  "2. Exact saturation (OthAgr = 0)",
  crop.area = base_areas,
  targets.area = data.frame(GLOBIOM = c("Whea", "Barl", "Corn"), value = c(0.50, 0.30, 0.20) * tot),
  save.priors = priors_base
)
stopifnot(sum(e2$other.agri.res$OthAgr) < 1e-4)

## 3. Over-target rescaling (sum(targets) > tot.area)
e3 <- run_area_matching_case(
  "3. Over-target rescaling",
  crop.area = base_areas,
  targets.area = data.frame(GLOBIOM = c("Whea", "Barl", "Corn"), value = c(0.60, 0.40, 0.20) * tot),
  save.priors = priors_base,
  expect_warning = "OtherAgri smaller than 0"
)
stopifnot(abs(sum(e3$targets.area$value) - tot) <= 1e-6)

## 4. Single active crop (p == 1)
run_area_matching_case(
  "4. Single active crop",
  crop.area = base_areas,
  targets.area = data.frame(GLOBIOM = c("Whea"), value = 0.60 * tot),
  save.priors = priors_base
)

## 5. Sparse/degenerate priors: cells with OthAgr=1, all-zero row, missing cell in priors, zero-area cell
areas_sparse <- rbind(
  base_areas,
  data.table::data.table(CELLCODE = "1kmE9999N9999", NUTS_ID = "AT11", total_area = 0)
)
priors_sparse <- data.table::copy(priors_base)[1:195]  # omit 5 cells
priors_sparse[1:40, `:=`(Whea = 0, Barl = 0, Corn = 0, OthAgr = 1)]
priors_sparse[41, `:=`(Whea = 0, Barl = 0, Corn = 0, OthAgr = 0)] # all-zero row (would 0/0 without guard)
priors_sparse[, Rye := 0] # crop with active target but zero prior everywhere
run_area_matching_case(
  "5. Sparse/degenerate priors & zero-area cell",
  crop.area = areas_sparse,
  targets.area = data.frame(GLOBIOM = c("Whea", "Barl", "Corn", "Rye"), value = c(0.30, 0.25, 0.15, 0.05) * tot),
  save.priors = priors_sparse,
  expect_warning = "zero prior everywhere"
)

## 6. All-zero targets (100% OthAgr)
e6 <- run_area_matching_case(
  "6. All-zero targets (100% OthAgr)",
  crop.area = base_areas,
  targets.area = data.frame(GLOBIOM = c("Whea", "Barl"), value = c(0, 0)),
  save.priors = priors_base
)
stopifnot(abs(sum(e6$other.agri.res$OthAgr) - tot) < 1e-8)
stopifnot(all(c("Whea", "Barl", "OthAgr") %in% names(e6$result.table)))

cat("\nALL 6 CROPLAND AREA-MATCHING TESTS PASSED.\n")

