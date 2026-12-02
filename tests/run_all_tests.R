#!/usr/bin/env Rscript
# =============================================================================
# Unified test runner for iBIOM_CropMapping
# =============================================================================

suites <- c(
  "tests/test_cropland_area_matching.R",
  "tests/test_cropland_outputs_and_contracts.R",
  "tests/test_unified_spatial_mapping_and_100m.R",
  "tests/test_pipeline_regressions.R"
)

for (s in suites) {
  cat(sprintf("\n>>> Running %s...\n", s))
  status <- system2("Rscript", s)
  if (!identical(status, 0L)) {
    stop(sprintf("Test suite failed (%s, exit code %d).", s, status), call. = FALSE)
  }
}

cat(sprintf("\n✔ ALL %d TEST SUITES PASSED.\n", length(suites)))

