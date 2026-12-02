##### CODE 02: prepare cropland inputs — runs support prep script only if output is missing or in FORCE_PREP

if (!exists("FORCE_PREP")) FORCE_PREP <- character()

prep_steps <- list(
  list(name = "master_spatial_mapping", script = "prep_master_spatial_mapping.R", out = c(master_spatial_map_pq_path, master_xwalk_globiom_pq_path)),
  list(name = "country_grid",           script = "prep_country_grid.R",           out = country_grid_path),
  list(name = "epic_map",               script = "prep_epic_map.R",               out = epic_map_path),
  list(name = "simu_cr_lu_map",         script = "prep_simu_cr_lu_map.R",         out = simu_map_path),
  list(name = "epic_yields",            script = "prep_epic_yields.R",            out = epic_yields_path),
  list(name = "epic_vars",              script = "prep_epic_vars.R",              out = epic_vars_path),
  list(name = "globiom_old_crops",      script = "prep_globiom_old_crops.R",      out = c(globiom_yields_path, globiom_vars_path)),
  if (isTRUE(GLOBIOM_targets)) {
    list(name = "globiom_targets",      script = "prep_globiom_targets.R",        out = globiom_target_path)
  }
)

ran_any_prep <- FALSE
for (step in Filter(Negate(is.null), prep_steps)) {
  if (all(file.exists(step$out)) && !step$name %in% FORCE_PREP) next
  if (step$name %in% c("epic_map", "simu_cr_lu_map") && all(file.exists(c(master_spatial_map_pq_path, master_xwalk_globiom_pq_path))) && !step$name %in% FORCE_PREP) next

  ran_any_prep <- TRUE
  message(sprintf("▶ PREPARING %s (support/%s)...", step$name, step$script))
  source(file.path("./codes/support", step$script), local = new.env(parent = globalenv()))
  gc()

  if (!all(file.exists(step$out))) {
    stop("Preparation step '", step$name, "' did not create: ",
         paste(step$out[!file.exists(step$out)], collapse = ", "))
  }
}
if (!ran_any_prep) {
  message("  [02_prepare_inputs] All preprocessed auxiliary inputs found on shared/local storage — skipping auxiliary prep.")
}
