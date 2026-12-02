##### USER CONFIGURATION — copy this file to user_config.R and edit #####
#### Do NOT commit user_config.R to Git — it is in .gitignore

## Data & output directories (project-local "input"/"output", or point to a shared drive root)
INPUT_DIR        <- "input"
OUTPUT_DIR       <- "output"
LUM_DIR          <- ""   # Optional override, else resolves /mnt/wdrv/iBIOM_Explorer/Land_use_and_management -> ~/accelerator/mnt/ibiom -> input/LUM_data
SHARED_INPUT_DIR <- "/mnt/wdrv/Data/preprocessed_data/iBIOM_CropMapping_input"

## Optional GAMS path (only needed if running prep_globiom_old_crops.R or prep_globiom_targets.R on .gdx files)
GAMS_PATH        <- Sys.getenv("GAMS_PATH", "")

##### CROPLAND PIPELINE CONFIGURATION ########################################

## Run identifier, years, and optional NUTS0 country subset (NULL = all EU-27 + UK)
RESULT_TAG              <- "res_v1"
RUN_YEARS               <- "2000"
CROPLAND_COUNTRIES      <- NULL
GLOBIOM_targets         <- FALSE
lum_crop_map            <- c(seq(2001, 2005, 1))
FORCE_PREP              <- character()
SKIP_EXISTING           <- FALSE
OUTPUT_RESOLUTION              <- "1km"         # "1km" (default), "100m", or "both" / c("1km", "100m")
KEEP_INTERMEDIATES             <- FALSE         # FALSE = keep TIFFs + Parquets + summaries/reports only
EXPORT_CROPLAND_SPATIAL          <- TRUE
EXPORT_COUNTRY_GPKG              <- FALSE         # Opt-in: per-country 1 km GeoPackages
EXPORT_COUNTRY_1KM_MULTIBAND_COG <- FALSE         # Opt-in: per-country 1 km multiband COGs (EU COGs always built)
EXPORT_COUNTRY_100M_PARQUET      <- FALSE         # Opt-in: per-country 100 m Parquets
EXPORT_CROPLAND_100M_PER_CROP    <- FALSE         # Opt-in: per-country 100 m crop x mgmt stacks

##### PASTURE & RUMINANT LIVESTOCK CONFIGURATION #############################

## Pasture run identifier, years ("2000", "2010", "2018"), and optional NUTS0 subset
## Set PASTURE_COUNTRIES <- NULL for all EU-27 + UK countries, or e.g. c("AT", "NL", "ES")
PASTURE_RESULT_TAG          <- "pasture_v1"
PASTURE_RUN_YEARS           <- "2018"
PASTURE_COUNTRIES           <- NULL
lum_grass_map               <- 15:25
LIVESTOCK_ACCOUNTING_SOURCE <- "faostat"    # FAOSTAT national accounts (QCL, GLE, EMN, EK)
FAOSTAT_EMISSION_SOURCE     <- "FAO TIER 1" # "FAO TIER 1" (complete) or "UNFCCC" (where available)
USE_EUROSTAT_PRIORS         <- TRUE         # Eurostat NUTS2 species shares (ef_lsk_*) & milk yield (agr_r_milkpr)
GAMMA_LEVEL                 <- "nuts0"      # "nuts0" (national gamma_c, default) or "nuts2" (optional Part A NUTS2 gamma_r)
GWP_VERSION                 <- "AR6"        # "AR6" (CH4=27, N2O=273), "AR5" (28/265), or "AR4" (25/298)
EXPORT_PASTURE_SPATIAL      <- TRUE         # Export .gpkg, tabular .parquet (arrow), and FLT4S COG .tif
