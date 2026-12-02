#!/usr/bin/env bash
# =============================================================================
# entrypoint.sh — iBIOM Pasture-Livestock & CropMapping WKUBE Routine
# =============================================================================
set -euo pipefail
umask 0000

# --- resolve APP_DIR regardless of `sh -c entrypoint.sh` invocation ----------
if [ -z "${APP_DIR:-}" ]; then
  _d="$(cd "$(dirname "$0")" 2>/dev/null && pwd || echo .)"
  if   [ -f "$_d/main_pasture.R" ]; then APP_DIR="$_d"
  elif [ -f /app/main_pasture.R ]; then APP_DIR=/app
  else APP_DIR="$(pwd)"; fi
fi
cd "$APP_DIR" 2>/dev/null || { echo "ERROR: APP_DIR '$APP_DIR' is not a directory" >&2; exit 1; }
if [ ! -f main_pasture.R ]; then
  echo "ERROR: main_pasture.R not found in '$PWD'. Set APP_DIR to repo root." >&2
  exit 1
fi

if [ "${1:-}" = "-h" ] || [ "${1:-}" = "--help" ]; then
  echo "iBIOM Pasture, Livestock & CropMapping WKUBE Routine"
  echo "Tasks: trial | pasture | cropland | all | check"
  echo "Configure via environment variables or config.json (see docs/routine_config.schema.json)"
  exit 0
fi

if [ "${1:-}" = "--version" ]; then
  cat .build_id 2>/dev/null || echo "development"
  exit 0
fi

TASKS="trial pasture cropland all check"
is_task() { case " $TASKS " in *" $1 "*) return 0 ;; *) return 1 ;; esac; }

# --- load generated knob registry --------------------------------------------
[ -f config/knobs.generated.sh ] || { echo "ERROR: config/knobs.generated.sh missing. Run: Rscript tools/gen_config.R" >&2; exit 1; }
. config/knobs.generated.sh

# --- parse CLI flags (--flag VALUE or --flag=VALUE) ---------------------------
while [ "$#" -gt 0 ]; do
  _arg="$1"
  _flag=""
  _val=""
  _has_eq=0
  case "$_arg" in
    --*=*)
      _flag="${_arg%%=*}"
      _val="${_arg#*=}"
      _has_eq=1
      ;;
    --*)
      _flag="$_arg"
      ;;
    *)
      echo "ERROR: unexpected argument '$_arg' (expected --flag value). Run --help for usage." >&2
      exit 2
      ;;
  esac

  _matched_knob=""
  for n in "${KNOB_REGISTRY[@]}"; do
    eval "_kcli=\${KNOB_CLI_$n-}"
    if [ -n "$_kcli" ] && [ "$_kcli" = "$_flag" ]; then
      _matched_knob="$n"
      break
    fi
  done
  if [ -z "$_matched_knob" ]; then
    echo "ERROR: unknown option '$_flag'. Run --help for usage." >&2
    exit 2
  fi

  if [ "$_has_eq" -eq 0 ]; then
    if [ "$#" -lt 2 ]; then
      echo "ERROR: option '$_flag' requires a value." >&2
      exit 2
    fi
    _val="$2"
    shift 2
  else
    shift 1
  fi
  printf -v "CLI_SET_${_matched_knob}" '%s' "1"
  printf -v "CLI_VAL_${_matched_knob}" '%s' "$_val"
done

# --- validate & read optional JSON config for non-env defaults ---------------
CFG_FILE=""
if [ -f config.json ]; then
  CFG_FILE="config.json"
elif [ -f config/config.json ]; then
  CFG_FILE="config/config.json"
fi
if [ -n "$CFG_FILE" ]; then
  if command -v jq >/dev/null 2>&1; then
    if ! jq empty "$CFG_FILE" >/dev/null 2>&1; then
      echo "ERROR: malformed JSON in '$CFG_FILE'" >&2
      exit 1
    fi
  elif command -v python3 >/dev/null 2>&1; then
    if ! python3 -c 'import json,sys; json.load(open(sys.argv[1]))' "$CFG_FILE" >/dev/null 2>&1; then
      echo "ERROR: malformed JSON in '$CFG_FILE'" >&2
      exit 1
    fi
  fi
fi

json_knob() {
  local key="$1"
  [ -z "$CFG_FILE" ] && return 1
  if command -v jq >/dev/null 2>&1; then
    jq -r --arg k "$key" 'if has($k) and .[$k] != null then .[$k] | tostring else empty end' "$CFG_FILE"
  elif command -v python3 >/dev/null 2>&1; then
    python3 -c 'import json,sys; d=json.load(open(sys.argv[1])); v=d.get(sys.argv[2]); print("" if v is None else str(v))' "$CFG_FILE" "$key"
  else
    return 1
  fi
}

KN=(); KV=(); KS=()
knob() {
  local n="$1" env_var def blank cli_set cli_val v s jv
  eval "env_var=\${KNOB_ENV_$n:-$n}; def=\${KNOB_DEFAULT_$n-}; blank=\${KNOB_BLANK_$n-}; cli_set=\${CLI_SET_$n-}; cli_val=\${CLI_VAL_$n-}"
  v="${!env_var-}"
  if [ "$cli_set" = "1" ]; then
    v="$cli_val"; s="cli"
  elif [ -n "$v" ]; then
    s="environment"
  elif [ -n "${!env_var+x}" ]; then
    v="$blank"; s="blank -> registry"
  else
    jv="$(json_knob "$n" || true)"
    if [ -n "$jv" ] && [ "$jv" != "$def" ]; then
      v="$jv"; s="$CFG_FILE"
    else
      v="$def"; s="default"
    fi
  fi
  printf -v "$n" '%s' "$v"
  KN+=("$n"); KV+=("$v"); KS+=("$s")
}

set_knob_record() {
  local target="$1" val="$2" src="$3" i
  printf -v "$target" '%s' "$val"
  for i in "${!KN[@]}"; do
    if [ "${KN[$i]}" = "$target" ]; then
      KV[$i]="$val"
      KS[$i]="$src"
    fi
  done
}

for n in "${KNOB_REGISTRY[@]}"; do knob "$n"; done

parse_bool() {
  case "$(printf '%s' "${1:-}" | tr 'A-Z' 'a-z')" in
    1|true|yes|on) printf '1' ;;
    0|false|no|off|"") printf '0' ;;
    *) return 1 ;;
  esac
}
for b in USE_EUROSTAT_PRIORS EXPORT_SPATIAL SKIP_EXISTING TRIAL EXPORT_COUNTRY_GPKG EXPORT_COUNTRY_1KM_MULTIBAND_COG EXPORT_COUNTRY_100M_PARQUET EXPORT_CROPLAND_100M_PER_CROP GLOBIOM_TARGETS KEEP_INTERMEDIATES; do
  if ! _norm_b="$(parse_bool "${!b-}")"; then
    echo "ERROR: invalid boolean value '${!b-}' for knob '$b' (expected 1/0, true/false, yes/no, on/off)" >&2
    exit 1
  fi
  if [ "$_norm_b" != "${!b-}" ]; then
    _cur_src="normalized"
    for i in "${!KN[@]}"; do
      [ "${KN[$i]}" = "$b" ] && _cur_src="${KS[$i]} (normalized)"
    done
    set_knob_record "$b" "$_norm_b" "$_cur_src"
  fi
done

if ! is_task "$TASK"; then
  echo "ERROR: unknown TASK '$TASK'. Allowed: $TASKS" >&2
  exit 1
fi

# --- normalize TRIAL and YEARS/COUNTRIES scope -------------------------------
if [ "$TASK" = "trial" ] || [ "$TRIAL" = "1" ]; then
  if [ "$COUNTRIES" = "all" ] || [ -z "$COUNTRIES" ]; then
    set_knob_record "COUNTRIES" "AT,NL,ES" "trial scope"
  fi
  if [ -z "$YEARS" ] || [ "$(printf '%s' "$YEARS" | tr 'A-Z' 'a-z')" = "all" ]; then
    set_knob_record "YEARS" "2018" "trial scope"
  fi
fi
if [ "$(printf '%s' "$YEARS" | tr 'A-Z' 'a-z')" = "all" ]; then
  set_knob_record "YEARS" "2000,2010,2018" "all-years scope"
fi

# --- multi-root storage resolution (WKUBE /mnt/wdrv -> local accli -> local) -
if [ ! -d "/mnt/wdrv" ]; then
  ACCLI_MNT="$HOME/accelerator/mnt/ibiom"
  if [ "$LUM_DIR" = "/mnt/wdrv/iBIOM_Explorer/Land_use_and_management" ]; then
    if [ -d "$ACCLI_MNT/iBIOM_Explorer/Land_use_and_management" ]; then
      set_knob_record "LUM_DIR" "$ACCLI_MNT/iBIOM_Explorer/Land_use_and_management" "local accli mount"
    elif [ -d "input/LUM_data" ]; then
      set_knob_record "LUM_DIR" "input/LUM_data" "local input fallback"
    fi
  fi
  if [ "$SHARED_INPUT_DIR" = "/mnt/wdrv/Data/preprocessed_data/iBIOM_CropMapping_input" ]; then
    if [ -d "$ACCLI_MNT/Data/preprocessed_data/iBIOM_CropMapping_input" ]; then
      set_knob_record "SHARED_INPUT_DIR" "$ACCLI_MNT/Data/preprocessed_data/iBIOM_CropMapping_input" "local fallback"
    else
      set_knob_record "SHARED_INPUT_DIR" "input" "local fallback"
    fi
  fi
fi

# --- persistent storage redirection under /mnt/wdrv --------------------------
if [ -n "$WORK_DIR" ] && [ -d "/mnt/wdrv" ] && [[ "$WORK_DIR" == /mnt/wdrv/* ]]; then
  mkdir -p "$WORK_DIR/$OUTPUT_DIR"
  if [ -L "$OUTPUT_DIR" ]; then
    _cur_tgt="$(readlink "$OUTPUT_DIR")"
    if [ "$_cur_tgt" != "$WORK_DIR/$OUTPUT_DIR" ]; then
      rm -f "$OUTPUT_DIR"
    fi
  elif [ -d "$OUTPUT_DIR" ]; then
    cp -an "$OUTPUT_DIR/." "$WORK_DIR/$OUTPUT_DIR/"
    rm -rf "$OUTPUT_DIR"
  fi
  if [ ! -e "$OUTPUT_DIR" ]; then
    ln -s "$WORK_DIR/$OUTPUT_DIR" "$OUTPUT_DIR" || {
      echo "ERROR: cannot create symlink $OUTPUT_DIR -> $WORK_DIR/$OUTPUT_DIR" >&2; exit 1;
    }
  fi
  _probe="$OUTPUT_DIR/.redirect_check.$$"
  if ! : > "$_probe" 2>/dev/null || [ ! -f "$WORK_DIR/$OUTPUT_DIR/.redirect_check.$$" ]; then
    echo "ERROR: $OUTPUT_DIR does not resolve writeably onto $WORK_DIR/$OUTPUT_DIR" >&2
    rm -f "$_probe" 2>/dev/null || true
    exit 1
  fi
  rm -f "$_probe"
  echo ">>> Mounted drive output redirect: $OUTPUT_DIR -> $WORK_DIR/$OUTPUT_DIR"
fi

mkdir -p "$OUTPUT_DIR" "$OUTPUT_DIR/$RESULT_TAG"

# Pin BLAS/OpenMP threads to 1; pass NCORES to data.table & GDAL
export OMP_NUM_THREADS=1 OPENBLAS_NUM_THREADS=1 MKL_NUM_THREADS=1 VECLIB_MAXIMUM_THREADS=1 NUMEXPR_NUM_THREADS=1
export NCORES="${NCORES:-4}"
export GDAL_NUM_THREADS="${GDAL_NUM_THREADS:-$NCORES}"
export GDAL_CACHEMAX="${GDAL_CACHEMAX:-512}"
export LUM_DIR SHARED_INPUT_DIR GAMS_PATH TASK YEARS COUNTRIES RESULT_TAG OUTPUT_DIR OUTPUT_RESOLUTION GAMMA_LEVEL KEEP_INTERMEDIATES

# --- preserve local user_config.R if running outside container ---------------
USER_CFG_BACKUP=""
cleanup_user_config() {
  if [ -n "$USER_CFG_BACKUP" ] && [ -f "$USER_CFG_BACKUP" ]; then
    mv -f "$USER_CFG_BACKUP" user_config.R
  fi
}
trap cleanup_user_config EXIT

if [ "$APP_DIR" != "/app" ] && [ ! -f /.dockerenv ] && [ -f user_config.R ]; then
  USER_CFG_BACKUP=".user_config.R.bak.$$"
  cp -p user_config.R "$USER_CFG_BACKUP"
fi

# Format R vectors cleanly from comma-separated strings
r_char_vec() {
  local raw="$1"
  if [ -z "$raw" ] || [ "$(printf '%s' "$raw" | tr 'A-Z' 'a-z')" = "all" ] || [ "$(printf '%s' "$raw" | tr 'A-Z' 'a-z')" = "null" ]; then
    echo "NULL"
    return
  fi
  local IFS=',' parts=() out=""
  read -ra parts <<< "$raw"
  for p in "${parts[@]}"; do
    p="$(printf '%s' "$p" | sed 's/^[[:space:]]*//;s/[[:space:]]*$//')"
    [ -z "$p" ] && continue
    [ -n "$out" ] && out="$out, "
    out="$out\"$p\""
  done
  [ -z "$out" ] && echo "character()" || echo "c($out)"
}

R_YEARS="$(r_char_vec "$YEARS")"
R_COUNTRIES="$(r_char_vec "$COUNTRIES")"
if [ -n "$FORCE_PREP" ]; then
  R_FORCE_PREP="$(r_char_vec "$FORCE_PREP")"
else
  R_FORCE_PREP="character()"
fi
R_EURO="$( [ "$USE_EUROSTAT_PRIORS" = "1" ] && echo TRUE || echo FALSE )"
R_SPATIAL="$( [ "$EXPORT_SPATIAL" = "1" ] && echo TRUE || echo FALSE )"
R_SKIP="$( [ "$SKIP_EXISTING" = "1" ] && echo TRUE || echo FALSE )"
R_EXPORT_GPKG="$( [ "$EXPORT_COUNTRY_GPKG" = "1" ] && echo TRUE || echo FALSE )"
R_EXPORT_MCOG="$( [ "$EXPORT_COUNTRY_1KM_MULTIBAND_COG" = "1" ] && echo TRUE || echo FALSE )"
R_EXPORT_100M_PQ="$( [ "$EXPORT_COUNTRY_100M_PARQUET" = "1" ] && echo TRUE || echo FALSE )"
R_EXPORT_100M_CROP="$( [ "$EXPORT_CROPLAND_100M_PER_CROP" = "1" ] && echo TRUE || echo FALSE )"
R_GLOBIOM_TARGETS="$( [ "$GLOBIOM_TARGETS" = "1" ] && echo TRUE || echo FALSE )"
R_KEEP_INTERM="$( [ "$KEEP_INTERMEDIATES" = "1" ] && echo TRUE || echo FALSE )"
LOCAL_INPUT_DIR="$( [ -d input ] && echo "input" || echo "$SHARED_INPUT_DIR" )"

cat > user_config.R <<EOF
##### AUTO-GENERATED BY entrypoint.sh — DO NOT EDIT BY HAND #####
INPUT_DIR                   <- "$LOCAL_INPUT_DIR"
OUTPUT_DIR                  <- "$OUTPUT_DIR"
LUM_DIR                     <- "$LUM_DIR"
SHARED_INPUT_DIR            <- "$SHARED_INPUT_DIR"
GAMS_PATH                   <- "$GAMS_PATH"

RESULT_TAG                       <- "$RESULT_TAG"
RUN_YEARS                        <- $R_YEARS
CROPLAND_COUNTRIES               <- $R_COUNTRIES
GLOBIOM_targets                  <- $R_GLOBIOM_TARGETS
lum_crop_map                     <- c(seq(2001, 2005, 1))
FORCE_PREP                       <- $R_FORCE_PREP
SKIP_EXISTING                    <- $R_SKIP
OUTPUT_RESOLUTION                <- "$OUTPUT_RESOLUTION"
KEEP_INTERMEDIATES               <- $R_KEEP_INTERM
EXPORT_CROPLAND_SPATIAL          <- $R_SPATIAL
EXPORT_COUNTRY_GPKG              <- $R_EXPORT_GPKG
EXPORT_COUNTRY_1KM_MULTIBAND_COG <- $R_EXPORT_MCOG
EXPORT_COUNTRY_100M_PARQUET      <- $R_EXPORT_100M_PQ
EXPORT_CROPLAND_100M_PER_CROP    <- $R_EXPORT_100M_CROP

PASTURE_RESULT_TAG          <- "$RESULT_TAG"
PASTURE_RUN_YEARS           <- $R_YEARS
PASTURE_COUNTRIES           <- $R_COUNTRIES
lum_grass_map               <- 15:25
LIVESTOCK_ACCOUNTING_SOURCE <- "$LIVESTOCK_SOURCE"
FAOSTAT_EMISSION_SOURCE     <- "$EMISSION_SOURCE"
USE_EUROSTAT_PRIORS         <- $R_EURO
GAMMA_LEVEL                 <- "$GAMMA_LEVEL"
GWP_VERSION                 <- "$GWP_VERSION"
EXPORT_PASTURE_SPATIAL      <- $R_SPATIAL
EOF

# --- provenance banner -------------------------------------------------------
BUILD_ID="development"
[ -r .build_id ] && BUILD_ID="$(cat .build_id 2>/dev/null || echo development)"
NOW_ID="$(sh tools/build_id.sh . 2>/dev/null || echo unknown)"
GIT_COMMIT="$(git rev-parse --short HEAD 2>/dev/null || echo unknown)"

echo "============================================================================="
echo ">>> iBIOM Pasture, Livestock & CropMapping WKUBE Routine"
echo ">>> Build ID:    $BUILD_ID (live disk: $NOW_ID)"
echo ">>> Git Commit:  $GIT_COMMIT"
echo ">>> App Dir:     $PWD"
echo ">>> Task:        $TASK (TRIAL=$TRIAL)"
echo ">>> Years:       $YEARS | Countries: $COUNTRIES"
echo ">>> BLAS threads: OPENBLAS=${OPENBLAS_NUM_THREADS:-unset}"
echo "-----------------------------------------------------------------------------"
for i in "${!KN[@]}"; do
  printf "    %-22s = %-42s [%s]\n" "${KN[$i]}" "${KV[$i]}" "${KS[$i]}"
done
echo "============================================================================="

# Write atomic entrypoint manifest (JSON-escaped, safe against foreign-GID ownership on /mnt/wdrv)
json_esc() {
  local s="$1"
  s="${s//\\/\\\\}"
  s="${s//\"/\\\"}"
  s="${s//$'\n'/\\n}"
  s="${s//$'\r'/\\r}"
  s="${s//$'\t'/\\t}"
  printf '%s' "$s"
}
EP_MANIFEST="$OUTPUT_DIR/$RESULT_TAG/entrypoint_manifest.json"
TMP_M="${TMPDIR:-/tmp}/ep_manifest.$$.json"
if {
  printf '{\n  "started_utc": "%s",\n  "build_id": "%s",\n  "git_commit": "%s",\n  "task": "%s",\n  "knobs": {\n' \
    "$(json_esc "$(date -u +%FT%TZ)")" "$(json_esc "$BUILD_ID")" "$(json_esc "$GIT_COMMIT")" "$(json_esc "$TASK")"
  for i in "${!KN[@]}"; do
    printf '    "%s": {"value": "%s", "source": "%s"}%s\n' \
      "$(json_esc "${KN[$i]}")" "$(json_esc "${KV[$i]}")" "$(json_esc "${KS[$i]}")" "$([ "$i" -lt $(( ${#KN[@]} - 1 )) ] && echo ,)"
  done
  printf '  }\n}\n'
} > "$TMP_M"; then
  rm -f "$EP_MANIFEST" 2>/dev/null || true
  if ! cat "$TMP_M" > "$EP_MANIFEST"; then
    echo "WARNING: failed to write entrypoint manifest to $EP_MANIFEST" >&2
  fi
else
  echo "WARNING: failed to stage temporary entrypoint manifest $TMP_M" >&2
fi
rm -f "$TMP_M" 2>/dev/null || true

# --- dispatch requested task -------------------------------------------------
case "$TASK" in
  check)
    Rscript codes/pasture/p00_check_env.R
    ;;
  trial|pasture)
    Rscript codes/pasture/p00_check_env.R
    Rscript main_pasture.R
    ;;
  cropland)
    Rscript codes/pasture/p00_check_env.R
    Rscript main.R
    ;;
  all)
    Rscript codes/pasture/p00_check_env.R
    Rscript main_pasture.R
    Rscript main.R
    ;;
esac

echo ">>> TASK=$TASK finished $(date -u +%FT%TZ)"
