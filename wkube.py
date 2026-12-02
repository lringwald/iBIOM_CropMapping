"""IIASA Accelerator WKUBE routine definitions for project `ibiom`.

Usage (always ask user before dispatching):
    accli login
    bash tools/stage_wkube_inputs.sh          # ensure non-LUM inputs exist on /mnt/wdrv
    accli dispatch ibiom trial          -f wkube.py # fast AT/NL/ES pasture 2018 verification
    accli dispatch ibiom trial_all      -f wkube.py # fast AT/NL/ES pasture + cropland 2000 trial
    accli dispatch ibiom pasture        -f wkube.py # EU-27+UK pasture 2018
    accli dispatch ibiom pasture_resume -f wkube.py # resume EU-27+UK pasture 2018 (SKIP_EXISTING=1)
    accli dispatch ibiom cropland       -f wkube.py # EU-27+UK cropland 2000
    accli dispatch ibiom all_2000       -f wkube.py # combined pasture + cropland (2000)
    accli dispatch ibiom all_2010       -f wkube.py # combined pasture + cropland (2010)
    accli dispatch ibiom all_2018       -f wkube.py # combined pasture + cropland (2018)
    accli logs ibiom <job_id> --follow

By default (when IBIOM_REPO_URL / IBIOM_REPO_REF are unset), `WKubeTask` uses accli's CAS
`job_folder` upload directly from this checkout (excluding heavy local input/output/.git
directories). Set IBIOM_REPO_URL and IBIOM_REPO_REF to build directly from a pushed
GitHub tag/branch instead.
"""
import os
import subprocess
from accli import WKubeTask

HERE = os.path.dirname(os.path.abspath(__file__))
GB = 1024 ** 3

PROJECT_WORK_ROOT = "/mnt/wdrv/iBIOM_CropMapping"
LUM_HOSTED_DIR = "/mnt/wdrv/iBIOM_Explorer/Land_use_and_management"
SHARED_PREPROC_DIR = "/mnt/wdrv/Data/preprocessed_data/iBIOM_CropMapping_input"
VALID_TASKS = {"trial", "pasture", "cropland", "all", "check"}

REPO_URL = os.environ.get("IBIOM_REPO_URL", "").strip()
REPO_REF = os.environ.get("IBIOM_REPO_REF", "").strip()
if REPO_URL and (not REPO_REF or REPO_REF == "HEAD"):
    if not REPO_REF:
        REPO_REF = subprocess.run(
            ["git", "-C", HERE, "rev-parse", "--abbrev-ref", "HEAD"],
            check=True, capture_output=True, text=True
        ).stdout.strip()
    if not REPO_REF or REPO_REF == "HEAD":
        raise RuntimeError(
            "IBIOM_REPO_URL is set but IBIOM_REPO_REF could not be resolved to a branch/tag (detached HEAD)."
        )

GIT_SECRETS = {
    "ACC_WKUBE_GIT_USER": os.environ.get("ACC_WKUBE_GIT_USER_SECRET", "GIT_USER"),
    "ACC_WKUBE_GIT_PASSWORD": os.environ.get("ACC_WKUBE_GIT_PASSWORD_SECRET", "GIT_TOKEN"),
}

CAS_EXCLUDE = (
    "input/*,input/**,output/*,output/**,.git/*,.git/**,.rules-hub/*,.rules-hub/**,"
    "__pycache__/*,__pycache__/**,*.pyc,external/cascade-core/src/*.o,"
    "external/cascade-core/src/*.so,external/cascade-core/src/*.dll,"
    "user_config.R,config.json,images/*,images/**,*.RData,*.Rhistory,.DS_Store"
)


def routine(name, task, tag, years="2018", countries="all", result_tag="pasture_v1",
            cores=4, ram_gb=16, disk_local_gb=20, disk_work_gb=40, hours=6,
            extra_conf=None):
    """Build a WKubeTask with validated task routing and unique per-tag WORK_DIR."""
    if task not in VALID_TASKS:
        raise ValueError(f"Unsupported task '{task}'; allowed: {sorted(VALID_TASKS)}")

    conf = {
        "TASK": task,
        "YEARS": str(years),
        "COUNTRIES": str(countries),
        "RESULT_TAG": str(result_tag),
        "LUM_DIR": LUM_HOSTED_DIR,
        "WORK_DIR": f"{PROJECT_WORK_ROOT}/{tag}",
        "SHARED_INPUT_DIR": SHARED_PREPROC_DIR,
        "GAMS_PATH": "",
        "OUTPUT_DIR": "output",
        "LIVESTOCK_SOURCE": "faostat",
        "EMISSION_SOURCE": "FAO TIER 1",
        "USE_EUROSTAT_PRIORS": "1",
        "GAMMA_LEVEL": "nuts0",
        "GWP_VERSION": "AR6",
        "EXPORT_SPATIAL": "1",
        "EXPORT_COUNTRY_GPKG": "0",
        "EXPORT_COUNTRY_1KM_MULTIBAND_COG": "0",
        "EXPORT_COUNTRY_100M_PARQUET": "0",
        "EXPORT_CROPLAND_100M_PER_CROP": "0",
        "GLOBIOM_TARGETS": "0",
        "OUTPUT_RESOLUTION": "1km",
        "KEEP_INTERMEDIATES": "0",
        "SKIP_EXISTING": "0",
        "FORCE_PREP": "",
        "NCORES": str(cores),
        "TRIAL": "1" if task == "trial" else "0",
    }
    if extra_conf:
        unknown_keys = sorted(set(extra_conf.keys()) - set(conf.keys()))
        if unknown_keys:
            raise ValueError(f"Unknown extra_conf key(s): {unknown_keys}")
        conf.update({k: str(v) for k, v in extra_conf.items()})

    source_kwargs = (
        {"repo_url": REPO_URL, "repo_branch": REPO_REF, "job_secrets": GIT_SECRETS}
        if REPO_URL else
        {"job_folder": HERE, "exclude": CAS_EXCLUDE}
    )

    return WKubeTask(
        name=f"ibiom-{task}: {name}",
        docker_filename="Dockerfile",
        command="/app/entrypoint.sh",
        required_cores=cores,
        required_ram=ram_gb * GB,
        required_storage_local=disk_local_gb * GB,
        required_storage_workflow=disk_work_gb * GB,
        timeout=hours * 3600,
        conf=conf,
        **source_kwargs,
    )


check = routine(
    "environment & mounted LUM check",
    task="check", tag="check", years="2018", countries="AT,NL,ES",
    cores=2, ram_gb=8, disk_local_gb=10, disk_work_gb=10, hours=1,
)

trial = routine(
    "trial (AT, NL, ES 2018)",
    task="trial", tag="trial-2018", years="2018", countries="AT,NL,ES",
    result_tag="pasture_v1", cores=4, ram_gb=16, disk_local_gb=20, disk_work_gb=20, hours=2,
)

trial_all = routine(
    "trial pasture + cropland start-to-finish (AT, NL, ES 2000)",
    task="all", tag="trial-all-2000", years="2000", countries="AT,NL,ES",
    result_tag="trial_all_2000", cores=8, ram_gb=48, disk_local_gb=30, disk_work_gb=60, hours=4,
)

pasture = routine(
    "EU-27 + UK pasture & livestock (2018)",
    task="pasture", tag="pasture-2018", years="2018", countries="all",
    result_tag="pasture_2018", cores=8, ram_gb=64, disk_local_gb=40, disk_work_gb=80, hours=12,
)
pasture_2018 = pasture

pasture_resume = routine(
    "EU-27 + UK pasture & livestock resume (2018)",
    task="pasture", tag="pasture-2018", years="2018", countries="all",
    result_tag="pasture_2018", cores=8, ram_gb=64, disk_local_gb=40, disk_work_gb=80, hours=6,
    extra_conf={"SKIP_EXISTING": "1", "KEEP_INTERMEDIATES": "1"},
)

pasture_all_years = routine(
    "EU-27 + UK pasture & livestock (2000, 2010, 2018)",
    task="pasture", tag="pasture-2000-2018", years="2000,2010,2018", countries="all",
    result_tag="pasture_multi_year", cores=8, ram_gb=64, disk_local_gb=50, disk_work_gb=150, hours=24,
)

cropland = routine(
    "EU-27 + UK cropland downscaling (2000)",
    task="cropland", tag="cropland-2000", years="2000", countries="all",
    result_tag="res_v1", cores=8, ram_gb=64, disk_local_gb=40, disk_work_gb=80, hours=24,
)

cropland_resume = routine(
    "EU-27 + UK cropland downscaling resume (2000)",
    task="cropland", tag="cropland-2000", years="2000", countries="all",
    result_tag="res_v1", cores=8, ram_gb=64, disk_local_gb=40, disk_work_gb=80, hours=12,
    extra_conf={"SKIP_EXISTING": "1", "KEEP_INTERMEDIATES": "1"},
)

cropland_2018 = routine(
    "EU-27 + UK cropland downscaling (2018)",
    task="cropland", tag="cropland-2018", years="2018", countries="all",
    result_tag="cropland_2018", cores=8, ram_gb=64, disk_local_gb=40, disk_work_gb=80, hours=24,
)

cropland_all_years = routine(
    "EU-27 + UK cropland downscaling (2000, 2010, 2018)",
    task="cropland", tag="cropland-2000-2018", years="2000,2010,2018", countries="all",
    result_tag="cropland_multi_year", cores=8, ram_gb=64, disk_local_gb=50, disk_work_gb=150, hours=36,
)

all_2000 = routine(
    "pasture + cropland full pipeline (2000)",
    task="all", tag="all-2000", years="2000", countries="all",
    result_tag="ibiom_2000", cores=8, ram_gb=64, disk_local_gb=50, disk_work_gb=150, hours=36,
)

all_2010 = routine(
    "pasture + cropland full pipeline (2010)",
    task="all", tag="all-2010", years="2010", countries="all",
    result_tag="ibiom_2010", cores=8, ram_gb=64, disk_local_gb=50, disk_work_gb=150, hours=36,
)

all_2018 = routine(
    "pasture + cropland full pipeline (2018)",
    task="all", tag="all-2018", years="2018", countries="all",
    result_tag="ibiom_2018", cores=8, ram_gb=64, disk_local_gb=50, disk_work_gb=150, hours=36,
)

trial_nuts2 = routine(
    "trial pasture with NUTS2 gamma_r (AT, NL, ES 2018)",
    task="trial", tag="trial-2018-nuts2", years="2018", countries="AT,NL,ES",
    result_tag="pasture_v1_nuts2", cores=4, ram_gb=16, disk_local_gb=20, disk_work_gb=20, hours=2,
    extra_conf={"GAMMA_LEVEL": "nuts2"},
)

pasture_2000_nuts2 = routine(
    "EU-27 + UK pasture & livestock with NUTS2 gamma_r (2000)",
    task="pasture", tag="pasture-2000-nuts2", years="2000", countries="all",
    result_tag="pasture_2000_nuts2", cores=8, ram_gb=64, disk_local_gb=40, disk_work_gb=80, hours=12,
    extra_conf={"GAMMA_LEVEL": "nuts2"},
)

pasture_2010_nuts2 = routine(
    "EU-27 + UK pasture & livestock with NUTS2 gamma_r (2010)",
    task="pasture", tag="pasture-2010-nuts2", years="2010", countries="all",
    result_tag="pasture_2010_nuts2", cores=8, ram_gb=64, disk_local_gb=40, disk_work_gb=80, hours=12,
    extra_conf={"GAMMA_LEVEL": "nuts2"},
)

pasture_2018_nuts2 = routine(
    "EU-27 + UK pasture & livestock with NUTS2 gamma_r (2018)",
    task="pasture", tag="pasture-2018-nuts2", years="2018", countries="all",
    result_tag="pasture_2018_nuts2", cores=8, ram_gb=64, disk_local_gb=40, disk_work_gb=80, hours=12,
    extra_conf={"GAMMA_LEVEL": "nuts2"},
)

all_tasks = all_2018
