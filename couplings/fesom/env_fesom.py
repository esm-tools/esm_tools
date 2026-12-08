import os
import subprocess
import importlib.util


def _proj_share(python_exe):
    """<env>/share/proj for a conda-env python, or "" if it cannot be located."""
    if not python_exe:
        return ""
    env_root = os.path.dirname(os.path.dirname(python_exe))
    share = os.path.join(env_root, "share", "proj")
    return share if os.path.isdir(share) else ""


def _find_ocp_tool_dir():
    """Locate the ocp-tool install without hardcoding a path.

    esm_tools installs ocp-tool as the importable ``ocp_tool`` package
    (``general.required_plugins`` -> pip, see esm_plugin_manager), so we ask
    Python where it went. The repo root that holds ``configs/`` and
    ``environment.yaml`` is the parent of the package directory.
    """
    try:
        spec = importlib.util.find_spec("ocp_tool")
    except (ImportError, ValueError):
        spec = None
    if spec and spec.origin:
        return os.path.dirname(os.path.dirname(spec.origin))
    return ""


def _find_pyfesom_dir():
    """Locate pyfesom2 without hardcoding a path.

    pyfesom2 is a dependency of ocp-tool (``general.required_plugins`` -> pip), so
    it installs alongside it and Python can find it. Returns the package directory
    (so a symlink to it is importable as ``pyfesom2``), or "" if not importable.
    """
    try:
        spec = importlib.util.find_spec("pyfesom2")
    except (ImportError, ValueError):
        spec = None
    if spec and spec.origin:
        return os.path.dirname(spec.origin)
    return ""


def _icb_leg_years(general):
    """The FESOM leg in whole years, 0 if it is not a whole number of years."""
    nyear = int(general.get("nyear", 0) or 0)
    rest = sum(
        int(general.get(key, 0) or 0)
        for key in ("nmonth", "nday", "nhour", "nminute", "nsecond")
    )
    return nyear if nyear >= 1 and rest == 0 else 0


def _ocp_env_name(ocp_tool_dir):
    """Conda env name ocp-tool declares in its ``environment.yaml`` (``name:``).

    Falls back to ``ocp-tool2`` (the name shipped in the repo) if the file is
    missing or unreadable.
    """
    env_yaml = os.path.join(ocp_tool_dir or "", "environment.yaml")
    try:
        with open(env_yaml) as fh:
            for line in fh:
                if line.strip().startswith("name:"):
                    return line.split(":", 1)[1].strip()
    except OSError:
        pass
    return "ocp-tool2"


def _conda_env_python(env_name):
    """Absolute python path for a named conda env, via ``conda env list``.

    Works for any ``envs_dir`` independent of the active base (conda lists every
    known env by full path; we match on the basename). Returns "" if conda is
    unavailable or the env is not found, so callers can fall back to an explicit
    config value.
    """
    if not env_name:
        return ""
    conda = os.environ.get("CONDA_EXE") or "conda"
    try:
        out = subprocess.check_output(
            [conda, "env", "list"], stderr=subprocess.DEVNULL
        ).decode()
    except (OSError, subprocess.CalledProcessError):
        return ""
    for line in out.splitlines():
        line = line.strip()
        if not line or line.startswith("#"):
            continue
        path = line.split()[-1]  # named or path-only entries both end in the path
        if os.path.basename(path) == env_name:
            py = os.path.join(path, "bin", "python")
            if os.path.exists(py):
                return py
    return ""


def coupling_identity(config):
    """Identity tag of a harvested bootstrap set: <fesom-mesh>_<pism-grid>_<oifs-res>.

    Empty if general.pism_grid_tag is unset (harvest then skips with a warning).
    """
    pism_tag = config["general"].get("pism_grid_tag", "")
    if not pism_tag:
        return ""
    mesh = os.path.basename(
        os.path.normpath(config["fesom"].get("max_mesh", config["fesom"]["mesh_dir"]))
    )
    oifs_res = config.get("oifs", {}).get("resolution", "")
    return f"{mesh}_{pism_tag}_{oifs_res}"


def harvest_environment(config):
    """Env vars for couplings/general/harvest.functions (serial pool harvest)
    and the concurrent-coupling markers/sentinels."""
    general = config["general"]
    concurrent = general.get("coupling_mode", "serial") == "concurrent"
    return {
        "COUPLING_MODE": general.get("coupling_mode", "serial"),
        "CHUNK_NUMBER": general.get("chunk_number", 0),
        "COUPLING_FAIL_SUFFIX": "." + general["setup_name"] if concurrent else "",
        "COUPLING_IDENTITY": coupling_identity(config),
        "HARVEST_PARALLEL_INI": int(bool(general.get("harvest_parallel_ini", False))),
        "HARVEST_POOL_DIR": general.get("harvest_pool_dir") or general.get("pool_dir", ""),
    }


def _ismm_environment(config, environment_dict):
    """Call couplings/pism/env_ismm.ismm_environment, loaded by path.

    env_* files are executed standalone by esm_runscripts rather than imported
    as a package, so there is no relative import to use.
    """
    path = os.path.normpath(os.path.join(
        os.path.dirname(os.path.abspath(__file__)), "..", "pism", "env_ismm.py"))
    try:
        spec = importlib.util.spec_from_file_location("env_ismm", path)
        module = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(module)
        return module.ismm_environment(config, environment_dict)
    except Exception as exc:
        print(f"env_fesom: could not load {path}: {exc}")
        return {"SMB_COUPLED": 0}


def _oifs_source(config, key):
    """Pool path of one of OIFS's unmodified initial files.

    Built from ``prepifs_dir`` and ``prepifs_expid`` the same way oifs.yaml
    builds its own ``input_sources``, rather than read from ``input_sources``
    itself: ``reuse_sources`` rewrites that to the experiment's pooled copy from
    run 2 on, and renames it to ``input_expid``, so it stops being a pool path.
    ICMCL is the odd one out. The climate.v020 pool names it ICMCLawi3INIT at
    every resolution, since a climatology belongs to no experiment, and
    oifs.yaml hardcodes that literal for 48r1.
    """
    oifs = config.get("oifs", {})
    prepifs_dir = str(oifs.get("prepifs_dir", "") or "").rstrip("/")
    expid = str(oifs.get("prepifs_expid", "") or "")
    if key == "ICMCL_INIT":
        icmcl_dir = str(oifs.get("icmcl_dir", "") or "").rstrip("/")
        icmcl_file = str(oifs.get("icmcl_file", "") or "")
        return f"{icmcl_dir}/{icmcl_file}" if icmcl_dir and icmcl_file else ""
    if not prepifs_dir or not expid:
        return ""
    suffix = {
        "ICMGG_INIT": str(oifs.get("ICMGG_INIT_name", "") or ""),
        "ICMSH_INIT": str(oifs.get("ICMSH_INIT_name", "") or ""),
    }.get(key, "")
    stem = {"ICMGG_INIT": "ICMGG", "ICMGG_INIUA": "ICMGG",
            "ICMSH_INIT": "ICMSH"}.get(key)
    if not stem:
        return ""
    tail = "INIUA" if key.endswith("INIUA") else "INIT"
    return f"{prepifs_dir}/{stem}{expid}{tail}{suffix}"



def _ice_chains(config):
    """setup_names of model2, model3, ... of an iterative-coupling driver."""
    names, index = [], 2
    while "model" + str(index) in config:
        names.append(config["model" + str(index)]["setup_name"])
        index += 1
    return names or ["pism"]

def prepare_environment(config):
    # --- Auto-discover the ocp-tool OASIS-regen toolchain (ice2fesom) ---------
    # esm_tools installs ocp-tool (required_plugin) and the coupled model's OASIS
    # build, so we derive their locations here instead of hardcoding them in
    # every runscript. Every value still honours an explicit runscript override.
    fesom = config["fesom"]
    general = config["general"]

    ocp_tool_dir = fesom.get("ocp_tool_dir") or _find_ocp_tool_dir()
    resolution = general.get("resolution") or (
        f"{config['oifs']['resolution']}_{fesom['resolution']}"
    )
    # Driver env: the conda env ocp-tool declares (pyfesom2 + eccodes). Worker
    # env: the OASIS/mpi4py env (default 'ece4', overridable by NAME). Both are
    # resolved to their python by conda, so only a stable env name is needed --
    # not a full path in the runscript.
    driver_py = fesom.get("ocp_weightgen_driver_py") or _conda_env_python(
        _ocp_env_name(ocp_tool_dir)
    )
    worker_py = fesom.get("ocp_weightgen_worker_py") or _conda_env_python(
        fesom.get("ocp_weightgen_worker_env", "ece4")
    )

    environment_dict = {
            "ICE_TO_FESOM": int(config["fesom"].get("use_icebergs", False).__bool__()),
            "CHANGE_OCEAN": int(config["fesom"].get("change_ocean", False).__bool__()),
            "FESOM_TO_ICE": int(config["general"]["first_run_in_chunk"]),
            "MESH_DIR_fesom": config["fesom"]["mesh_dir"],
            # Iceberg generation in ice2fesom: the fesom_icb_pism generator under
            # the ocp-tool python (python -s -m fesom_icb_pism.cli), rebuilt per
            # leg from the ice sheet's discharge and this leg's mesh.
            "ICB_BASIN_FILE": fesom.get("basin_file", ""),
            "ICB_USE_CAVITIES": int(bool(fesom.get("use_cav", False))),
            # One entry per size class ([0.1, 1, 10, 100, 1000] km2): how many real
            # icebergs of that class one model iceberg stands for. The small classes
            # dominate the count and carry little mass, so compressing them cuts
            # the advection cost without losing the icebergs that matter.
            "ICB_SCALING": ",".join(
                str(x) for x in fesom.get("scaling_factor", [1, 1, 1, 1, 1, 1])),
            # Icebergs deeper than the water at their site: deep, thin or none.
            "ICB_DRAFT": str(fesom.get("icb_draft", "none")),
            # Release days: none (all in the first step) or discharge (small
            # icebergs follow the ice sheet's discharge records over the year).
            "ICB_CALVING_SEASON": str(fesom.get("icb_calving_season", "none")),
            "ICB_SEASONAL_MAX_AREA": fesom.get("icb_seasonal_max_area", 10),
            # The leg in whole years: every year of it gets one year of discharge
            # as icebergs, released in that year. 0 if the leg is not whole years,
            # which ice2fesom refuses. Leap years as FESOM counts them.
            "ICB_LEG_YEARS": _icb_leg_years(general),
            "ICB_LEAPYEAR": int(bool(fesom.get("leapyear", False))),
            # The carried icebergs, re-seated on the new mesh before the new ones
            # are made.
            "ICB_RESTART_ISM": (
                config["fesom"].get("restart_in_sources", {}).get("icb_restart_ISM", "")),
            # Run the iceberg generation in the background of the restart remap
            # and the OASIS weight regeneration, which do not need it (see
            # ice2fesom). Off by default.
            "ICB_PREP_BACKGROUND": int(bool(general.get("icb_prep_background", False))),
            # Let the PISM chain prebuild the next leg's submesh and OASIS set:
            # couple_namcouple then saves this environment for it
            # (write_prebuild_env). Off by default.
            "COUPLE_IN_PREBUILD_IN_PISM": int(bool(general.get("couple_in_prebuild_in_pism", False))),
            "CURRENT_YEAR_fesom": general["current_date"].syear,
            # FESOM install bin/ -- holds the native mesh partitioner
            # (fesom_meshpart, built for the -is variant via
            # -DBUILD_MESHPARTITIONER=ON) that build_submesh uses instead of the
            # meshtools Singularity container (user namespaces disabled on levante).
            "FESOM_BIN_DIR": config["fesom"]["model_dir"] + "/bin",
            # Max-mesh the dynamic submesh is carved from. Defaults to the
            # running mesh (mesh_dir) but can be overridden per experiment via
            # `fesom: { max_mesh: /path/to/larger_mesh/ }` in the runscript.
            "MAX_MESH": config["fesom"].get("max_mesh", config["fesom"]["mesh_dir"]),
            # Mesh the FIRST awiesm3 chunk ran on. Normally chunk 1 runs on the full
            # (max) mesh and this stays empty. If chunk 1 is pre-staged onto a
            # submesh from the pool (couple_in skipped there), the first mesh-change
            # leg has no `previous_submesh` to fall back on and would wrongly assume
            # the old mesh was the full mesh -- set this so it uses the right one.
            "CHUNK1_MESH": config["fesom"].get("chunk1_mesh", ""),
            # Node grid-description of the max-mesh, expected inside MAX_MESH.
            "MESH_GRIDDES_fesom": config["fesom"].get("griddes_nodes", "core2_griddes_nodes.nc"),
            "MESH_ROTATED_fesom": config["fesom"]["mesh_rotated"],
            # Number of FESOM MPI tasks; the submesh must be partitioned to match.
            "NPROC_fesom": config["fesom"]["nproc"],
            "DATA_DIR_fesom": config["fesom"]["experiment_outdata_dir"],
            "RESTART_DIR_fesom": config["fesom"]["experiment_restart_in_dir"],
            "COUPLE_DIR": config["general"]["experiment_couple_dir"],
            # Run work dir (holds the generated namcouple); used by
            # fix_namcouple_feom_dim to retag the feom grid to the submesh count.
            "WORK_DIR_fesom": config["general"]["thisrun_work_dir"],
            "number_of_years_for_forcing": config["model1"]["chunk_size"],
            "CHUNK_SIZE_pism_standalone": config["model2"]["chunk_size"],
            # setup_names of the ice-sheet chains (every modelN but model1, the
            # ESM), whose markers ice2fesom requires: "pism" for one ice sheet,
            # "pism pism_nh" with Greenland as model3.
            "ICE_CHAINS": " ".join(_ice_chains(config)),
            "CHUNK_START_DATE_fesom": config["general"]["chunk_start_date"],
            "CHUNK_END_DATE_fesom": config["general"]["chunk_end_date"],
            "FUNCTION_PATH": config["fesom"]["workflow"]["subjobs"]["couple_in"]["script_dir"],
            "PYFESOM_PATH": config["fesom"].get("pyfesom_path") or _find_pyfesom_dir(),
            "EXP_ID": config["general"]["command_line_config"]["expid"],
            "iter_coup_regrid_method_ice2oce": "INTERPOLATE",
            # ocean->ice-sheet interaction method. DIRECT = hand PISM FESOM's own
            # cavity fluxes (fw -> shelfbmassflux, sst@icebase -> shelfbtemp) via
            # -ocean given: one model owns the ice-ocean interface. The default
            # OCEANTEMPSALT (-ocean th) makes PISM recompute melt from a T/S
            # column average, which fed it surface water (up to +6.5 degC at the
            # ice base) and collapsed the shelves.
            "iter_coup_interact_method_oce2ice": config["fesom"].get("oce2ice_method", "OCEANTEMPSALT"),
            # Debug: flip the o2a (rstos-backed) namcouple fields to EXPOUT so
            # OASIS dumps every exchange to netcdf (see fix_namcouple_feom_dim).
            "OASIS_EXPOUT_O2A": int(config["fesom"].get("oasis_expout_o2a", False).__bool__()),

            # --- how build_submesh carves the cavity (all default to the old way) ---
            # masked: one hop onto the max-mesh nodes with the ice draft averaged over
            # floating cells only, so ice-front drafts are not blended with the open
            # ocean's zeros. twohop (default) is the original T512 route.
            "ICE2FESOM_REMAP": fesom.get("ice2fesom_remap", "twohop"),
            # element_majority: an element straddling PISM's grounding line stays in the
            # cavity when most of its area floats, instead of being dropped because one
            # node is grounded (couplings/pism/gl_majority.py). Needs aux3d_undug.out in
            # the max mesh: the bed before its minimum-water-column dig.
            "GL_RULE": fesom.get("gl_rule", "none"),
            # fvom_init switches of a patched fesom_meshpart (see meshpart_bin): deepen
            # the bottom instead of lifting the ice base, and take an element's ice base
            # as the mean over its ice-covered nodes.
            "CAVITY_DIG": int(bool(fesom.get("cavity_dig", False))),
            "CAVITY_ICEMEAN": int(bool(fesom.get("cavity_icemean", False))),
            # Partitioner to use instead of ${model_dir}/bin/fesom_meshpart.
            "FESOM_MESHPART_BIN": fesom.get("meshpart_bin", ""),
            # Python for gl_majority.py (numpy, netCDF4, matplotlib); default python3.
            "GL_MAJORITY_PY": fesom.get("gl_majority_py", ""),
            #"BASIN_FILE": config["fesom"].get("basin_file"),
            "MACHINE": config["computer"]["name"],
            "ICEBERG_DIR": config["fesom"].get("iceberg_dir", ""),

            # --- OASIS feom grid + remap-weight regeneration (ice2fesom) ---
            # Opt-in (default off) so non-dynamic setups are unaffected. When on,
            # ice2fesom regenerates grids/masks/areas + rmp_*feom* for the new
            # submesh into ${COUPLE_DIR}/oasis_regen via ocp-tool. The driver and
            # srun-worker pythons (and ocp-tool dir / template oasis dir) are
            # site-specific and set in the runscript fesom block.
            "REGEN_OASIS_WEIGHTS": int(config["fesom"].get("regen_oasis_weights", False).__bool__()),
            # Coupled model's OASIS build (has python/pyoasis + lib/liboasis.cbind.so).
            # Built by esm_master at ${general.model_dir}/oasis; falls back to the
            # oasis3mct model_dir. Override with `fesom: { oasis_build_path: ... }`
            # if pyOASIS lives in another build.
            "OASIS_BUILD_PATH": (
                fesom.get("oasis_build_path")
                or config.get("oasis3mct", {}).get("model_dir")
                or (general.get("model_dir", "").rstrip("/") + "/oasis")),
            # Discovered from the installed ocp_tool package (see _find_ocp_tool_dir).
            "OCP_TOOL_DIR": ocp_tool_dir,
            # Resolved by conda from the env names (driver = ocp-tool's own
            # environment.yaml; worker = 'ece4'); see helpers above.
            "OCP_WEIGHTGEN_DRIVER_PY": driver_py,
            "OCP_WEIGHTGEN_WORKER_PY": worker_py,
            # PROJ database for the driver env's pyproj. The cdo/nco modules the coupling
            # loads put PROJ_LIB on the system PROJ, which that pyproj cannot read:
            # "Invalid projection: EPSG:4326 (no database context specified)". ocp-tool then
            # SKIPS the PISM ice grid with a warning only, and the ismp weight generation
            # fails later with "grid 'ismp' not found" (albedo, 2026-10-06). Point both PROJ
            # variables at the driver env's own share/proj; empty when the driver python is
            # not in a conda env, which leaves the environment untouched.
            "PROJ_LIB": _proj_share(driver_py),
            "PROJ_DATA": _proj_share(driver_py),
            "OCP_WEIGHTGEN_THREADS": config["fesom"].get("ocp_weightgen_threads", 64),
            # Account/partition for the weight-gen srun when ice2fesom runs on the
            # login node (no allocation to inherit).
            "OCP_WEIGHTGEN_ACCOUNT": config["general"].get("account", ""),
            "OCP_WEIGHTGEN_PARTITION": config["fesom"].get("ocp_weightgen_partition", "compute"),
            "OASIS_REMAP_METHOD": config["fesom"].get("oasis_remap_method", "existing"),
            # Dir providing the atmosphere (A096) + runoff (RnfO) OASIS grids to
            # seed from; feom is overwritten for the new submesh.
            "OASIS_TEMPLATE_DIR": config["fesom"].get("oasis_template_dir", ""),
            # Dir with the existing rmp_*.nc. ocp-tool only regenerates the
            # mesh-dependent (feom) weights; the unchanged ones (e.g. runoff
            # R096->RnfA) are symlinked into oasis_regen from here so the OASIS
            # staging finds the complete set. Derived from the pool layout
            # (<pool>/oasis/cy<oifs.version>/<oifs.res>-<fesom.res>/<nproc>).
            "OASIS_RMP_TEMPLATE_DIR": (
                fesom.get("oasis_rmp_template_dir")
                or (f"{general.get('pool_dir', '').rstrip('/')}/oasis/"
                    f"cy{config.get('oifs', {}).get('version', '')}/"
                    f"{config.get('oifs', {}).get('resolution', '')}-{fesom.get('resolution', '')}/"
                    f"{fesom.get('nproc', '')}")),
            # ocp-tool config template driving the full per-submesh atm-side regen
            # (OASIS A096/feom/RnfO masks + the modified OIFS ICMGG lsm/slt +
            # runoff LSM + LPJ-GUESS slt). Its input/ dirs must hold the base
            # ICMGG<expid>INIT to modify. Derived as <ocp_tool_dir>/configs/
            # <resolution>.yaml (e.g. configs/TCO95_CORE3.yaml).
            "OCP_TEMPLATE_CONFIG": (
                fesom.get("ocp_template_config")
                or f"{ocp_tool_dir}/configs/{resolution}.yaml"),
            # Output tag for the regenerated grid (output subdir + ICMGG suffix).
            "OCP_REGEN_GRID_TAG": config["fesom"].get("ocp_regen_grid_tag", "feomdyn"),
            # Write the ocean grid into the regenerated OASIS files. The weights
            # for the new mesh are built against it, so leaving it out gives a
            # leg that starts on the previous mesh's weights and dies in MCT.
            "OCP_WRITE_OASIS_GRID": (
                "True" if fesom.get("ocp_write_oasis_grid", True) else "False"),
            # ocp-tool reads the unmodified OIFS initial files from its own
            # input/openifs_input_default/, named after the experiment id in its
            # config. A fresh checkout ships only a small sample set, so the
            # files this experiment needs are linked in at runtime. Sources are
            # the ones OIFS itself uses, so the two cannot drift apart.
            "OCP_OPENIFS_INPUT_DIR": (
                f"{ocp_tool_dir}/input/openifs_input_default" if ocp_tool_dir else ""),
            "OIFS_PREPIFS_EXPID": config.get("oifs", {}).get("prepifs_expid", ""),
            "OIFS_ICMGG_INIT": _oifs_source(config, "ICMGG_INIT"),
            "OIFS_ICMGG_INIUA": _oifs_source(config, "ICMGG_INIUA"),
            "OIFS_ICMSH_INIT": _oifs_source(config, "ICMSH_INIT"),
            "OIFS_ICMCL_INIT": _oifs_source(config, "ICMCL_INIT"),

            #"FESOM_GRID_input": config["fesom"]["grid_input"],
            #"solidearth_ice_thickness_file":(
            #    config["general"]["experiment_couple_dir"] +
            #    "/ice_thickness.nc"
            #    ),
            #"ADD_UNCHANGED_ICE": config["vilma"].get("add_unchanged_ice", False),
            #"EISLASTFILE_vilma":  (
            #    config["vilma"]["experiment_input_dir"] +
            #    "/" +
            #    config["vilma"]["eislastfile"]
            #    ),
            #"RUN_NUMBER_vilma": config["general"]["run_number"],
            #"RUN_DATE_STAMP": config["general"]["run_datestamp"],
            #"LAST_RUN_DATE_STAMP": config["general"]["last_run_datestamp"],
            #"INITIAL_YEAR_vilma": config["general"]["initial_date"].syear,
            #"NYEAR_vilma_standalone": config["general"]["nyear"],
            #"FINAL_YEAR_vilma": config["general"]["final_date"].syear,
            #"EISLASTCONF_vilma":(
            #    config["vilma"]["experiment_config_dir"] +
            #    "/inp/" +
            #    config["vilma"]["eislastconf"]
            #    )

            }
    environment_dict.update(harvest_environment(config))
    # OIFS <-> ISM-mapper. Owned by couplings/pism, spliced in here only because
    # the ice links are built from the same regenerated A096 mask.
    environment_dict.update(_ismm_environment(config, environment_dict))

    #if environment_dict["ADD_UNCHANGED_ICE"] == False:
    #    environment_dict["ADD_UNCHANGED_ICE"] = 0
    #elif environment_dict["ADD_UNCHANGED_ICE"] == True:
    #    environment_dict["ADD_UNCHANGED_ICE"] = 1


    print(environment_dict)
    return environment_dict




