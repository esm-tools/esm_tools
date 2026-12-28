"""Coupling environment for the ESM side (ECHAM/JSBACH + FESOM).

Same as the single ice sheet version, plus the ice domain registry:
ICE_DOMAINS tells ice2echam and ice2fesom which ice sheets to loop
over and reduce.
"""

import os
import sys

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))

import ice_domain_env  # noqa: E402


def fesom_use_cavity_setting(config):
    """FESOM's use_cavity as "1"/"0" if the runscript sets it, else "".

    From the runscript's namelist changes, else the top level keys
    use_cavity / use_cav some runscripts set.
    """
    fesom = config["fesom"]
    changes = (fesom.get("namelist_changes") or {}).get("namelist.config") or {}
    value = (changes.get("run_config") or {}).get(
        "use_cavity", fesom.get("use_cavity", fesom.get("use_cav"))
    )
    if value is None:
        return ""
    if isinstance(value, str):
        value = value.strip().strip(".").lower() in ("true", "t", "1", "yes")
    return str(int(bool(value)))


def fesom_use_cavity(config):
    """FESOM's use_cavity as 0/1 from the runscript (0 if it does not set it)."""
    return int(fesom_use_cavity_setting(config) or 0)


def chunk_number(config):
    """general.chunk_number as int, like chunky_parts.set_first_coupling_chunk
    (a string "1" must not skip the continuation's staging and checks)."""
    return int(config["general"].get("chunk_number", 1))


def first_coupling_chunk(config):
    """Does this chunk start the coupling? (chunky_parts.set_first_coupling_chunk)"""
    general = config["general"]
    return bool(general.get("first_coupling_chunk", chunk_number(config) == 1))


# Model inputs that ice2echam reads from the experiment's input directories
# (unit.24: orography and its reference; unit.90/.91: CALNORO; jsbach.nc,
# lctlib.def: glacier mask and vegetation). prepcompute stages them, which in
# chunk 1 of a continuation comes only after the couple_in.
CONTINUATION_INPUTS = (
    ("echam", ("jansurf", "vltclim", "vgratclim")),
    ("jsbach", ("jsbach", "lctlib")),
)


def _input_source(comp, category):
    """Full source path of an input category, or "" if not a plain file path.

    Resolved configs key input_sources by category; unresolved ones go
    through input_files (category -> source key).
    """
    sources = comp.get("input_sources") or {}
    source = sources.get(category)
    if source is None:
        key = (comp.get("input_files") or {}).get(category)
        source = sources.get(key) if key is not None else None
    return source if isinstance(source, str) else ""


def continuation_inputs(config):
    """Sources and targets of CONTINUATION_INPUTS, each a comma separated list.

    Only in chunk 1 of an experiment that continues another one; ("", "")
    otherwise. ice2echam_stage_continuation_inputs copies each source that
    exists to its target if the target is missing. The source is this
    experiment's own (the one prepcompute uses next): for jsbach.nc that is
    the copied couple dir's latest_jsbach_init_file.nc
    (jsbach.yaml, general.first_coupling_chunk). Comma separated because the
    environment is written as unquoted export lines.
    """
    if chunk_number(config) != 1 or first_coupling_chunk(config):
        return "", ""
    sources, targets = [], []
    for name, categories in CONTINUATION_INPUTS:
        comp = config.get(name) or {}
        input_dir = comp.get("experiment_input_dir", "")
        if not input_dir:
            continue
        for category in categories:
            # name in the work dir: input_in_work, or in the resolved config
            # (where that is gone) the file name of input_targets
            work_name = (comp.get("input_in_work") or {}).get(category) or (
                comp.get("input_targets") or {}
            ).get(category)
            if not isinstance(work_name, str) or not work_name:
                continue
            sources.append(_input_source(comp, category) or "missing:" + name + "." + category)
            targets.append(os.path.join(input_dir, os.path.basename(work_name)))
    return ",".join(sources), ",".join(targets)


def fesom_disch_files(config):
    """FESOM's disch_file (the iceberg plugin's input) as a comma separated list.

    Comma, not space: ESM-Tools writes the environment as unquoted
    ``export NAME=value`` lines, so a space would keep only the first file
    (flextest_20261123, chunk 4: exit 76 with both files in disch_file).
    Empty when FESOM has no icebergs, and in the chunk that starts the
    coupling, where the plugin reads ini_disch_file instead
    (ice2fesom_check_disch_files then skips). Chunk 1 of a continuation
    experiment is no such start (general.first_coupling_chunk).
    """
    if first_coupling_chunk(config):
        return ""
    value = config["fesom"].get("disch_file", "")
    if isinstance(value, (list, tuple)):
        return ",".join(str(v) for v in value if v)
    return ",".join(str(value or "").split())


def prepare_environment(config):
    environment_dict = {
            # general
            "COUPLE_DIR": config["general"]["experiment_couple_dir"],
            "EXP_ID": config["general"]["command_line_config"]["expid"],
            "WORK_DIR": config["general"]["thisrun_work_dir"],
            # NOTE: AWIESM is a *coupled* setup, so esm_parser folds the runscript's
            # "awiesm:" section into "general" and deletes it (esm_parser.py, "if coupled_setup").
            # config["awiesm"] therefore does not exist here -- read the component instead.
            # All consumers use ${FUNCTION_PATH}/../<dir>/..., so echam vs fesom is equivalent.
            "FUNCTION_PATH": config["echam"]["workflow"]["subjobs"]["couple_in"]["script_dir"],
            "MACHINE": config["computer"]["name"],
            "CHUNK_SIZE": config["general"]["this_chunk_size"],  #!!!
            # run counter, compared with the stamp of each domain's
            # ice_file_for_atmosphere.nc (ice_domain_check_fresh)
            "CHUNK_NUMBER_awiesm": config["general"]["chunk_number"],
            # 1: chunk 1 of an experiment that continues another one
            # (general.iterative_coupling_continues); ice2echam then checks
            # that the copied coupling state is there (ice2echam_check_continuation)
            "ICE_COUPLING_CONTINUES": int(
                chunk_number(config) == 1 and not first_coupling_chunk(config)
            ),
            # model inputs ice2echam needs before prepcompute stages them
            # (ice2echam_stage_continuation_inputs); empty unless continuing
            "CONTINUATION_INPUT_SOURCES": continuation_inputs(config)[0],
            "CONTINUATION_INPUT_TARGETS": continuation_inputs(config)[1],
            
            # ECHAM
            "ICE_TO_ECHAM": int(config["general"]["first_run_in_chunk"]),
            "ECHAM_TO_ICE": int(config["general"]["last_run_in_chunk"]),
            "RES_echam": config["echam"]["resolution"], 
            "RESTART_DIR_echam": config["echam"]["experiment_restart_out_dir"],
            "DATA_DIR_echam": config["echam"]["experiment_outdata_dir"],
            "INIT_DIR_echam": config["echam"]["experiment_input_dir"],
            "CHUNK_START_DATE_echam": config["general"]["chunk_start_date"],
            "CHUNK_END_DATE_echam": config["general"]["chunk_end_date"],
            "END_YEAR_echam": config["general"]["chunk_end_date"].syear,
            "END_MONTH_echam": config["general"]["chunk_end_date"].smonth,
            "END_DAY_echam": config["general"]["chunk_end_date"].sday,
            "FORCING_DIR_jsbach": config["jsbach"]["experiment_input_dir"],
            # regenerated JSBACH init file (set_glacial_mask_jsbach_update_init_file):
            # year of the pool's cover types, dynamic vegetation, and whether
            # it replaces jsbach.nc only where the glacier mask changed
            "JSBACH_INIT_YEAR": config["jsbach"].get("jsbach_init_year", 1850),
            "JSBACH_INIT_DYNVEG": str(config["jsbach"].get("jsbach_init_dynveg", True)),
            "JSBACH_INIT_UPDATE": config["jsbach"].get("jsbach_init_update", "changed_cells"),
            "RESTART_DIR_jsbach": config["jsbach"]["experiment_restart_out_dir"],
            "POOL_DIR_jsbach": config["computer"]["pool_dir"],
            "POOL_DIR_echam": config["computer"]["pool_dir"],
            
            # FESOM
            "ICE_TO_FESOM": int(config["general"]["first_run_in_chunk"]),
            "FESOM_TO_ICE": int(config["general"]["last_run_in_chunk"]),
            "MESH_DIR_fesom": config["fesom"]["mesh_dir"],
            "DATA_DIR_fesom": config["fesom"]["experiment_outdata_dir"],
            "CHUNK_START_DATE_fesom": config["general"]["chunk_start_date"],
            "CHUNK_END_DATE_fesom": config["general"]["chunk_end_date"],
            "ICEBERG_DIR": config["fesom"].get("iceberg_dir", ""),
            
            # user defined input
            "ISM_TO_ECHAM_update_orography": int(config["echam"].get("update_ice_orography", True).__bool__()), 
            "ISM_TO_ECHAM_update_glacial_mask": int(config["echam"].get("update_glacial_mask", True).__bool__()), 
            "ISM_TO_ECHAM_update_land_runoff": int(config["echam"].get("update_land_runoff", True).__bool__()),
            "oro_update_mod": config["echam"].get("oro_update_mod", 1),
            # ECHAM height handed to the ice sheet for the lapse-rate downscaling:
            # GEOSP (surface geopotential / g of the model output, default) or
            # OROMEA (mean orography of the restart); RUNNING.md, oro_update_var
            "oro_update_var": config["echam"].get("oro_update_var", "GEOSP"),
            # high-res orography reference on the first orography update of an
            # experiment (update_orography_init_high_res_reference in
            # echam/coupling_ice2echam.functions)
            "oro_hi_res_parent_file": config["echam"].get("oro_hi_res_parent_file", ""),
            "oro_hi_res_on_mismatch": config["echam"].get("oro_hi_res_on_mismatch", "abort"),
            "oro_hi_res_tolerance": config["echam"].get("oro_hi_res_tolerance", 100),
            # how the ice sheet's orography change reaches the ECHAM grids, and
            # where the T63 OROMEA comes from (see update_orography_to_echam_grid
            # and update_orography_lo_res_from_high_res)
            "oro_regrid_method": config["echam"].get("oro_regrid_method", "remapcon"),
            # check of the new OROMEA against the ice sheet surface
            # (update_orography_check_against_ice)
            "oro_ice_check": config["echam"].get("oro_ice_check", "warn"),
            "oro_ice_check_mean_tolerance": config["echam"].get("oro_ice_check_mean_tolerance", 50),
            "oro_ice_check_p95_tolerance": config["echam"].get("oro_ice_check_p95_tolerance", 200),
            "oro_ice_check_min_thk": config["echam"].get("oro_ice_check_min_thk", 500),
            "oro_lo_res_source": config["echam"].get("oro_lo_res_source", "high_res"),
            # ECHAM-grid partner of the T511 orography reference and its check
            # (update_orography_lo_res_reference). Empty = ${INIT_DIR_echam}/unit.24.
            # Paleo setups with a glacial unit.24 (LGM_glac1d, ...) must point this
            # at the present-day jan_surf of the same resolution.
            "oro_lo_res_reference_file": config["echam"].get("oro_lo_res_reference_file", ""),
            "oro_lo_res_reference_check": config["echam"].get("oro_lo_res_reference_check", "abort"),
            "oro_lo_res_reference_max_frac": config["echam"].get("oro_lo_res_reference_max_frac", 0.05),
            # river routes that follow the ice sheets (echam/coupling_ice2hd.functions)
            "river_routing": config["echam"].get("river_routing", "none"),
            # the routes the experiment starts with: hdmodel.hdpara_file if the
            # runscript sets one, else the pool's hdpara.nc
            "HD_UPDATE_START_FILE": config["echam"].get(
                "river_routing_start_file",
                config.get("hdmodel", {}).get(
                    "hdpara_file",
                    os.path.join(config.get("hdmodel", {}).get("input_dir", ""), "hdpara.nc"),
                ),
            ),
            "HD_UPDATE_SIF": config["echam"].get(
                "river_routing_sif", "/work/ab0246/a270077/containers/dynamichd_latest.sif"
            ),
            "HD_UPDATE_SINGULARITY_MODULE": config["echam"].get(
                "river_routing_singularity_module", "singularity/3.8.5-gcc-11.2.0"
            ),
            "RESTART_DIR_hdmodel": config.get("hdmodel", {}).get(
                "experiment_restart_out_dir",
                os.path.join(config["general"].get("experiment_dir", ""), "restart", "hdmodel"),
            ),
            "HD_UPDATE_WISO": int(bool(config["general"].get("with_wiso", False))),
            "HD_UPDATE_TMPDIR": config["echam"].get("river_routing_tmpdir", ""),
            "HD_UPDATE_BASE_OROGRAPHY": config["echam"].get("river_routing_base_orography", ""),
            "river_routing_min_change": config["echam"].get("river_routing_min_change", 50),
            # sea level from all ice domains for the PISM domains
            # (sealevel/coupling_ice2sealevel.functions): none | global_mean | selen.
            # The runscript's awiesm: section is folded into general.
            "SEA_LEVEL_COUPLING": str(config["general"].get("sea_level_coupling", "none")),
            # selen: build (sle.exe, sha.exe, DATA/), Green's functions for the
            # interval, and the run (utils/sea_level_selen.py)
            "SEA_LEVEL_SELEN_DIR": config["general"].get(
                "sea_level_selen_dir", "/work/ab0246/a270124/software/selen"),
            "SEA_LEVEL_SELEN_GF_DIR": config["general"].get("sea_level_selen_gf_dir", ""),
            "SEA_LEVEL_SELEN_INTERVAL": config["general"].get("sea_level_selen_interval", 100),
            "SEA_LEVEL_SELEN_RES": config["general"].get("sea_level_selen_resolution", 44),
            "SEA_LEVEL_SELEN_LMAX": config["general"].get("sea_level_selen_lmax", 128),
            "SEA_LEVEL_SELEN_NV": config["general"].get("sea_level_selen_layers", 5),
            "SEA_LEVEL_SELEN_IROT": config["general"].get("sea_level_selen_rotation", 2),
            "SEA_LEVEL_SELEN_ITERATIONS": str(config["general"].get("sea_level_selen_iterations", "2,2")),
            "SEA_LEVEL_SELEN_THREADS": config["general"].get("sea_level_selen_threads", 16),
            # SELEN's state: present-day Earth + the coupled load (anomaly) or
            # PISM's own bed and ice inside the domains (pism), RUNNING.md 4a
            "SEA_LEVEL_SELEN_STATE": str(config["general"].get("sea_level_selen_state", "anomaly")),
            "ECHAM_ALBEDO_ON_GLACIERS": config["echam"].get("albedo_on_glaciers", 0.7),
            "ECHAM_GLACIAL_THRESHOLD": config["echam"].get("glacial_threshold", 0.5),
            "paleo_time": config["echam"].get("paleo_time", "pi"),
            # T511 reference orography: a file, "none" (low-resolution path),
            # or empty for the defaults (update_orography_set_hi_res_init_oro)
            "ORO_HIGH_RES_REFERENCE_FILE": config["echam"].get("oro_high_res_reference_file", ""),
            # netcdf-fortran library path for CALNORO; empty: machine default
            "CALNORO_LD_LIBRARY_PATH": config["echam"].get("calnoro_ld_library_path", ""),
            
            "MESH_ROTATED_fesom": config["fesom"]["mesh_rotated"], #??? TEST
            "iter_coup_regrid_method_ice2oce": config["fesom"].get("iter_coup_regrid_method_ice2oce", "INTERPOLATE"),
            
            # constant hosing into one region of FESOM nodes, on top of the
            # ice sheet hosing (distribute_total_discharge_over_ocean)
            "CONSTANT_FRESHWATER_HOSING": config["fesom"].get("constant_landice_hosing", ""),
            "CONSTANT_FRESHWATER_HOSING_UNIT": config["fesom"].get("constant_landice_hosing_unit", "Sv"),
            "CONSTANT_FRESHWATER_HOSING_NODES": config["fesom"].get("constant_landice_hosing_nodes", ""),
            # old spelling: a file holding the value in m/s
            "CONSTANT_FRESHWATER_HOSING_FILE": config["fesom"].get("constant_landice_hosing_file", ""),
            "CELL_AREA_FESOM_FILE": config["fesom"].get("cell_area_fesom_file", "fesom.mesh.diag.nc"),
            "PYFESOM_PATH": config["fesom"].get("pyfesom_path", "/pf/a/a270124/pyfesom2/"),
            "iter_coup_interact_method_oce2ice": config["fesom"].get(
                "iter_coup_interact_method_oce2ice", "OCEANTEMPSALT"
            ),

            # Gate for building the iceberg discharge in ice2fesom. Follows the
            # FESOM iceberg switch: "with_icb"/"use_icebergs" is what the
            # fesom-2.5/2.6 configs use, "fesom_use_iceberg" is the older
            # spelling still found in runscripts.
            "FESOM_PREP_ICEBERG_DISCHARGE": int(bool(
                config["fesom"].get(
                    "use_icebergs",
                    config["fesom"].get(
                        "fesom_use_iceberg",
                        config["general"].get("with_icb", False),
                    ),
                )
            )),

            # FESOM ice shelf cavities (namelist.config run_config:use_cavity).
            # ice2fesom checks it against each ice domain's cavity_coupling
            # (distribute_total_discharge_over_ocean). A value the runscript
            # sets wins: the namelist.config in the run's config folder can be
            # a leftover of an interrupted prepare without the runscript's
            # namelist changes (alltest_20261201, 3141: exit 75). That file
            # counts only when the runscript does not set use_cavity.
            "FESOM_USE_CAVITY_OCEAN": fesom_use_cavity(config),
            "FESOM_USE_CAVITY_FROM_RUNSCRIPT": int(fesom_use_cavity_setting(config) != ""),
            # checked against the discharge files the ice domains made
            # (ice2fesom_check_disch_files)
            "FESOM_DISCH_FILES": fesom_disch_files(config),
            "FESOM_NAMELIST_CONFIG": os.path.join(
                config["fesom"].get("thisrun_config_dir", ""), "namelist.config"
            ),

            # Wherever the ice sheets have to be merged into one global field
            # (iceberg discharge for the FESOM iceberg module) the domains may
            # live on different grids and need a common target grid. Defaults
            # to the ECHAM grid, which every domain can be remapped to.
            "ICE_DISCHARGE_TARGET_GRID": config["fesom"].get(
                "ice_discharge_target_grid",
                config["echam"]["resolution"] + "grid",
            ),
            "ICE_DISCHARGE_REMAP": config["fesom"].get(
                "ice_discharge_remap", "remapcon2"
            ),
            }

    # ICE_DOMAINS + the per domain box/weight attributes. This is what turns
    # the ECHAM and FESOM side into a loop over an arbitrary number of ice
    # sheets instead of the hard coded nh/sh pair.
    environment_dict.update(ice_domain_env.ice_domain_environment(config))

    print(environment_dict)
    return environment_dict




