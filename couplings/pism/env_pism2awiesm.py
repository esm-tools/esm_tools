import os

def _own_model_block(config):
    """The modelN block of the coupling driver that runs this chain."""
    own = config["general"]["setup_name"]
    index = 1
    while "model" + str(index) in config:
        if config["model" + str(index)].get("setup_name") == own:
            return config["model" + str(index)]
        index += 1
    return config["model2"]


def _ice_dirs(config):
    """(this ice sheet's own couple dir, the experiment's couple dir).

    The two are the same for a single ice sheet. A second one (pism_nh) keeps
    its own files in a sub-directory (its ice_couple_dir), while the files the
    ESM writes for all ice sheets, the coupling markers and the failure
    sentinel stay in the experiment's couple dir."""
    couple = config["general"]["experiment_couple_dir"]
    own = config[config["general"]["setup_name"]].get("ice_couple_dir", couple) or couple
    return own, couple


def prepare_environment(config):
    default_input_grid = config["general"]["experiment_couple_dir"] +"/ice.griddes"
    concurrent = config["general"].get("coupling_mode", "serial") == "concurrent"
    environment_dict = {
            "COUPLING_MODE": config["general"].get("coupling_mode", "serial"),
            "CHUNK_NUMBER": config["general"].get("chunk_number", 0),
            "COUPLING_FAIL_SUFFIX": ("." + config["general"]["setup_name"]) if concurrent else "",
            "ATMOSPHERE_TO_PISM": int(config["general"]["first_run_in_chunk"]),
            "PISM_TO_ATMOSPHERE": int(config["general"]["last_run_in_chunk"]),
            "CHUNK_START_DATE_pism": config["general"]["chunk_start_date"],
            "CHUNK_END_DATE_pism": config["general"]["chunk_end_date"],
            "CHUNK_START_YEAR_pism": config["general"]["chunk_start_date"].syear,
            "CHUNK_END_YEAR_pism": config["general"]["chunk_end_date"].syear,
            "NYEAR": config["general"]["nyear"],
            # COUPLE_DIR is this ice sheet's own couple dir (ice_couple_dir);
            # GLOBAL_COUPLE_DIR the experiment's, for the ESM's files, the
            # markers and the sentinel. Identical for a single ice sheet.
            "COUPLE_DIR": _ice_dirs(config)[0],
            "GLOBAL_COUPLE_DIR": _ice_dirs(config)[1],
            # setup_name of this chain: names its done-marker
            "ICE_CHAIN": config["general"]["setup_name"],
            # Orography feedback to OIFS. With it on, pism2esm writes usurf_oifs
            # into {prefix}_pism2ece.nc and suorog patches the atmosphere's
            # orography at the next leg's init. On by default when the partner is
            # awiesm3, whose -is setup sets ECE_ISM_OROG and stages a chunk-1 file
            # that already carries usurf_oifs (suorog ABOR1s on a missing varid).
            # The awiesm3 side takes the same default from its setup, which this
            # chain does not see; general.ism_orog_coupled overrides both.
            # A setting in this ice sheet's own section wins over the driver's
            # general one, which is meant for the first ice sheet: a second one
            # (pism_nh) has its own {prefix}_pism2ece.nc only once it is wired.
            "ISM_OROG_COUPLED": int(bool(config[config["general"]["setup_name"]].get(
                "ism_orog_coupled",
                config["general"].get(
                    "ism_orog_coupled",
                    "awiesm3" in config["general"].get("model_named_queue", []),
                ),
            ))),
            # The writer needs numpy, netCDF4, pyproj and eccodes. The PISM
            # couple_out environment has no bare `python` at all, and unlike the
            # fesom side it never sees OCP_WEIGHTGEN_DRIVER_PY, so the
            # interpreter has to be named here.
            "ISM_OROG_PY": config["general"].get("ism_orog_python", "python3"),
            # An ice sheet whose ocean does not move (Greenland: pism_nh sets
            # ism_region_prefix: grnl) writes its whole {prefix}_pism2ece.nc
            # itself, plit for the ISM-mapper and plit_oifs/usurf_oifs for OIFS,
            # with make_pism2ece_region.py; empty = the first ice sheet's
            # usurf_oifs-only writer, as before.
            "ISM_REGION_PREFIX": config[config["general"]["setup_name"]].get("ism_region_prefix", ""),
            # Build the next awiesm3 leg's submesh and OASIS set at the end of this
            # leg, while the awiesm3 leg still runs (prebuild_couple_in in
            # couplings/fesom). Same switch as in env_fesom.py.
            # Only the ice sheet that sets the ocean's mesh can prebuild the next
            # awiesm3 couple_in; a second one sets couple_in_prebuild_in_pism:
            # false in its own section.
            "COUPLE_IN_PREBUILD_IN_PISM": int(bool(config[config["general"]["setup_name"]].get(
                "couple_in_prebuild_in_pism",
                config["general"].get("couple_in_prebuild_in_pism", False)))),
            "COUPLE_IN_PREBUILD_TIMEOUT": config["general"].get("couple_in_prebuild_timeout", 2700),
            "DOWNSCALE_TEMP": 1, 
            "DOWNSCALING_LAPSE_RATE": config[config["general"]["setup_name"]].get("lapse_rate", -0.005),
            "DOWNSCALE_PRECIP": config[config["general"]["setup_name"]].get("downscale_precip", 1),
            "VERSION_pism": config[config["general"]["setup_name"]]["version"].replace("github", "").replace("index", "").replace("snowflake", "")[:3],
            "POOL_DIR_pism": config[config["general"]["setup_name"]]["pool_dir"],
            "DOMAIN_pism": config[config["general"]["setup_name"]]["domain"],
            "EXE_pism": config[config["general"]["setup_name"]]["executable"],
            "RES_pism": config[config["general"]["setup_name"]]["resolution"],
            "RUN_NUMBER_pism": config["general"]["run_number"],
            "EX_INT": config[config["general"]["setup_name"]]["ex_interval"],
            "orog_reference_pism": config[config["general"]["setup_name"]].get("orog_reference_pism",1),

            "YR0_pism": config["general"]["start_date"].syear,
            "M0_pism": config["general"]["start_date"].smonth,
            "D0_pism": config["general"]["start_date"].sday,

            "END_YEAR_pism": config["general"]["end_date"].syear,
            "END_MONTH_pism": config["general"]["end_date"].smonth,
            "END_DAY_pism": config["general"]["end_date"].sday,
            "MIN_MON_SELECT": int(config[config["general"]["setup_name"]].get("select_min_glacial_depth", 1)),

            "CRITICAL_THK_FOR_MASK_pism": config[config["general"]["setup_name"]].get("thk_threshold", 5.0), 
            "CURRENT_YEAR_pism": config["general"]["current_date"].syear,
            "EXP_ID": config["general"]["command_line_config"]["expid"],
            "OUTPUT_DIR_pism": config[config["general"]["setup_name"]]["experiment_outdata_dir"],
            "SPINUP_FILE_pism": config[config["general"]["setup_name"]]["spinup_file"],
            "CHUNK_SIZE_pism_standalone": _own_model_block(config)["chunk_size"],
            "INPUT_FILE_pism": config[config["general"]["setup_name"]].get("cli_input_file_pism"),
            "first_year_in_chunk_input": config[config["general"]["setup_name"]]["experiment_input_dir"] + "/" + config["general"]["expid"] + "_pismr_input_"  + config["general"]["chunk_start_date"].syear + "0101-" + str(int( config["general"]["chunk_start_date"].syear ) + int( config["general"]["nyear"] - 1 )) + "1231.nc", 
            "last_year_in_chunk_restart": config[config["general"]["setup_name"]]["restart_out_targets"]["restart"],
            "PISM_TO_OCEAN": int(config[config["general"]["setup_name"]].get("iceberg_coupling", False).__bool__()),
            "OCEAN_TO_PISM": int(config["general"]["first_run_in_chunk"]),
            "fesom_use_iceberg": int(config[config["general"]["setup_name"]].get("iceberg_coupling", False).__bool__()),
            "CURRENT_YEAR_pism": config["general"]["current_date"].syear,
            "END_YEAR_pism": config["general"]["end_date"].syear,
            "EXP_ID": config["general"]["command_line_config"]["expid"],
            #"ICEBERG_DIR": config["general"]["iceberg_dir"], 
            "OUTPUT_DIR_pism": config[config["general"]["setup_name"]]["experiment_outdata_dir"],
            "SPINUP_FILE_pism": config[config["general"]["setup_name"]]["spinup_file"],
            #"MESH_DIR_fesom": config["general"]["mesh_dir"],
            "FUNCTION_PATH": config[config["general"]["setup_name"]]["workflow"]["subjobs"]["couple_in"]["script_dir"],
            "CHUNK_SIZE_pism_standalone": _own_model_block(config)["chunk_size"],
            "iter_coup_interact_method_ice2oce": "BASALSHELF_WATER_ICEBERG_MODEL",
            "MACHINE": config["computer"]["name"],
            "account_all_fw_input": config[config["general"]["setup_name"]].get("account_all_fw_input", 0), 
            "USE_YMONMEAN": config[config["general"]["setup_name"]].get("use_ymonmean", 0),
            }
    print (environment_dict)
    return environment_dict
