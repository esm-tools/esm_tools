# The 1 arc-minute DEM under which the subgrid orography is computed, by
# machine. It lives with the awiesm3 input (general.pool_dir of that setup),
# which the PISM chain does not see.
ISM_SSO_FINE_OROGRAPHY = {
    "levante": "/work/ab0246/a270092/input/oifs-48r1/etopo1/ETOPO1_Ice_c_gmt4.grd",
    "albedo": "/albedo/pool/oifs-48r1/etopo1/ETOPO1_Ice_c_gmt4.grd",
}


def prepare_environment(config):
    default_input_grid = config["general"]["experiment_couple_dir"] +"/ice.griddes"
    ism_orog_coupled = bool(config["general"].get(
        "ism_orog_coupled",
        "awiesm3" in config["general"].get("model_named_queue", []),
    ))
    concurrent = config["general"].get("coupling_mode", "serial") == "concurrent"
    environment_dict = {
            "COUPLING_MODE": config["general"].get("coupling_mode", "serial"),
            "CHUNK_NUMBER": config["general"].get("chunk_number", 0),
            "COUPLING_FAIL_SUFFIX": ".pism" if concurrent else "",
            "ATMOSPHERE_TO_PISM": int(config["general"]["first_run_in_chunk"]),
            "PISM_TO_ATMOSPHERE": int(config["general"]["last_run_in_chunk"]),
            "CHUNK_START_DATE_pism": config["general"]["chunk_start_date"],
            "CHUNK_END_DATE_pism": config["general"]["chunk_end_date"],
            "CHUNK_START_YEAR_pism": config["general"]["chunk_start_date"].syear,
            "CHUNK_END_YEAR_pism": config["general"]["chunk_end_date"].syear,
            "NYEAR": config["general"]["nyear"],
            "COUPLE_DIR": config["general"]["experiment_couple_dir"],
            # Orography feedback to OIFS. With it on, pism2esm writes usurf_oifs
            # into {prefix}_pism2ece.nc and suorog patches the atmosphere's
            # orography at the next leg's init. On by default when the partner is
            # awiesm3, whose -is setup sets ECE_ISM_OROG and stages a chunk-1 file
            # that already carries usurf_oifs (suorog ABOR1s on a missing varid).
            # The awiesm3 side takes the same default from its setup, which this
            # chain does not see; general.ism_orog_coupled overrides both.
            "ISM_OROG_COUPLED": int(ism_orog_coupled),
            # The writer needs numpy, netCDF4, pyproj and eccodes. The PISM
            # couple_out environment has no bare `python` at all, and unlike the
            # fesom side it never sees OCP_WEIGHTGEN_DRIVER_PY, so the
            # interpreter has to be named here.
            "ISM_OROG_PY": config["general"].get("ism_orog_python", "python3"),
            # Subgrid orography from PISM's surface. With it on, pism2esm also
            # writes sdor/isor/anor/slor_oifs into {prefix}_pism2ece.nc
            # (make_sso_oifs.py) and OpenIFS applies them inside the footprint
            # at the next leg's init. An OpenIFS without that reader ignores
            # them. On whenever the orography is coupled. It needs a 1' DEM
            # (ETOPO1 Ice, ism_sso_fine_orography, defaulted by machine above)
            # and ocp-tool, which ism_orog_python imports unless
            # ism_sso_ocp_tool_dir names a checkout; that python also needs
            # scipy. ~45 s, 2 GB per leg.
            "ISM_SSO_COUPLED": int(ism_orog_coupled and bool(
                config["general"].get("ism_sso_coupled", True))),
            "ISM_SSO_FINE_OROGRAPHY": config["general"].get(
                "ism_sso_fine_orography",
                ISM_SSO_FINE_OROGRAPHY.get(config["computer"].get("name", ""), "")),
            "ISM_SSO_OCP_TOOL_DIR": config["general"].get("ism_sso_ocp_tool_dir", ""),
            "DOWNSCALE_TEMP": 1,
            "DOWNSCALING_LAPSE_RATE": config[config["general"]["setup_name"]].get("lapse_rate", -0.005),
            "DOWNSCALE_PRECIP": config[config["general"]["setup_name"]].get("downscale_precip", 1),
            "VERSION_pism": config[config["general"]["setup_name"]]["version"].replace("github", "").replace("index", "").replace("snowflake", "")[:3],
            "POOL_DIR_pism": config[config["general"]["setup_name"]]["pool_dir"],
            "DOMAIN_pism": config[config["general"]["setup_name"]]["domain"],
            "EXE_pism": config[config["general"]["setup_name"]]["executable"],
            "RES_pism": config[config["general"]["setup_name"]]["resolution"],
            "RUN_NUMBER_pism": config["general"]["run_number"],
            "EX_INT": config["pism"]["ex_interval"],
            "orog_reference_pism": config["pism"].get("orog_reference_pism",1),

            "YR0_pism": config["general"]["start_date"].syear,
            "M0_pism": config["general"]["start_date"].smonth,
            "D0_pism": config["general"]["start_date"].sday,

            "END_YEAR_pism": config["general"]["end_date"].syear,
            "END_MONTH_pism": config["general"]["end_date"].smonth,
            "END_DAY_pism": config["general"]["end_date"].sday,
            "MIN_MON_SELECT": int(config["pism"].get("select_min_glacial_depth", 1)),

            "CRITICAL_THK_FOR_MASK_pism": config["pism"].get("thk_threshold", 5.0), 
            "CURRENT_YEAR_pism": config["general"]["current_date"].syear,
            "EXP_ID": config["general"]["command_line_config"]["expid"],
            "OUTPUT_DIR_pism": config[config["general"]["setup_name"]]["experiment_outdata_dir"],
            "SPINUP_FILE_pism": config[config["general"]["setup_name"]]["spinup_file"],
            "CHUNK_SIZE_pism_standalone": config["model2"]["chunk_size"],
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
            "CHUNK_SIZE_pism_standalone": config["model2"]["chunk_size"],
            "iter_coup_interact_method_ice2oce": "BASALSHELF_WATER_ICEBERG_MODEL",
            "MACHINE": config["computer"]["name"],
            "account_all_fw_input": config[config["general"]["setup_name"]].get("account_all_fw_input", 0), 
            "USE_YMONMEAN": config[config["general"]["setup_name"]].get("use_ymonmean", 0),
            }
    print (environment_dict)
    return environment_dict
