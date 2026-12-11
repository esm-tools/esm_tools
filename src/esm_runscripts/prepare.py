import copy
import glob
import os
import sys

import questionary
import yaml
from loguru import logger

import esm_parser
import esm_utilities
from esm_calendar import Calendar, Date
from esm_plugin_manager import install_missing_plugins
from esm_tools import __version__ as esm_tools_version
from esm_tools import user_error, user_note

from . import batch_system, helpers


def run_job(config):
    helpers.evaluate(config, "prepare", "prepare_recipe")
    return config


def mini_resolve_variable_date_file(date_file, config):
    while "${" in date_file:
        pre, post = date_file.split("${", 1)
        variable, post = post.split("}", 1)
        if "." in variable:
            variable_section, variable = variable.split(".")
            answer = config[variable_section].get(variable)
        else:
            answer = config["general"].get(variable)
            if not answer:
                answer = config.get("env", {}).get(variable)
                if not answer:
                    try:
                        assert variable.startswith("env.") or variable.startswith(
                            "general."
                        )
                    except AssertionError:
                        logger.error(
                            "The date file contains a variable which is not in the >>env<< or >>general<< section. This is not allowed!"
                        )
                        logger.error(f"date_file = {date_file}")
                        sys.exit(1)
        date_file = f"{pre}{answer}{post}"
    return date_file


def _read_date_file(config):
    import os

    date_file = (
        f"{config['general']['experiment_dir']}/scripts"
        f"/{config['general']['expid']}_{config['general']['setup_name']}.date"
    )

    date_file = mini_resolve_variable_date_file(date_file, config)

    if os.path.isfile(date_file):
        logger.debug(f"Date file read from {date_file}")
        with open(date_file) as date_file:
            date, run_number = date_file.readline().strip().split()
            run_number = int(run_number)
        write_file = False
    else:
        logger.debug(f"No date file found {date_file}")
        date = config["general"].get("initial_date", "18500101")
        run_number = 1
        write_file = True
    config["general"]["run_number"] = run_number
    config["general"]["current_date"] = date
    logger.info(f"Initializing run_number={run_number} and date={date}")
    return config


def check_model_lresume(config):
    if config["general"]["run_number"] != 1:
        for model in config["general"]["valid_model_names"]:
            config[model]["lresume"] = True
    else:
        # Did the user give a value? If yes, keep it, if not, first run:
        for model in config["general"]["valid_model_names"]:
            if "lresume" in config[model]:
                user_lresume = config[model]["lresume"]
            else:
                user_lresume = False

            if isinstance(user_lresume, str) and "${" in user_lresume:
                user_lresume = esm_parser.find_variable(
                    model, user_lresume, config, [], []
                )
            if isinstance(user_lresume, str):

                if user_lresume == "0" or user_lresume.upper() == "FALSE":
                    user_lresume = False
                elif user_lresume == "1" or user_lresume.upper() == "TRUE":
                    user_lresume = True
            elif isinstance(user_lresume, int):
                if user_lresume == 0:
                    user_lresume = False
                elif user_lresume == 1:
                    user_lresume = True
            config[model]["lresume"] = user_lresume
    for model in config["general"]["valid_model_names"]:
        # Check if lresume contains a variable which might be set in a different model, and resolve this case
        if (
            "lresume" in config[model]
            and isinstance(config[model]["lresume"], str)
            and "${" in config[model]["lresume"]
        ):
            lr = esm_parser.find_variable(
                model, config[model]["lresume"], config, [], []
            )
            config[model]["lresume"] = eval(lr)
    return config


def resolve_some_choose_blocks(config):
    esm_parser.choose_blocks(config, blackdict=config._blackdict)
    return config


def _initialize_calendar(config):
    config = set_restart_chunk(config)
    config = set_leapyear(config)
    config = set_overall_calendar(config)
    if config["general"]["reset_calendar_to_last"]:
        config = find_last_prepared_run(config)
    config = set_most_dates(config)
    if not "iterative_coupling" in config["general"]:
        config["general"]["chunk_number"] = 1

        if config["general"]["run_number"] == 1:
            config["general"]["first_run_in_chunk"] = True
        else:
            config["general"]["first_run_in_chunk"] = False
        if config["general"]["next_date"] >= config["general"]["final_date"]:
            config["general"]["last_run_in_chunk"] = True
        else:
            config["general"]["last_run_in_chunk"] = False
    return config


def set_restart_chunk(config):
    nyear, nmonth, nday, nhour, nminute, nsecond = 0, 0, 0, 0, 0, 0
    nyear = int(config["general"].get("nyear", nyear))
    if not nyear:
        nmonth = int(config["general"].get("nmonth", nmonth))
    if not nyear and not nmonth:
        nday = int(config["general"].get("nday", nday))
    if not nyear and not nmonth and not nday:
        nhour = int(config["general"].get("nhour", nhour))
    if not nyear and not nmonth and not nday and not nhour:
        nminute = int(config["general"].get("nminute", nminute))
    if not nyear and not nmonth and not nday and not nhour and not nminute:
        nsecond = int(config["general"].get("nsecond", nsecond))
    if (
        not nyear
        and not nmonth
        and not nday
        and not nhour
        and not nminute
        and not nsecond
    ):
        nyear = 1
    config["general"]["nyear"] = nyear
    config["general"]["nmonth"] = nmonth
    config["general"]["nday"] = nday
    config["general"]["nhour"] = nhour
    config["general"]["nminute"] = nminute
    config["general"]["nsecond"] = nsecond
    return config


def set_leapyear(config):
    # make sure all models agree on leapyear
    if "leapyear" in config["general"]:
        for model in config["general"]["valid_model_names"]:
            config[model]["leapyear"] = config["general"]["leapyear"]
    else:
        for model in config["general"]["valid_model_names"]:
            if "leapyear" in config[model]:
                for other_model in config["general"]["valid_model_names"]:
                    if "leapyear" in config[other_model]:
                        if (
                            not config[other_model]["leapyear"]
                            == config[model]["leapyear"]
                        ):
                            logger.error(
                                "Models "
                                + model
                                + " and "
                                + other_model
                                + " do not agree on leapyear. Stopping."
                            )
                            sys.exit(43)
                    else:
                        config[other_model]["leapyear"] = config[model]["leapyear"]
                config["general"]["leapyear"] = config[model]["leapyear"]
                break

    if not "leapyear" in config["general"]:
        for model in config["general"]["valid_model_names"]:
            config[model]["leapyear"] = True
        config["general"]["leapyear"] = True
    return config


def set_overall_calendar(config):

    # set the overall calendar
    if config["general"]["leapyear"]:
        config["general"]["calendar"] = Calendar(1)
    else:
        config["general"]["calendar"] = Calendar(0)
    return config


def find_last_prepared_run(config):

    calendar = config["general"]["calendar"]
    current_date = Date(config["general"]["current_date"], calendar)
    initial_date = Date(config["general"]["initial_date"], calendar)
    delta_date = (
        config["general"]["nyear"],
        config["general"]["nmonth"],
        config["general"]["nday"],
        config["general"]["nhour"],
        config["general"]["nminute"],
        config["general"]["nsecond"],
    )

    while True:
        if current_date < initial_date:
            break

        next_date = current_date.add(delta_date)
        end_date = next_date - (0, 0, 1, 0, 0, 0)

        datestamp = (
            current_date.format(form=9, givenph=False, givenpm=False, givenps=False)
            + "-"
            + end_date.format(form=9, givenph=False, givenpm=False, givenps=False)
        )

        # Solve base_dir with variables
        base_dir = esm_parser.find_variable(
            ["general", "base_dir"], config["general"]["base_dir"], config, [], True
        )
        expid = config["general"]["expid"]
        it_coupled_model_name = config["general"]["iterative_coupled_model"]

        if os.path.isdir(f"{base_dir}/{expid}/run_{it_coupled_model_name}{datestamp}"):
            config["general"]["current_date"] = current_date
            return config

        current_date = current_date - delta_date

    logger.error("ERROR: Could not find a prepared run.")
    sys.exit(42)


def set_most_dates(config):

    calendar = config["general"]["calendar"]
    if isinstance(config["general"]["current_date"], Date):
        current_date = config["general"]["current_date"]
    else:
        current_date = Date(config["general"]["current_date"], calendar)
    delta_date = (
        config["general"]["nyear"],
        config["general"]["nmonth"],
        config["general"]["nday"],
        config["general"]["nhour"],
        config["general"]["nminute"],
        config["general"]["nsecond"],
    )

    config["general"]["delta_date"] = delta_date
    config["general"]["current_date"] = current_date
    config["general"]["start_date"] = current_date
    config["general"]["initial_date"] = Date(
        config["general"]["initial_date"], calendar
    )
    config["general"]["final_date"] = Date(config["general"]["final_date"], calendar)
    config["general"]["prev_date"] = current_date - (0, 0, 1, 0, 0, 0)

    config["general"]["next_date"] = current_date.add(delta_date)
    config["general"]["last_start_date"] = current_date - delta_date
    config["general"]["end_date"] = config["general"]["next_date"] - (0, 0, 1, 0, 0, 0)

    config["general"]["runtime"] = (
        config["general"]["next_date"] - config["general"]["current_date"]
    )

    config["general"]["total_runtime"] = (
        config["general"]["next_date"] - config["general"]["initial_date"]
    )

    config["general"]["run_datestamp"] = (
        config["general"]["current_date"].format(
            form=9, givenph=False, givenpm=False, givenps=False
        )
        + "-"
        + config["general"]["end_date"].format(
            form=9, givenph=False, givenpm=False, givenps=False
        )
    )

    config["general"]["last_run_datestamp"] = (
        config["general"]["last_start_date"].format(
            form=9, givenph=False, givenpm=False, givenps=False
        )
        + "-"
        + config["general"]["prev_date"].format(
            form=9, givenph=False, givenpm=False, givenps=False
        )
    )
    return config


def _add_all_folders(config):
    all_filetypes = [
        "analysis",
        "config",
        "log",
        "mon",
        "couple",
        "scripts",
        "ignore",
        "unknown",
        "src",
    ]
    config["general"]["out_filetypes"] = [
        "analysis",
        "log",
        "mon",
        "scripts",
        "ignore",
        "unknown",
        "outdata",
        "restart_out",
    ]
    config["general"]["in_filetypes"] = [
        "scripts",
        "input",
        "forcing",
        "bin",
        "config",
        "restart_in",
    ]
    config["general"]["reusable_filetypes"] = config["general"].get(
        "reusable_filetypes", ["bin", "src"]
    )
    # Define the files that could be reusable accross runs (external files)
    config["general"]["potentially_reusable_filetypes"] = (
        all_filetypes + config["general"]["in_filetypes"]
    )
    # Apply changes from ``--update-files`` flag
    config = helpers.update_reusable_filetypes(config)

    experiment_dir = config["general"]["experiment_dir"]
    it_coupled_model_name = config["general"]["iterative_coupled_model"]
    datestamp = config["general"]["run_datestamp"]
    config["general"][
        "thisrun_dir"
    ] = f"{experiment_dir}/run_{it_coupled_model_name}{datestamp}"

    for filetype in all_filetypes:
        config["general"]["experiment_" + filetype + "_dir"] = (
            config["general"]["experiment_dir"] + "/" + filetype + "/"
        )

    all_filetypes.append("work")
    config["general"]["all_filetypes"] = all_filetypes

    for filetype in all_filetypes:
        config["general"]["thisrun_" + filetype + "_dir"] = (
            config["general"]["thisrun_dir"] + "/" + filetype + "/"
        )

    config["general"]["work_dir"] = config["general"]["thisrun_work_dir"]

    all_model_filetypes = [
        "analysis",
        "bin",
        "config",
        "forcing",
        "input",
        "couple",
        "log",
        "mon",
        "outdata",
        "restart_in",
        "restart_out",
        "viz",
        "ignore",
    ]

    config["general"]["all_model_filetypes"] = all_model_filetypes

    for model in esm_parser.get_components(config, include=["model"]):
        for filetype in all_model_filetypes:
            if "restart" in filetype:
                filedir = "restart"
            else:
                filedir = filetype
            config[model]["experiment_" + filetype + "_dir"] = (
                config["general"]["experiment_dir"] + "/" + filedir + "/" + model + "/"
            )
            config[model]["thisrun_" + filetype + "_dir"] = (
                config["general"]["thisrun_dir"] + "/" + filedir + "/" + model + "/"
            )
            config[model]["all_filetypes"] = all_model_filetypes

    return config


def set_prev_date(config):
    import esm_parser

    """Sets several variables relevant for the previous date. Loops over all models in ``valid_model_names``, and sets model variables for:
    * ``prev_date``
    """
    for model in config["general"]["valid_model_names"]:
        if "time_step" in config[model] and not (
            isinstance(config[model]["time_step"], str)
            and "${" in config[model]["time_step"]
        ):
            config[model]["prev_date"] = config["general"]["current_date"] - (
                0,
                0,
                0,
                0,
                0,
                int(config[model]["time_step"]),
            )
            config[model]["last_parent_date"] = config[model]["prev_date"] - (
                0,
                0,
                0,
                0,
                0,
                int(config[model]["time_step"]),
            )

        # NOTE(PG, MAM): Here we check if the time step still has a variable which might be set in a different model, and resolve this case
        elif "time_step" in config[model] and (
            isinstance(config[model]["time_step"], str)
            and "${" in config[model]["time_step"]
        ):
            dt = esm_parser.find_variable(
                model, config[model]["time_step"], config, [], []
            )
            config[model]["prev_date"] = config["general"]["current_date"] - (
                0,
                0,
                0,
                0,
                0,
                int(dt),
            )
            config[model]["last_parent_date"] = config[model]["prev_date"] - (
                0,
                0,
                0,
                0,
                0,
                int(dt),
            )

        else:
            config[model]["prev_date"] = config["general"]["prev_date"]
    return config


def set_parent_info(config):
    """Sets several variables relevant for the previous date. Loops over all models in ``valid_model_names``, and sets model variables for:
    * ``parent_expid``
    * ``parent_date``
    * ``parent_restart_dir``
    """

    # Make sure "ini_parent_dir" and "ini_restart_dir" both work:
    for model in config["general"]["valid_model_names"]:
        # If only ini_restart_* variables are used in runcscript, set ini_parent_* to the same values
        if not "ini_parent_dir" in config[model]:
            if "ini_restart_dir" in config[model]:
                config[model]["ini_parent_dir"] = config[model]["ini_restart_dir"]
        if not "ini_parent_exp_id" in config[model]:
            if "ini_restart_exp_id" in config[model]:
                config[model]["ini_parent_exp_id"] = config[model]["ini_restart_exp_id"]
        if not "ini_parent_date" in config[model]:
            if "ini_restart_date" in config[model]:
                config[model]["ini_parent_date"] = config[model]["ini_restart_date"]

    # check if parent is defined in esm_tools style
    # (only given for setup)
    setup = config["general"]["setup_name"]
    if not setup in config:
        setup = "general"
    if "ini_parent_exp_id" in config[setup]:
        for model in config["general"]["valid_model_names"]:
            if not "ini_parent_exp_id" in config[model]:
                config[model]["ini_parent_exp_id"] = config[setup]["ini_parent_exp_id"]
    if "ini_parent_date" in config[setup]:
        for model in config["general"]["valid_model_names"]:
            if not "ini_parent_date" in config[model]:
                config[model]["ini_parent_date"] = config[setup]["ini_parent_date"]
    if "ini_parent_dir" in config[setup]:
        for model in config["general"]["valid_model_names"]:
            if not "ini_parent_dir" in config[model]:
                config[model]["ini_parent_dir"] = (
                    config[setup]["ini_parent_dir"] + "/" + model
                )

    # Get correct parent info
    for model in config["general"]["valid_model_names"]:
        if config[model]["lresume"] == True and config["general"]["run_number"] == 1:
            config[model]["parent_expid"] = config[model]["ini_parent_exp_id"]
            if "parent_date" not in config[model]:
                config[model]["parent_date"] = config[model]["ini_parent_date"]
            config[model]["parent_restart_dir"] = config[model]["ini_parent_dir"]
        else:
            config[model]["parent_expid"] = config["general"]["expid"]
            if "parent_date" not in config[model]:
                config[model]["parent_date"] = config[model]["prev_date"]
            config[model]["parent_restart_dir"] = config[model][
                "experiment_restart_in_dir"
            ]
    return config


def add_vcs_info(config):
    """
    Adds version control system information in a plain text yaml file under the
    experiment log directory for both the models and the esm-tools.

    The VCS info of a model is read from the experiment's own frozen source
    snapshot in ``config[model]["model_dir_snapshot"]`` (see
    ``esm_runscripts.prepcompute.snapshot_model_sources``), rather than from the
    shared, mutable central model checkout in ``config[model]["model_dir"]``.
    That snapshot is created once per experiment and reused for every
    subsequent segment, so the VCS info recorded here is stable for the
    lifetime of the experiment, even if the shared checkout keeps moving on
    underneath it. Without a snapshot (``general.snapshot_model_src_dirs`` not
    set), ``model_dir`` is read directly.

    This writes the VCS info to two places:

    1. A per-run file under ``thisrun_log_dir``, so every segment has a
       record of what it saw.
    2. A single, stable "initial" file under ``experiment_log_dir`` (written
       only the first time it does not yet exist), which
       ``check_vcs_info_against_last_run`` treats as the experiment's
       canonical reference.

    It is also stored on ``config["general"]["vcs_info"]``, so that it ends
    up in ``finished_config.yaml`` as well.

    If no model's binaries (``bin_sources``) changed in size or modification
    time since the previous run, the models' VCS info of that run is reused
    instead of running the git commands again.

    Parameters
    ----------
    config : dict
        The experiment configuration

    Returns
    -------
    config : dict
        The experiment configuration
    """
    exp_vcs_info_file = f"{config['general']['thisrun_log_dir']}/{config['general']['expid']}_vcs_info.yaml"
    initial_vcs_info_file = f"{config['general']['experiment_log_dir']}/{config['general']['expid']}_vcs_info_initial.yaml"
    logger.debug("Experiment information is being stored for usage under:")
    logger.debug(f">>> {exp_vcs_info_file}")
    last_vcs_info_file = f"{config['general']['experiment_log_dir']}/{config['general']['expid']}_vcs_info_last.yaml"
    last_vcs_info = _read_last_vcs_info(last_vcs_info_file)
    # plain str: config values carry provenance
    all_models = [str(model) for model in config.get("general", {}).get("models", [])]
    bins = _bin_fingerprint(config, all_models)
    binaries_unchanged = bool(bins) and last_vcs_info.get("bins") == bins
    vcs_versions = {}
    for model in all_models:
        if binaries_unchanged and model in last_vcs_info.get("vcs", {}):
            logger.debug(f"Binaries unchanged, reusing the VCS info of {model}")
            vcs_versions[model] = last_vcs_info["vcs"][model]
            continue
        logger.debug(f"Locating {model}")
        model_dir = config[model].get("model_dir_snapshot") or config[model].get(
            "model_dir"
        )
        if not model_dir:
            vcs_versions[model] = f"No model_dir defined for {model}."
            continue
        if helpers.is_git_repo(model_dir):
            vcs_versions[model] = helpers.get_all_git_info(model_dir)
        else:
            vcs_versions[model] = "Not a git-controlled model!"

    # NOTE(PG): There is no good way to get the repo directory from the config,
    # this may at least be a good start:
    esm_tools_repo = config.get("general", {}).get("esm_configs_dir")
    if esm_tools_repo is not None:
        esm_tools_repo = f"{esm_tools_repo}/../"
        if helpers.is_git_repo(esm_tools_repo):
            vcs_versions["esm_tools"] = helpers.get_all_git_info(esm_tools_repo)
        else:  # installed as a package, not from a git checkout
            vcs_versions["esm_tools"] = {"version": esm_tools_version}
    else:
        # FIXME(PG): This should absolutely never happen. The error message could use a better wording though...
        user_error(
            "esm_tools doesn't know where it's own install location is. Something is very seriously wrong."
        )
    # safe_dump: the files are read back with safe_load in the next segment
    with open(exp_vcs_info_file, "w") as f:
        yaml.safe_dump(vcs_versions, f)

    if not os.path.isfile(initial_vcs_info_file):
        os.makedirs(os.path.dirname(initial_vcs_info_file), exist_ok=True)
        with open(initial_vcs_info_file, "w") as f:
            yaml.safe_dump(vcs_versions, f)

    with open(last_vcs_info_file, "w") as f:
        yaml.safe_dump({"bins": bins, "vcs": vcs_versions}, f)

    config["general"]["vcs_info"] = vcs_versions
    return config


def _bin_fingerprint(config, models):
    """Size and modification time of the ``bin_sources`` files of all *models*.

    Keyed by model and category, not file name, as binaries are renamed when
    copied into the experiment.
    """
    fingerprint = {}
    for model in models:
        for category, path in config.get(model, {}).get("bin_sources", {}).items():
            stats = [os.stat(file) for file in glob.glob(str(path))]
            if stats:
                fingerprint[f"{model}/{category}"] = sorted(
                    [stat.st_size, int(stat.st_mtime)] for stat in stats
                )
    return fingerprint


def _read_last_vcs_info(path):
    """The binaries and VCS info recorded by the previous run, or ``{}``."""
    if not os.path.isfile(path):
        return {}
    with open(path) as f:
        return yaml.safe_load(f) or {}


def check_vcs_info_against_last_run(config):
    """
    Ensures that the version control info of the current run matches the
    info recorded when the experiment's source snapshot was first created.

    Previously, this compared the current run's VCS info against the
    *previous* run's recorded VCS info, both re-derived from
    ``config[model]["model_dir"]``. Since that directory used to be the
    shared, mutable central model checkout, any unrelated activity on it
    between segments (another user's commit, a rebuild, ...) produced a
    false-positive difference and killed an otherwise-correct run.

    Now that the VCS info is read from a per-experiment snapshot
    (``config[model]["model_dir_snapshot"]``) that is created once and reused
    for every segment (see
    ``esm_runscripts.prepcompute.snapshot_model_sources``), the VCS info
    should be identical across all segments of the same experiment. So
    instead we compare against the experiment's own first-run ("initial")
    snapshot info: if that ever differs, something has gone genuinely wrong
    (e.g. someone manually modified the snapshot), which is worth failing
    loudly on.

    This is checked by ensuring that the dictionary representation of the
    VCS files is identical. Differences will result in a ``user_error``,
    thus terminating the run. The check can be circumvented by setting::

        general:
            allow_vcs_differences: True

    Parameters
    ----------
    config : dict
        The experiment configuration

    Returns
    -------
    config : dict
        The experiment configuration
    """
    # FIXME(PG): Sometimes general.run_number is None (shows up as null in the
    # config), so this check is absolutely the worst way of doing it, but
    # whatever...
    if config["general"]["run_number"] == 1 or config["general"]["run_number"] is None:
        return config  # No check needed on the very first run
    exp_vcs_info_file = f"{config['general']['thisrun_log_dir']}/{config['general']['expid']}_vcs_info.yaml"
    initial_vcs_info_file = f"{config['general']['experiment_log_dir']}/{config['general']['expid']}_vcs_info_initial.yaml"

    try:
        with open(exp_vcs_info_file, "r") as f:
            current_vcs_info = yaml.safe_load(f)
    except IOError:
        logger.warning(f"Unable to open {exp_vcs_info_file}, skipping check...")
        return config
    try:
        with open(initial_vcs_info_file, "r") as f:
            initial_vcs_info = yaml.safe_load(f)
    except IOError:
        logger.warning(f"Unable to open {initial_vcs_info_file}, skipping check...")
        return config
    if (
        not config["general"].get("allow_vcs_differences", False)
        and current_vcs_info != initial_vcs_info
    ):
        user_error(
            "VCS Differences",
            """
            You have differences in either the model code or in the esm-tools between two runs!

            If you are **sure** that this is OK, you can set 'general.allow_vcs_differences' to True to avoid this check.
            """,
        )

    return config


def finalize_config(config):
    config.finalize()
    return config


def add_submission_info(config):

    bs = batch_system.batch_system(config, config["computer"]["batch_system"])

    submitted = bs.check_if_submitted()
    if submitted:
        jobid = bs.get_jobid()
    else:
        jobid = os.getpid()

    config["general"]["submitted"] = submitted
    config["general"]["jobid"] = jobid
    return config


def initialize_batch_system(config):

    config["general"]["batch"] = batch_system.batch_system(
        config, config["computer"]["batch_system"]
    )

    return config


def initialize_coupler(config):
    if config["general"]["standalone"] == False:
        from . import coupler

        base_dir = config["general"]["base_dir"]
        expid = config["general"]["expid"]
        it_coupled_model_name = config["general"]["iterative_coupled_model"]
        datestamp = config["general"]["run_datestamp"]
        for model in list(config):
            if model in coupler.known_couplers:
                config["general"]["coupler_config_dir"] = (
                    f"{base_dir}/{expid}/"
                    f"run_{it_coupled_model_name}{datestamp}/config/{model}/"
                )
                config["general"]["coupler"] = coupler.coupler_class(config, model)
                break
        # A coupled_setup does not have to have a coupler: two executables
        # sharing MPI_COMM_WORLD and nothing else (standalone FESOM with
        # detached XIOS servers, for one) go through here with none of the
        # known couplers among the models.
        this_coupler = config["general"].get("coupler", None)
        if this_coupler is not None and this_coupler.name == 'oasis3mct':
            this_coupler.add_files(config)
    return config


def set_logfile(config):
    log_file_path = (
        f"{config['general']['experiment_log_dir']}"
        f"/{config['general']['expid']}"
        f"_{config['general']['setup_name']}.log"
    )
    config["general"]["experiment_log_file"] = config["general"].get(
        "experiment_log_file", log_file_path
    )
    return config


def check_config_for_warnings_errors(config):
    """
    Wrapper method to call ``warn_error`` from the `ESM-Tools` recipes. Loops through
    the trigger variables to call ``warn_error``, only including ``warning`` in the
    ``triggers`` if it is an interactive session (i.e. user just submitted a job), or
    if it's not a resubmission (to avoid displaying the warning twice).

    .. note:: use this in the recipe after the ``choose_`` blocks are resolved,
       otherwise, warnings and errors nested in the ``choose_`` blocks won't be
       reached.

    Parameters
    ----------
    config : dict, esm_parser.ConfigSetup
            ConfigSetup object containing the information of the current simulation

    Returns
    -------
    config : dict, esm_parser.ConfigSetup
            ConfigSetup object containing the information of the current simulation
    """

    # Initialize the trigger variables (i.e. ``error`` and ``warning``))
    triggers = {"error": {"note_function": user_error}}

    # Find conditions to warn (avoid warning more than once)
    last_jobtype = config["general"].get("last_jobtype", "")
    isresubmitted = config["general"].get("isresubmitted", "")
    isinteractive = config["general"].get("isinteractive", "")

    # Only warn if it is an interactive session or while submitted
    if not isresubmitted or isinteractive:
        triggers["warning"] = {"note_function": user_note}

    # Loop through the triggers
    for trigger, trigger_info in triggers.items():
        warn_error(config, trigger, trigger_info["note_function"])

    return config


def warn_error(config, trigger, note_function):
    """
    Checks the ``sections`` of the ``config`` for a given ``trigger`` (``"error"`` or
    ``"warning"``), and if found, returns the ``error`` or ``warning`` using
    ``note_functon`` (``user_error`` or ``user_note`` respectively). Errors always halt
    the core with ``sys.exit(1)``. Warnings only halt the code to ask the user for
    continuation if the job is interactive, it is specified inside the warning as
    ``ask_user_to_continue: True`` and the user has not called ``esm_runscripts`` with
    the ``--ignore-config-warnings`` or defined ``general.ignore_config_warnings: True``
    in their runscript.

    The syntax in the yaml files for triggering warnings or errors is as follows:
    .. code-block:: yaml

       warning/error:
           <name>: # Name for the specific warning or error
               message: "the message of the warning/error"
               esm_tools_version: ">/</=/!=/version_number" # trigger it under certain ESM-Tools version conditions
               ask_user_to_continue: True/False # Ask user about continuing or stopping the process, only for warnings, errors always kill the process

    Example
    -------
    .. code-block:: yaml

       recom:
           choose_scenario:
               HIST:
                   [ ... ]
               PI-CTRL:
                   [ ... ]
               "*":
                   add_warning:
                       "wrong scenario type":
                           message: "The scenario you specified (``${recom.scenario}``) is not supported!"
                           ask_user_to_continue: True

    If you then define ``recom.scenario: hist`` instead of ``HIST`` then you'll get the
    following:
    .. code-block::

       wrong scenario type WARNING
       ---------------------------
       Section: recom

       Wrong scenario, scenario hist does not exist

       ? Do you want to continue (set general.ignore_config_warnings: False to avoid quesitoning)?

    Parameters
    ----------
    config : dict, esm_parser.ConfigSetup
        ConfigSetup object containing the information of the current simulation
    trigger : string
        ``error`` or ``warning``
    note_function : esm_parser.user_error, esm_parser.user_note
        Method to report the note
    """
    # Sufixes for the warning special case
    if trigger == "warning":
        sufix_name = f" WARNING"
    else:
        sufix_name = f""

    # Loop through the sections (e.g. ``general``, ``<model>``, ``computer``, ...)
    for section, value in config.items():
        # If the trigger is found output the warnings or errors
        if trigger in value:
            actions = value[trigger]
            # Loop through the warnings or errors
            for action_name, action_info in actions.items():
                # Check if the version condition for the error/warning is met
                version_condition = action_info.get("esm_tools_version", ">0.0.0")
                if esm_utilities.check_valid_version(version_condition):
                    # Call the ``note_function`` (``user_error`` for errors,
                    # ``user_note`` for warnings))
                    note_function(
                        f"{action_name}{sufix_name}",
                        f'Section: ``{section}``\n\n{action_info.get("message", "")}',
                    )

                    # Check if the warning should halt execution and ask the user if
                    # if is an interactive session, the warning info specifies that i
                    # needs to halt, and the user has not defined the
                    # ``--ignore-config-warnings`` flag in the ``esm_runscripts`` call
                    if (
                        trigger == "warning"
                        and config["general"].get("isinteractive")
                        and action_info.get("ask_user_to_continue", False)
                        and not config["general"].get("ignore_config_warnings", False)
                    ):
                        proceed = questionary.confirm(
                            "Do you want to continue (set "
                            "general.ignore_config_warnings: False to avoid "
                            "quesitoning)?"
                        ).ask()
                        if not proceed:
                            sys.exit(1)
