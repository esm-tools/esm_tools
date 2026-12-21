import math
import os
import shutil
import stat
import subprocess
import tempfile
import time

from loguru import logger

from esm_tools import user_error

from .batch_system import batch_system
from .filelists import copy_files, log_used_files
from .helpers import evaluate
from .namelists import Namelist

#####################################################################
#                                   compute jobs                    #
#####################################################################


def run_job(config):
    config["general"]["relevant_filetypes"] = [
        "bin",
        "config",
        "forcing",
        "input",
        "restart_in",
    ]
    config = evaluate(config, "prepcompute", "prepcompute_recipe")
    return config


def snapshot_model_source(config, model, version):
    """
    Ensures that a per-experiment, immutable copy of the source tree used to
    build ``model`` exists under ``config["general"]["experiment_src_dir"]``.

    This directory is normally shared between many experiments and users (it
    is the central, mutable model checkout/build used by ``esm_master``), so
    anything that reads from it directly (e.g. for VCS provenance) is at the
    mercy of unrelated activity on that shared directory between segments of
    the same experiment. By snapshotting it once per experiment and then
    reusing that snapshot for every subsequent segment, later code (notably
    ``add_vcs_info``/``check_vcs_info_against_last_run``) can rely on the
    source tree being frozen for the lifetime of the experiment.

    If the snapshot already exists on disk, it is reused unchanged -- no
    re-copy happens, even if the shared source directory has since moved on.

    Parameters
    ----------
    config : dict
        The experiment configuration
    model : str
        Name of the model/component to snapshot
    version : str
        Version string of the model/component, used to build the snapshot
        directory name

    Returns
    -------
    str or None
        The path to the (now guaranteed to exist) snapshot directory, or
        ``None`` if no shared source directory could be found for ``model``.
    """
    experiment_src_dir = config["general"]["experiment_src_dir"]
    snapshot_dir = os.path.join(experiment_src_dir, f"{model}-{version}")

    if os.path.isdir(snapshot_dir):
        # Already snapshotted for this experiment -- freeze in place.
        return snapshot_dir

    try:
        shared_dir = config[model]["model_dir"]
    except KeyError:
        logger.debug(f"No model_dir known for {model}, cannot snapshot its source.")
        return None

    if not shared_dir or not os.path.isdir(shared_dir):
        logger.warning(
            f"Cannot snapshot source for {model}: {shared_dir} does not exist."
        )
        return None

    os.makedirs(experiment_src_dir, exist_ok=True)

    # Copy into a uniquely-named temp directory first, then atomically
    # rename it into place. This means that a crash mid-copy never leaves a
    # half-populated snapshot_dir behind, and if another process/segment
    # wins the race to create snapshot_dir first, we simply discard our copy
    # and use theirs -- no separate lockfile needed.
    tmp_parent = tempfile.mkdtemp(
        prefix=f".{model}-{version}.snapshot-", dir=experiment_src_dir
    )
    tmp_snapshot = os.path.join(tmp_parent, f"{model}-{version}")
    try:
        logger.info(f"Snapshotting source of {model} ({shared_dir} -> {snapshot_dir})")
        shutil.copytree(shared_dir, tmp_snapshot, symlinks=True)
        _refresh_git_index(tmp_snapshot)
        try:
            os.rename(tmp_snapshot, snapshot_dir)
        except OSError:
            # Someone else finished first; that's fine, use theirs.
            if not os.path.isdir(snapshot_dir):
                raise
    finally:
        shutil.rmtree(tmp_parent, ignore_errors=True)

    return snapshot_dir


def _refresh_git_index(path):
    """Update the git index of a copied checkout at *path*, if it is one.

    Copying changes every file's inode and ctime, so the index no longer
    matches and each later ``git diff`` (``add_vcs_info``, every segment)
    re-reads all tracked files. Refreshing once makes those diffs cheap.
    """
    if not os.path.isdir(os.path.join(path, ".git")):
        return
    # Exit code 1 only means some files differ from HEAD, which is fine here.
    subprocess.run(
        ["git", "update-index", "-q", "--refresh"],
        cwd=path,
        stdout=subprocess.DEVNULL,
        stderr=subprocess.DEVNULL,
    )


def snapshot_model_sources(config):
    """
    Snapshots the source tree of every model/component in
    ``config["general"]["models"]`` (see :func:`snapshot_model_source`) and
    stores the path of the snapshot in ``config[model]["model_dir_snapshot"]``,
    which ``add_vcs_info`` reads. ``model_dir`` itself is left untouched, as it
    is still where the binaries and other files are taken from.

    Components sharing a ``model_dir`` (e.g. jsbach and echam) share one
    snapshot instead of copying the same tree twice.

    This runs on every segment, not just the first: the snapshot is only
    populated once (on whichever segment first finds it missing), but every
    segment needs ``model_dir_snapshot``, since ``config`` is rebuilt from
    scratch each run.
    """
    snapshot_of_model_dir = {}
    for model in config.get("general", {}).get("models", []):
        version = config.get(model, {}).get("version")
        if not version:
            continue
        model_dir = config[model].get("model_dir")
        shared_key = os.path.realpath(model_dir) if model_dir else None
        if shared_key in snapshot_of_model_dir:
            snapshot_dir = snapshot_of_model_dir[shared_key]
        else:
            snapshot_dir = snapshot_model_source(config, model, version)
            if shared_key:
                snapshot_of_model_dir[shared_key] = snapshot_dir
        if snapshot_dir:
            config[model]["model_dir_snapshot"] = snapshot_dir
    return config


def compile_model(config):
    """Compiles the desired model before the run starts"""
    model = config["general"]["setup_name"]
    version = config["general"].get("version") or config[model].get("version")
    if not version:
        return config
    if config.get("general", {}).get("run_number") == 1:
        logger.info("First year, checking if we need to compile...")
        if not config.get("general", {}).get("use_compiled_model", True):
            logger.info(f"Huhu --> compiling {model}-{version}")
            subprocess.run(
                f"esm_master install-{model}-{version}",
                shell=True,
                cwd=config["general"]["experiment_src_dir"],
            )
            config["general"]["model_dir"] = (
                config["general"]["experiment_src_dir"] + f"/{model}-{version}"
            )
    return config


def snapshot_model_dir(config):
    """Snapshot each model's source if ``general.snapshot_model_src_dirs`` is set."""
    if not config["general"].get("snapshot_model_src_dirs", False):
        return config
    return snapshot_model_sources(config)


def all_files_to_copy_append(
    config, model, filetype, categ, file_source, file_interm, file_target
):
    if file_source:
        if not filetype + "_sources" in config[model]:
            config[model][filetype + "_sources"] = {}
        config[model][filetype + "_sources"][categ] = file_source
    if file_interm:
        if not filetype + "_intermediate" in config[model]:
            config[model][filetype + "_intermediate"] = {}
        config[model][filetype + "_intermediate"][categ] = file_interm
    if file_target:
        if (
            filetype in config["general"]["in_filetypes"]
            and filetype + "_in_work" in config[model]
        ):
            config[model][filetype + "_in_work"][categ] = file_target
        else:
            if not filetype + "_targets" in config[model]:
                config[model][filetype + "_targets"] = {}
            config[model][filetype + "_targets"][categ] = file_target

    if filetype + "_files" in config[model]:
        config[model][filetype + "_files"][categ] = categ

    return config


def prepare_coupler_files(config):
    if config["general"]["standalone"] is False:
        coupler_filename = config["general"]["coupler"].prepare(
            config, config["general"]["coupler_config_dir"]
        )
        coupler_name = config["general"]["coupler"].name

        if coupler_name == "oasis3mct" and coupler_filename:
            couplingfile = "namcouple"

            all_files_to_copy_append(
                config,
                coupler_name,
                "config",
                couplingfile,
                config["general"]["coupler_config_dir"] + "/" + coupler_filename,
                None,
                None,
            )
    return config


def create_empty_folders(config):
    for model in list(config):
        if "create_folders" in config[model]:
            folders = config[model]["create_folders"]
            if not isinstance(folders, list):
                folders = [folders]
            for folder in folders:
                if not os.path.isdir(folder):
                    os.mkdir(folder)
    return config


def create_new_files(config):
    for model in list(config):
        for filetype in config["general"]["all_filetypes"]:
            if "create_" + filetype in config[model]:
                filenames = config[model]["create_" + filetype].keys()

                for filename in filenames:
                    full_filename = (
                        config[model]["thisrun_" + filetype + "_dir"] + "/" + filename
                    )
                    if not os.path.isdir(os.path.dirname(full_filename)):
                        os.mkdir(os.path.dirname(full_filename))
                    with open(
                        full_filename,
                        "w",
                    ) as createfile:
                        actionlist = config[model]["create_" + filetype][filename]
                        for action in actionlist:
                            if "<--append--" in action:
                                appendtext = action.replace("<--append--", "")
                                createfile.write(appendtext.strip() + "\n")
                    # make executable, just in case
                    filestats = os.stat(full_filename)
                    os.chmod(full_filename, filestats.st_mode | stat.S_IEXEC)

                    all_files_to_copy_append(
                        config,
                        model,
                        filetype,
                        filename,
                        config[model]["thisrun_" + filetype + "_dir"] + "/" + filename,
                        filename,
                        filename,
                    )
    return config


def modify_files(config):
    # for model in config:
    #     for filetype in config["general"]["all_model_filetypes"]:
    #         if filetype == "restart":
    #             nothing = "nothing"
    return config


def modify_namelists(config):
    # Load and modify namelists:

    logger.debug("\n" "- Setting up namelists for this run...")
    for index, model in enumerate(config["general"]["valid_model_names"]):
        logger.debug(f'{index+1}) {config[model]["model"]}')

    for model in config["general"]["valid_model_names"]:
        config[model] = Namelist.nmls_load(config[model])
        config[model] = Namelist.nmls_remove(config[model])
        if model == "echam":
            config = Namelist.apply_echam_disturbance(config)
            config = Namelist.echam_transient_forcing(config)
        config[model] = Namelist.nmls_modify(config[model])
        config[model] = Namelist.nmls_finalize(
            config[model], config["general"]["verbose"]
        )

    logger.debug("::: end of namelist section\n")
    return config


def wait_for_iterative_coupling(config):
    """
    Waits until the coupling of another model has produced the files this run
    needs (``general.files_to_wait_for``, relative to the experiment's couple
    directory) before any file is copied into the run.

    The couple-in of an iterative coupling runs next to ``prepcompute`` and
    edits restarts in place; it removes its products first and writes them
    again when its edits are done, so their presence is the signal that the
    restarts are ready. A file that is still missing after
    ``general.files_to_wait_for_timeout`` seconds (default 900, counted per
    file) stops the run instead of letting it copy half-edited restarts.
    """
    poll_seconds = 10
    if (
        config["general"].get("iterative_coupling", False)
        and config["general"]["chunk_number"] > 1
    ):
        logger.debug("Waiting for iterative coupling...")
        files = config["general"].get("files_to_wait_for") or []
        if isinstance(files, str):
            # a single file name, not a list: not one file per letter
            files = [files]
        raw_timeout = config["general"].get("files_to_wait_for_timeout", 900)
        try:
            timeout = float(raw_timeout)
        except (TypeError, ValueError):
            timeout = -1.0
        if isinstance(raw_timeout, bool) or not math.isfinite(timeout) or timeout <= 0:
            user_error(
                "files_to_wait_for_timeout",
                "``general.files_to_wait_for_timeout`` must be a positive, finite "
                f"number of seconds, not ``{raw_timeout}``.",
            )
        for file_base in files:
            file = os.path.join(config["general"]["experiment_couple_dir"], file_base)
            start = time.monotonic()
            while not os.path.isfile(file):
                if time.monotonic() - start >= timeout:
                    user_error(
                        "files_to_wait_for",
                        f"``{file}`` did not appear within {timeout:g} s, so nothing was "
                        "copied into the run. Either the coupling that writes it is still "
                        "running or has failed (check the couple_in log; wait until the "
                        "couple_in has finished before you resubmit, so that two do not "
                        "edit the same restarts; on a slow file system raise "
                        "``general.files_to_wait_for_timeout``), or the file is listed in "
                        "``general.files_to_wait_for`` but the coupling does not write it "
                        "with your settings (e.g. ``latest_target_orography.nc`` without "
                        "the orography update); then remove it from the list.",
                    )
                logger.info(f"Waiting for file: {file}")
                logger.info(f"Sleep for {poll_seconds} seconds...")
                time.sleep(poll_seconds)
            logger.info(f"File found: {file}")

    return config


def copy_files_to_thisrun(config):
    """
    This function was used to copy to intermediate folders in the past. Now the
    ``copy_files`` function used within, in all file movements, might escape moving
    files to the intermediate folders, and move them directly to ``work`` if the file
    type of the file is not included in the variable ``general.intermediate_movements``.

    This is a fast fix, pretty ugly, but works. The reason for not making it better is
    that we are reworking the whole file movement logic, so it is not worth the time to
    do a partial rework here.
    """

    logger.debug("PREPARING EXPERIMENT")
    # Copy files:
    logger.debug("\n" "- File lists populated, proceeding with copy...")
    logger.debug("- Note that you can see your file lists in the config folder")
    logger.debug("- You will be informed about missing files")

    log_used_files(config)

    config = copy_files(
        config, config["general"]["in_filetypes"], source="init", target="thisrun"
    )
    return config


def copy_files_to_work(config):
    logger.debug("PREPARING WORK FOLDER")
    config = copy_files(
        config, config["general"]["in_filetypes"], source="thisrun", target="work"
    )
    return config


def _write_finalized_config(config, config_file_path=None):
    """
    Writes <expid>_finished_config.yaml file.

    This function also adds provenance information to the config values and writes
    them to the file as comments.

    Input
    -----
    config : dict
        esm-tools config object
    config_file_path : string
        Optional file path and name where the content of config is to be stored.
        Default is None. If not given (default) the path will be set depending on
        settings in config and the file name is <expid>_finished_config.yaml.

    Returns
    -------
    config : dict
    """
    thisrun_config_dir = config["general"]["thisrun_config_dir"]
    expid = config["general"]["expid"]
    it_coupled_model_name = config["general"]["iterative_coupled_model"]

    if not config_file_path:
        config_file_path = (
            f"{thisrun_config_dir}/"
            f"{expid}_{it_coupled_model_name}finished_config.yaml"
        )

    config.yaml_dump(config_file_path)

    return config


def _show_simulation_info(config):
    logger.info("")
    logger.info(80 * "=")
    logger.info("STARTING SIMULATION JOB!")
    logger.info(f"Experiment ID = {config['general']['expid']}")
    logger.info(f"Setup = {config['general']['setup_name']}")
    if "coupled_setup" in config["general"]:
        logger.info("This setup consists of:")
        for model in config["general"]["valid_model_names"]:
            logger.info(f"- {model}")
    logger.info("Experiment is installed in:")
    logger.info(f"       {config['general']['base_dir']}/{config['general']['expid']}")
    logger.info(80 * "=")
    return config
