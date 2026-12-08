import os

from loguru import logger

from . import chunky_parts, helpers, hold_allocation, logfiles, workflow


def submit(config):
    logger.debug("\n", 40 * "+ ")
    logger.info("Submitting jobscript to batch system...")
    logger.info(f"Output written by {config['computer']['batch_system']}:")
    logger.debug("\n", 40 * "+ ")
    for command in config["general"]["submit_command"]:
        logger.debug(command)
    for command in config["general"]["submit_command"]:
        os.system(command)
    return config


def resubmit_batch_or_shell(config, batch_or_shell, cluster=None):
    config = config["general"]["batch"].write_simple_runscript(
        config, cluster, batch_or_shell
    )
    if not check_if_check(config):
        # hold_allocation: the next compute leg may run in the allocation this tail
        # is already in, instead of queueing as a new job (see hold_allocation.py)
        if (
            batch_or_shell == "batch"
            and cluster == "compute"
            and hold_allocation.try_hold_compute(
                config, config["general"]["batch"].get_run_filename(config, cluster)
            )
        ):
            return config
        config = submit(config)
    return config


def resubmit_SimulationSetup(config, cluster=None):
    # Jobs that should be started directly from the compute job:

    jobtype = config["general"]["jobtype"]

    command_line_config = config["general"]["command_line_config"]
    command_line_config["jobtype"] = cluster

    logfiles.initialize_logging(command_line_config)

    logger.debug(f"{cluster} for this run:")
    logger.debug(f"Initializing {cluster} object with:")
    logger.debug(str(command_line_config))
    # NOTE(PG) Non top level import to avoid circular dependency:

    os.chdir(config["general"]["started_from"])
    from .sim_objects import SimulationSetup

    cluster_obj = SimulationSetup(command_line_config)

    logger.debug(f"{cluster} object built....")

    if f"{cluster}_update_{jobtype}_config_before_resubmit" in cluster_obj.config:
        logger.debug(f"{cluster} object needs to update the calling job config:")
        # FIXME(PG): This might need to be a deep update...?
        config.update(
            cluster_obj.config[f"{cluster}_update_{jobtype}_config_before_resubmit"]
        )

    if not check_if_check(config):
        logger.debug(f"Calling {cluster} job:")
        config["general"]["experiment_over"] = cluster_obj(kill_after_submit=False)

    return config


def get_submission_type(cluster, config):
    # Figure out if next job is resubmitted to batch system,
    # just executed in shell or invoked as new SimulationSetup
    # object

    clusterconf = config["general"]["workflow"]["subjob_clusters"][cluster]

    if clusterconf.get("submit_to_batch_system", False):
        submission_type = "batch"
    elif cluster in ["newrun", "prepcompute", "tidy", "inspect", "viz"]:
        submission_type = "SimulationSetup"
    else:
        submission_type = "shell"

    return submission_type


def end_of_experiment(config):
    if config["general"]["next_date"] >= config["general"]["final_date"]:
        logger.info("Reached the end of the simulation, quitting...")
        config["general"]["experiment_over"] = True
        logger.progress("Experiment over")
        return True
    return False


def _experiment_over_marker(config):
    """Marker that end_of_experiment_all_models() looks for in a sibling model's log.

    Both writers of the marker (sim_objects.py and end_of_experiment() below) emit
    it through logger.progress as a bare "Experiment over", but this check was
    written against a "# Experiment over" form that nothing produces. The match
    therefore never succeeds, end_of_experiment_all_models() always returns False,
    and an iteratively-coupled chain resubmits past its final_date indefinitely.

    Fixing that unconditionally would change the behaviour of the existing
    awiesm2 / awicm-pism ice-sheet setups, which have always run this way and are
    stopped by hand. So the working match is opt-in: set

        general:
            honor_final_date: True

    in the coupling runscript to have the chain actually stop at final_date.
    """
    if config["general"].get("honor_final_date", False):
        return "Experiment over"
    return "# Experiment over"


def end_of_experiment_all_models(config):
    index = 1
    expid = config["general"]["expid"]
    while "model" + str(index) in config["general"]["original_config"]:
        if (
            not config["model" + str(index)]["setup_name"]
            == config["general"]["setup_name"]
        ):
            experiment_done = False
            setup_name = config["model" + str(index)]["setup_name"]
            logger.info(f"Testing if {setup_name} is already done...")
            logfile = (
                config["general"]["experiment_log_dir"]
                + "/"
                + expid
                + "_"
                + setup_name
                + ".log"
            )
            marker = _experiment_over_marker(config)
            if os.path.isfile(logfile):
                with open(logfile, "r") as open_logfile:
                    logfile_array = open_logfile.readlines()
                    for line in logfile_array:
                        if marker in line:
                            logger.info(f"    ...{setup_name} is done.")
                            experiment_done = True
                            break
            if not experiment_done:
                logger.info("Still something left to do...")
                return False
        index += 1
    logger.info("Nothing left to do...")
    return True


def check_if_check(config):
    if config["general"]["check"]:
        logger.info(
            "Actually not submitting anything, this job preparation was launched in 'check' mode (-c)."
        )
        return True
    else:
        return False


def maybe_resubmit(config):
    jobtype = config["general"]["jobtype"]

    nextrun = resubmit_recursively(config, jobtype=jobtype)

    if nextrun:  # submit list contains stuff from next run
        config = _increment_date_and_run_number(config)
        config = _write_date_file(config)

        concurrent = (
            config["general"].get("coupling_mode", "serial") == "concurrent"
        )
        if concurrent:
            # NOTE(PG-style non-top-level import: avoid circular dependency)
            from . import concurrent_coupling

            # our couple_out just wrote this leg's marker: revive a parked
            # sibling before anything else (even if we are done ourselves)
            concurrent_coupling.revive_parked_sibling(config)

        if end_of_experiment(config):
            if concurrent:
                # each chain ends independently; falling through would restart
                # this chain past its final_date
                logger.info(
                    "Concurrent coupling: this chain reached final_date; the "
                    "sibling chain finishes independently."
                )
                return config
            if config["general"].get("iterative_coupling", False):
                if end_of_experiment_all_models(config):
                    return config
            else:
                # config = chunky_parts._update_chunk_date_file(config)
                return config

        if concurrent and hold_allocation.active(config):
            # keep the nodes and wait here for the markers the next leg needs; if they do not
            # come in time, park_if_needed below parks as without hold_allocation
            hold_allocation.wait_for_marker(
                config,
                concurrent_coupling.required_markers(
                    config, config["general"]["next_chunk_number"]
                ),
            )

        if concurrent and concurrent_coupling.park_if_needed(
            config, config["general"]["next_chunk_number"]
        ):
            # sibling marker for our next chunk is missing: chain parked (pure
            # disk state); the sibling's leg end revives us
            return config

        cluster = config["general"]["workflow"]["first_task_in_queue"]
        nextrun = resubmit_recursively(
            config, list_of_clusters=[cluster], nextrun_in=True
        )

    return config


def resubmit_recursively(config, jobtype=None, list_of_clusters=None, nextrun_in=False):
    nextrun = False

    if not list_of_clusters:
        list_of_clusters = config["general"]["workflow"]["subjob_clusters"][
            jobtype
        ].get("next_submit", [])

    for cluster in list_of_clusters:
        if (
            cluster == config["general"]["workflow"]["first_task_in_queue"]
            and not nextrun_in
        ):
            nextrun = True
        else:
            if not workflow.skip_cluster(cluster, config):
                submission_type = get_submission_type(cluster, config)
                if submission_type == "SimulationSetup":
                    resubmit_SimulationSetup(config, cluster)
                elif submission_type in ["batch", "shell"]:
                    resubmit_batch_or_shell(config, submission_type, cluster)
            else:
                logger.info(f"Skipping {cluster}")
                nextrun = (
                    resubmit_recursively(config, jobtype=cluster, nextrun_in=nextrun_in)
                    or nextrun
                )
    return nextrun


def _increment_date_and_run_number(config):
    config["general"]["run_number"] += 1
    config["general"]["current_date"] += config["general"]["delta_date"]

    config["general"]["command_line_config"]["current_date"] = config["general"][
        "current_date"
    ].format(form=9, givenph=False, givenpm=False, givenps=False)

    config["general"]["command_line_config"]["run_number"] = config["general"][
        "run_number"
    ]

    config = chunky_parts.update_command_line_config(config)

    return config


def _write_date_file(config):  # self, date_file=None):

    # if not date_file:
    date_file = (
        f"{config['general']['experiment_scripts_dir']}"
        f"/{config['general']['expid']}_{config['general']['setup_name']}.date"
    )

    # write-then-rename: in concurrent coupling the sibling chain reads this file
    # (chunky_parts.prev_chunk_info) and must never see it half-written
    tmp = f"{date_file}.tmp.{os.getpid()}"
    with open(tmp, "w") as fid:
        fid.write(
            config["general"]["current_date"].output()
            + " "
            + str(config["general"]["run_number"])
        )
    os.replace(tmp, date_file)
    logger.debug("writing date file")
    return config
