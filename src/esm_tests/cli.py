#!/usr/bin/env python
"""
A small wrapper that combines the shell interface and the Python interface
"""

import contextlib
import json
import os
import sys

# Import from Python Standard Library
from loguru import logger

import esm_tools

from .info import *
from .initialization import *
from .output import *
from .read_shipped_data import *
from .repos import *
from .test_utilities import *
from .tests import *


def main():
    # Logger
    logger.remove()
    logger.add(
        sys.stderr,
        filter={"": "WARNING", "esm_tests": "DEBUG"},
        format="<level>{message}</level>",
    )

    logger.info("")
    logger.info("Welcome to ESM-Tests!")
    logger.info("=====================")
    logger.info("")

    if os.environ.get("CI", False):
        logger.add(
            "out.log",
            filter={"": "WARNING", "esm_tests": "DEBUG"},
            backtrace=True,
            diagnose=True,
        )

    # Info instancing
    info = Info()

    # Parsing
    save_flag, print_state, delete_tests = info.argparse()
    logger.debug(f"esm_tests_info branch: {info['resources_branch']}")

    # List the tests and exit. With ``--json`` only the JSON goes to stdout, everything
    # else to stderr
    if info["list"]:
        with contextlib.redirect_stdout(sys.stderr):
            update_resources_submodule(info)
            tests = list_tests(info)
        if info["json"]:
            print(
                json.dumps(
                    [
                        {k: t[k] for k in ("computer", "model", "runscript")}
                        for t in tests
                    ]
                )
            )
        else:
            print_list(tests, info)
        sys.exit(0)

    # Update ``resources``
    update_resources_submodule(info)

    info["this_computer"] = get_computer_name(
        info["computers"][0] if info["computer_explicit"] else None
    )
    info["last_tested_dir"] = get_last_tested_dir()

    # Predefined for later
    user_scripts = dict(comp={}, run={})

    # Print state if necessary
    if print_state:
        current_state = get_state_yaml()
        print_results(current_state, info)
        sys.exit(1)

    # Get user info for testing
    user_config(info)

    # User-specific info to remove from the files ``last_tested`` files.
    # IMPORTANT: more specific (longer) paths must come before HOME_DIR so they
    # are substituted first and HOME_DIR does not consume their prefix.
    info["rm_user_info"] = {
        "TEST_DIR": info["user"]["test_dir"],
        "NAMELIST_PATH": str(esm_tools.get_namelist_filepath()).rstrip("/"),
        "RUNSCRIPT_PATH": str(esm_tools.get_runscript_filepath()).rstrip("/"),
        "COUPLINGS_PATH": str(esm_tools.get_coupling_filepath()).rstrip("/"),
        "CONFIGS_PATH": str(esm_tools.get_config_filepath()).rstrip("/"),
        "HOME_DIR": [f"{os.path.expanduser('~')}", os.environ.get("HOME")],
        "USER_ACCOUNT": os.environ.get("USER", "github_runner"),
    }

    # Define lines to be ignored during comparison
    try:
        info["ignore"] = get_ignore_compare_yaml()
    except FileNotFoundError as e:
        print("Whoops, that did not work... I was looking here:")
        print(f"{info['script_dir']}/ignore_compare.yaml")
        for f in os.listdir(info["script_dir"]):
            print(f)
        print(e)
        raise

    # Special actions for running from GitHub servers
    if info["in_github"]:
        info["rm_user_info"]["HOME_DIR"] = "/__w/esm_tools"
        # GitHub-only ignores (``github`` section of ``ignore_compare.yaml``)
        for key, values in info["ignore"].get("github", {}).items():
            info["ignore"].setdefault(key, []).extend(values)

    # Ignore the globbing expansions (``<descr>_glob_<i>``): they depend on the files
    # present on each machine (none on GitHub)
    info["ignore"]["finished_config"].append("_glob_[0-9]+: ")

    # Ignore conda configs
    info["ignore"]["finished_config"].append("launched_with_conda:")
    # Ignore conda activation lines in .run files (only written when launched from
    # an active conda environment, see ``batch_system.get_conda_activate_commands``)
    info["ignore"].setdefault(".run", []).extend(
        [
            r"^\s*# Activate conda environment",
            r"^\s*source .*/bin/activate\s*$",
            r"^\s*conda activate ",
        ]
    )

    logger.debug(f"User info: {info.get('user')}")
    logger.debug(f"Actually compile: {info.get('actually_compile')}")
    logger.debug(f"Actually run: {info.get('actually_run')}")

    # Gather scripts
    info = get_scripts(info)

    # Complete scripts_info
    info = read_info_from_rs(info)

    # Delete previous test
    if delete_tests:
        del_prev_tests(info)

    # If running on GitHub and USER env var is not defined, export it
    if info["in_github"] and os.environ.get("USER") is None:
        os.environ["USER"] = "github_runner"

    # Compile
    comp_test(info)

    # Run
    run_test(info)

    # Print results
    results = format_results(info)
    print_results(results, info)

    # Write the errors and differences (before ``check_perfect``, which can exit)
    if info["results_file"]:
        write_results_file(info)

    # Check if all tests passed
    if info["system_exit_on_errors"]:
        check_perfect(info, results)

    # Save files
    if save_flag == "Not defined":
        save_files(info, False)
    elif save_flag == "true" or save_flag == "True":
        save_files(info, True)

    # yprint(info["scripts"])
