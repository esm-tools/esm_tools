"""
=================================
ESM Tools (Package Documentation)
=================================

This package contains almost no code, but instead is where most of the YAML
configurations files are distributed. Default namelists are included as well as
example runscripts. This section **only** documents the code contained in the
module, please refer to the handbook for user documentation as well as API
documentation for the various sub-modules of the project.

Accessing Configuration
-----------------------

To access a particular configuration, you can use::

    >>> from esm_tools import read_config_file
    >>> ollie_config = read_config_file("machines/ollie")

Important note here is that the configuration file **has not yet been parsed**,
so it's just the dictionary representation of the YAML.
"""

__author__ = """Dirk Barbi, Paul Gierz"""
__email__ = "dirk.barbi@awi.de"
__version__ = "6.73.0"

import functools
import importlib.resources
import inspect
import operator
import os
import pathlib
import shutil
import site
import sys

import yaml
from loguru import logger

from .error_handling import *

# Event-driven architecture support
try:
    from .hooks import add_hook, trigger_hook
except ImportError:
    # Hooks module not available, define no-op functions
    def add_hook(*args, **kwargs):
        pass
    def trigger_hook(*args, **kwargs):
        pass

# Setup Loguru for the following cases:
# A) If user sets
if os.environ.get("DEBUG_ESM_TOOLS"):
    logger.add(sys.stderr, filter={"": "WARNING", "esm_tools": "DEBUG"})
elif os.environ.get("CI"):
    logger.remove()
    logger.add(sys.stderr, filter={"": "WARNING"})
    logger.add(
        "out.log",
        filter={"": "WARNING", "esm_tools": "DEBUG"},
        backtrace=True,
        diagnose=True,
    )
elif os.environ.get("CI_VERBOSE"):
    logger.remove()
    logger.add(sys.stderr, filter={"": "WARNING", "esm_tools": "DEBUG"})
    logger.add(
        "out.log",
        filter={"": "WARNING", "esm_tools": "DEBUG"},
        backtrace=True,
        diagnose=True,
    )
else:
    logger.remove()


def caller_wrapper(func):
    @functools.wraps(func)
    def wrapped_func(*args, **kwargs):
        logger.debug(f"{inspect.stack()[1].function} --> {func.__name__}")
        return func(*args, **kwargs)

    return wrapped_func


def _transform(nested_list):
    """Transform irregular 2D list into a regular one."""
    regular_list = []
    for ele in nested_list:
        if type(ele) is list:
            regular_list.append(ele)
        else:
            regular_list.append([ele])
    return regular_list


@caller_wrapper
def get_esm_tools_root_dir():
    """
    Get the root directory of esm_tools installation.

    This function finds the actual root directory of the esm_tools installation,
    which is useful for providing upgrade instructions or accessing the git repository.

    For editable installs (pip install -e), this returns the git repository directory.
    For normal installs, this returns the site-packages location.

    Returns
    -------
    pathlib.Path or None
        The root directory of esm_tools, or None if it cannot be determined.

    Notes
    -----
    This function is more reliable than _get_real_dir_from_pth_file("") because it:
    - Works regardless of virtual environment configuration
    - Doesn't depend on finding .egg-link files
    - Uses Python's standard __file__ attribute
    - Handles both editable and normal installations
    """
    import pathlib

    try:
        # Get the location of the esm_tools module
        # __file__ points to src/esm_tools/__init__.py
        esm_tools_module_path = pathlib.Path(__file__).parent
        logger.debug(f"esm_tools module path: {esm_tools_module_path}")

        # For editable install, the structure is typically:
        # /path/to/repo/src/esm_tools/__init__.py
        # So we need to go up two levels to get to the repo root
        potential_root = esm_tools_module_path.parent.parent
        logger.debug(f"Checking potential root: {potential_root}")

        # Check if this looks like a git repository (editable install)
        if (potential_root / '.git').exists():
            logger.debug(f"Found .git directory, returning: {potential_root}")
            return potential_root

        # For regular install, or if no .git found, return the parent of the module
        # This is the site-packages or dist-packages directory
        fallback = esm_tools_module_path.parent
        logger.debug(f"No .git found, returning fallback: {fallback}")
        return fallback

    except Exception as e:
        logger.error(f"Could not determine esm_tools root directory: {e}")
        return None


@caller_wrapper
def _get_real_dir_from_pth_file(subfolder):
    logger.debug(f"Trying to resolve: {subfolder}")
    if subfolder.startswith("/"):
        logger.warning("Subfolder is strange!")
        logger.warning(subfolder)
    site_packages_dirs = functools.reduce(
        operator.iconcat,
        _transform([site.getusersitepackages(), site.getsitepackages()]),
        [],
    )
    logger.debug(site_packages_dirs)

    # Check if the user is running with direnv and removes all other sites
    direnv = os.getenv("VIRTUAL_ENV")
    if direnv:
        logger.debug(f"User running with direnv, removing other sites")
        site_package_dirs_new = []
        for site_package_dir in site_packages_dirs:
            if direnv in site_package_dir:
                site_package_dirs_new.append(site_package_dir)
        site_packages_dirs = site_package_dirs_new
        logger.debug(site_packages_dirs)

    for site_package_dir in site_packages_dirs:
        logger.debug(f"Working on {site_package_dir}")
        # Read the pth file:
        if pathlib.Path(f"{site_package_dir}/esm-tools.egg-link").exists():
            with open(f"{site_package_dir}/esm-tools.egg-link", "r") as f:
                paths = [p.strip() for p in f.readlines()]
            # NOTE(PG): a pathlib.Path has a method resolve, which removes
            # things like "foo/baz/../bar" in the path to "foo/bar"
            logger.debug(f"paths={paths}")
            logger.debug(f"subfolder={subfolder}")
            actual_package_data_dir = pathlib.Path(
                f"{paths[0]}/{paths[1]}/{subfolder}/"
            )
            logger.debug("Before resolve:")
            logger.debug(actual_package_data_dir)
            logger.debug("After resolve:")
            actual_package_data_dir = actual_package_data_dir.resolve()
            logger.debug(actual_package_data_dir)
            try:
                assert actual_package_data_dir.exists()
            # NOTE(PG): there is probably a better way of doing that than with assert.
            except AssertionError as e:
                logger.debug(
                    f"Assumed path {actual_package_data_dir} did not exist! We tried:"
                )
                logger.debug(f"paths[0]={paths[0]}")
                logger.debug(f"paths[1]={paths[1]}")
                if paths[1].startswith("/"):
                    logger.debug(
                        f"{paths[1]} starts with a slash, assuming absolute path!"
                    )
                    actual_package_data_dir = pathlib.Path(
                        f"{paths[1]}/{subfolder}/"
                    ).resolve()
                    try:
                        assert actual_package_data_dir.exists()
                    except AssertionError as e:
                        logger.error("Could not determine path!")
                        break  # Break out of the for loop
            logger.debug(f"actual_package_data_dir={actual_package_data_dir}")
            return actual_package_data_dir
    raise FileNotFoundError(
        f"Could not determine where {subfolder}'s path is inside the esm-tools installation! These were searched for info: {site_packages_dirs}"
    )


def _get_namelist_filepath_standard_install(namelist):
    path = str(importlib.resources.files("esm_tools.namelists") / namelist.lstrip("/"))
    if namelist.endswith("/") and not path.endswith("/"):
        path += "/"
    return path


def _get_namelist_filepath_editable_install(namelist):
    return f"{_get_real_dir_from_pth_file('namelists')}/{namelist}"


def _get_config_filepath_standard_install(config):
    path = str(importlib.resources.files("esm_tools.configs") / config.lstrip("/"))
    if config.endswith("/") and not path.endswith("/"):
        path += "/"
    return path


def _get_config_filepath_editable_install(config):
    return f"{_get_real_dir_from_pth_file('configs')}/{config}"


def _get_runscript_filepath_standard_install(runscript):
    path = str(importlib.resources.files("esm_tools.runscripts") / runscript.lstrip("/"))
    if runscript.endswith("/") and not path.endswith("/"):
        path += "/"
    return path


def _get_runscript_filepath_editable_install(runscript):
    return f"{_get_real_dir_from_pth_file('runscripts')}/{runscript}"


def _get_coupling_filepath_standard_install(coupling):
    path = str(importlib.resources.files("esm_tools.couplings") / coupling.lstrip("/"))
    if coupling.endswith("/") and not path.endswith("/"):
        path += "/"
    return path


def _get_coupling_filepath_editable_install(coupling):
    return f"{_get_real_dir_from_pth_file('couplings')}/{coupling}"


def get_config_as_str(config):
    return importlib.resources.files("esm_tools.configs").joinpath(config.lstrip("/")).read_bytes()


def _list_config_dir_standard_install(dir_path):
    return [
        p.name
        for p in importlib.resources.files("esm_tools.configs").joinpath(dir_path.lstrip("/")).iterdir()
    ]


def _list_config_dir_editable_install(dir_path):
    return os.listdir(f"{_get_real_dir_from_pth_file('configs')}/{dir_path}")


# For more information on how this works, see here:
# https://stackoverflow.com/questions/62550952/including-package-data-python-from-top-level-when-package-is-in-subdirectory/62552188#62552188
def _read_config_standard_install(config):
    """
    Reads a config file for the case that you have done a standard pip install.

    Parameters
    ----------
    config : str
        The configuration to read, e.g. "machines/ollie.yaml"

    Returns
    -------
    dict :
        A dictionary representation of the configuration
    """
    if not config.endswith(".yaml"):
        config += ".yaml"
    configstr = importlib.resources.files("esm_tools.configs").joinpath(config.lstrip("/")).read_bytes()
    configdict = yaml.load(configstr, Loader=yaml.FullLoader)
    return configdict


def _read_namelist_standard_install(nml):
    """
    Reads a namelist file for the case that you have done a standard pip install.

    Parameters
    ----------
    nml : str
        The nml to read, e.g. "echam/6.3.04p2/PALEO/namelist.echam"

    Returns
    -------
    str :
        A string representation of the namelist file. This should later be
        passed to the f90nml package.
    """
    return importlib.resources.files("esm_tools.namelists").joinpath(nml.lstrip("/")).read_bytes()


def _read_config_editable_install(config):
    """
    Reads a config file for the case you have done an editable/develop install
    (e.g. pip -e).

    Parameters
    ----------
    dict :
        A dictionary representation of the configuration
    """
    if not config.endswith(".yaml"):
        config += ".yaml"
    # Note the only difference here is apparently swapping out
    # esm_tools.configs for just configs. Not sure how that works, but it seems
    # to be fine...
    with open(_get_config_filepath_editable_install(config), "r") as cfg:
        configstr = cfg.read()
    configdict = yaml.load(configstr, Loader=yaml.FullLoader)
    return configdict


def _copy_config_folder_standard_install(dest_path):
    src_path = str(importlib.resources.files("esm_tools.configs"))
    return shutil.copytree(src_path, dest_path)


def _copy_config_folder_editable_install(dest_path):
    src_path = _get_config_filepath_editable_install("")
    return shutil.copytree(src_path, dest_path)


def _copy_namelist_folder_standard_install(dest_path):
    src_path = str(importlib.resources.files("esm_tools.namelists"))
    return shutil.copytree(src_path, dest_path)


def _copy_namelist_folder_editable_install(dest_path):
    src_path = _get_namelist_filepath_editable_install("")
    return shutil.copytree(src_path, dest_path)


def _copy_runscript_folder_standard_install(dest_path):
    src_path = str(importlib.resources.files("esm_tools.runscripts"))
    return shutil.copytree(src_path, dest_path)


def _copy_runscript_folder_editable_install(dest_path):
    src_path = _get_runscript_filepath_editable_install("")
    return shutil.copytree(src_path, dest_path)


def _copy_coupling_folder_standard_install(dest_path):
    src_path = str(importlib.resources.files("esm_tools.couplings"))
    return shutil.copytree(src_path, dest_path)


def _copy_coupling_folder_editable_install(dest_path):
    src_path = _get_coupling_filepath_editable_install("")
    return shutil.copytree(src_path, dest_path)


def _read_namelist_editable_install(nml):
    """
    Reads a namelist file for the case that you have done an editable/develop install.

    Parameters
    ----------
    nml : str
        The nml to read, e.g. "echam/6.3.04p2/PALEO/namelist.echam"

    Returns
    -------
    str :
        A string representation of the namelist file. This should later be
        passed to the f90nml package.
    """
    with open(_get_namelist_filepath_editable_install("namelists", nml), "r") as nml:
        return nml.read()


# PG: Blatant theft:
# https://stackoverflow.com/questions/42582801/check-whether-a-python-package-has-been-installed-in-editable-egg-link-mode
def _dist_is_editable(dist):
    """Is distribution an editable install?"""
    for path_item in sys.path:
        egg_link = os.path.join(path_item, dist.replace("_", "-") + ".egg-link")
        if os.path.isfile(egg_link):
            return True
    return False


EDITABLE_INSTALL = _dist_is_editable("esm_tools")
"""
bool : Shows if the installation is installed in editable mode or not.
"""


# Create a function that "does the right thing", depending on how this module
# is installed
@caller_wrapper
def read_config_file(config):
    """
    Reads a configuration file, which should be seperated by "/". For example,
    "machines/ollie" will retrieve the (unparsed) configuration of the Ollie
    supercomputer.

    Parameters
    ----------
    config : str
        Configuration to get, e.g. machines/ollie.yaml, or echam/echam. You may
        omit the ".yaml" ending if you want, it will be appended automatically
        if not already there.

    Returns
    -------
    dict :
        A dictionary representation of the config.
    """
    if EDITABLE_INSTALL:
        return _read_config_editable_install(config)
    return _read_config_standard_install(config)


@caller_wrapper
def list_config_dir(dirpath):
    if EDITABLE_INSTALL:
        return _list_config_dir_editable_install(dirpath)
    return _list_config_dir_standard_install(dirpath)


@caller_wrapper
def copy_config_folder(dest_path):
    if EDITABLE_INSTALL:
        return _copy_config_folder_editable_install(dest_path)
    return _copy_config_folder_standard_install(dest_path)


@caller_wrapper
def copy_namelist_folder(dest_path):
    if EDITABLE_INSTALL:
        return _copy_namelist_folder_editable_install(dest_path)
    return _copy_namelist_folder_standard_install(dest_path)


@caller_wrapper
def copy_runscript_folder(dest_path):
    if EDITABLE_INSTALL:
        return _copy_runscript_folder_editable_install(dest_path)
    return _copy_runscript_folder_standard_install(dest_path)


@caller_wrapper
def get_namelist_filepath(namelist=""):
    if EDITABLE_INSTALL:
        return _get_namelist_filepath_editable_install(namelist)
    return _get_namelist_filepath_standard_install(namelist)


@caller_wrapper
def get_config_filepath(config=""):
    if EDITABLE_INSTALL:
        cpath = _get_config_filepath_editable_install(config)
    else:
        cpath = _get_config_filepath_standard_install(config)
    logger.debug(cpath)
    return cpath


@caller_wrapper
def get_runscript_filepath(runscript=""):
    if EDITABLE_INSTALL:
        return _get_runscript_filepath_editable_install(runscript)
    return _get_runscript_filepath_standard_install(runscript)


@caller_wrapper
def get_coupling_filepath(coupling=""):
    if EDITABLE_INSTALL:
        return _get_coupling_filepath_editable_install(coupling)
    return _get_coupling_filepath_standard_install(coupling)


@caller_wrapper
def read_namelist_file(nml):
    """Reads a namelist file from a path, seperated by "/". Similar to ``read_config_file``

    Parameters
    ----------
    nml : str
        The namelist to load

    Returns
    -------
    str :
        A string of the namelist file
    """
    if EDITABLE_INSTALL:
        return _read_namelist_editable_install(nml)
    return _read_namelist_standard_install(nml)
