"""
Event-driven rendezvous for concurrent iterative coupling (coupling_mode:
concurrent). One esm_runscripts chain per model runs its cycles simultaneously
with the others, with a one-cycle lag; each chain's leg N (N>1) requires the
chunk-(N-1) done-markers of the chains it depends on, in the couple dir.

Dependencies are hub and spokes (see dependencies()): model1, the ESM, needs
every other chain; every other chain (one ice sheet each) needs only model1.
With two chains this is the original rule: each needs its sibling.

No waiting process exists anywhere: a chain that finds a marker missing at a
rendezvous point PARKS -- it writes an atomic ``couple/.parked.<chain>`` state
file listing the markers it waits for, and exits. When a chain's leg end
touches its own done-marker, it checks every parked chain, atomically claims
the park file of one whose markers are now all there and re-invokes it in its
allocation tail (the same class of 1-core tail work the serial chain runs
today). The park->recheck / mark->check-parked ordering plus rename-atomicity
close the simultaneous-arrival race, also when two spokes end together.

Mutual parking is impossible: markers are monotone per chain, and a chain only
parks on a marker another chain has not yet produced, which implies that chain
is still running (or crashed -- in which case relaunching it revives everyone).
"""

import os
import subprocess
import sys

from loguru import logger

from . import chunky_parts


def _log(message):
    """PROGRESS-level if the custom level is registered, info otherwise."""
    try:
        logger.progress(message)
    except AttributeError:
        logger.info(message)


def _couple_dir(config):
    """Experiment couple dir, also before _add_all_folders has built the paths
    (entry_park_check runs early in the prepare recipe)."""
    couple = config["general"].get("experiment_couple_dir")
    if couple:
        return couple
    base = chunky_parts._early_resolve(config, config["general"]["base_dir"])
    return os.path.join(base, config["general"]["expid"], "couple")


def marker_path(config, model, chunk):
    return os.path.join(_couple_dir(config), f"{model}_chunk_{chunk}.done")


def chain_names(config):
    """setup_names of all model chains, in modelN order."""
    names, index = [], 1
    while "model" + str(index) in config:
        names.append(config["model" + str(index)]["setup_name"])
        index += 1
    return names


def dependencies(config, chain=None):
    """setup_names of the chains whose chunk-(N-1) markers ``chain`` needs.

    Hub and spokes: model1 (the ESM) is the hub and needs every other chain (one
    ice sheet each); every other chain needs only the hub. With two chains each
    one needs the other, which is the original sibling rule.
    """
    chain = chain or chunky_parts._chain_name(config)
    names = chain_names(config)
    if len(names) < 2 or chain not in names:
        return []
    hub = names[0]
    if chain == hub:
        return [name for name in names[1:] if name != hub]
    return [hub]


def sibling_name(config):
    """The first chain this one depends on (the only one, with two chains)."""
    deps = dependencies(config)
    return deps[0] if deps else None


def _park_file(config, chain=None):
    chain = chain or chunky_parts._chain_name(config)
    return os.path.join(_couple_dir(config), f".parked.{chain}")


def required_markers(config, upcoming_chunk, chain=None):
    """Markers the upcoming chunk of ``chain`` (default: this chain) needs; empty
    on chunk 1, which boots from the pool."""
    if int(upcoming_chunk) <= 1:
        return []
    return [
        marker_path(config, dep, int(upcoming_chunk) - 1)
        for dep in dependencies(config, chain)
    ]


def required_marker(config, upcoming_chunk):
    """The first marker the upcoming own chunk still lacks; if none is missing,
    the last one it needs (None on chunk 1). With two chains this is the
    sibling's marker, as before."""
    needed = required_markers(config, upcoming_chunk)
    for marker in needed:
        if not os.path.isfile(marker):
            return marker
    return needed[-1] if needed else None


def _all_present(markers):
    return all(os.path.isfile(marker) for marker in markers)


def park_if_needed(config, upcoming_chunk):
    """Park this chain if any marker ``upcoming_chunk`` needs is missing.

    Returns True if the chain parked (caller must stop the leg/resubmission);
    False if the markers are present (or not needed) and the chain may continue.
    """
    needed = required_markers(config, upcoming_chunk)
    if _all_present(needed):
        return False

    park = _park_file(config)
    tmp = park + f".tmp.{os.getpid()}"
    with open(tmp, "w") as fid:
        fid.write("".join(marker + "\n" for marker in needed))
    os.replace(tmp, park)

    # re-check: a sibling may have produced the last marker (and checked for
    # parked chains) between our first check and the park write
    if _all_present(needed):
        try:
            os.rename(park, park + f".unparked.{os.getpid()}")
            os.remove(park + f".unparked.{os.getpid()}")
            return False  # we won the unpark -- continue ourselves
        except FileNotFoundError:
            pass  # a sibling claimed it and is reviving us -- stop this instance

    missing = [os.path.basename(m) for m in needed if not os.path.isfile(m)]
    _log(
        f"Concurrent coupling: parked -- waiting for {', '.join(missing)} "
        f"(chain resumes automatically when the sibling produces it)"
    )
    return True


def revive_parked_sibling(config):
    """At leg end: revive every other chain that is parked and whose awaited
    markers now all exist, by claiming its park file and re-invoking it in this
    tail. The claim is an atomic rename, so when two chains end together only
    one of them revives a chain that waited for both."""
    own = chunky_parts._chain_name(config)
    for sibling in chain_names(config):
        if sibling != own:
            _revive_if_ready(config, sibling)


def _revive_if_ready(config, sibling):
    park = _park_file(config, chain=sibling)
    if not os.path.isfile(park):
        return
    try:
        with open(park) as fid:
            needed = [line.strip() for line in fid if line.strip()]
    except OSError:
        return
    if not needed or not _all_present(needed):
        return  # parked on something not produced yet

    claimed = park + f".claimed.{os.getpid()}"
    try:
        os.rename(park, claimed)
    except FileNotFoundError:
        return  # someone else claimed it
    os.remove(claimed)

    scriptname = config["general"]["scriptname"]
    expid = config["general"]["expid"]
    command = [
        "esm_runscripts",
        scriptname,
        "-e",
        expid,
        "--coupling-chain",
        sibling,
    ]
    _log(
        f"Concurrent coupling: reviving parked chain {sibling} "
        f"({', '.join(os.path.basename(m) for m in needed)} now available)"
    )
    try:
        subprocess.check_call(
            command, cwd=config["general"]["experiment_scripts_dir"]
        )
    except (OSError, subprocess.CalledProcessError) as error:
        logger.error(f"Reviving chain {sibling} failed ({error}); restoring park file")
        tmp = park + f".tmp.{os.getpid()}"
        with open(tmp, "w") as fid:
            fid.write("".join(marker + "\n" for marker in needed))
        os.replace(tmp, park)


def entry_park_check(config):
    """Rendezvous check on a FRESH invocation of a chain (cold start, recovery
    relaunch, revival): if this leg's sibling marker is missing, park and exit.

    In-tail resubmissions pass an explicit jobtype and skip this (their marker
    presence was checked at the previous leg's end)."""
    if chunky_parts._coupling_mode(config) != "concurrent":
        return config
    jobtype = config["general"].get("command_line_config", {}).get("jobtype", "unknown")
    if jobtype != "unknown":
        return config
    if park_if_needed(config, config["general"]["chunk_number"]):
        sys.exit(0)
    # this chain is running, so it is not parked: drop any stale park file (e.g.
    # restored by a failed revive) so the sibling cannot launch a duplicate
    stale = _park_file(config)
    if os.path.isfile(stale):
        logger.info(f"Concurrent coupling: clearing stale {os.path.basename(stale)}")
        try:
            os.remove(stale)
        except OSError:
            pass
    return config
