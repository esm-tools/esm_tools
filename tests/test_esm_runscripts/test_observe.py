"""Tests for the coupling-failure sentinel and PID checks in ``observe.py``."""

import os

import pytest

from esm_runscripts import observe


def make_config(couple_dir, jobtype="observe_couple_in", mode="serial"):
    return {
        "general": {
            "jobtype": jobtype,
            "experiment_couple_dir": str(couple_dir),
            "coupling_mode": mode,
            "setup_name": "awiesm3",
            "submitted": False,
            "launcher_pid": -666,
        }
    }


def write_sentinel(couple_dir, name=".coupling_failed", reason="ice2fesom FAILED"):
    path = couple_dir / name
    path.write_text(reason + "\n")
    return path


def test_no_sentinel_returns_config(tmp_path):
    config = make_config(tmp_path)
    assert observe.check_coupling_failure(config) is config


def test_sentinel_stops_workflow_and_is_removed(tmp_path):
    sentinel = write_sentinel(tmp_path)
    with pytest.raises(SystemExit) as excinfo:
        observe.check_coupling_failure(make_config(tmp_path))
    assert excinfo.value.code == 1
    assert not sentinel.exists()


def test_non_coupling_observe_ignores_sentinel(tmp_path):
    sentinel = write_sentinel(tmp_path)
    config = make_config(tmp_path, jobtype="observe_compute")
    assert observe.check_coupling_failure(config) is config
    assert sentinel.exists()


def test_missing_couple_dir_returns_config():
    config = make_config("")
    assert observe.check_coupling_failure(config) is config


def test_concurrent_chain_sentinel_stops_workflow(tmp_path):
    sentinel = write_sentinel(tmp_path, name=".coupling_failed.awiesm3")
    with pytest.raises(SystemExit):
        observe.check_coupling_failure(make_config(tmp_path, mode="concurrent"))
    assert not sentinel.exists()


def test_serial_ignores_chain_sentinel(tmp_path):
    sentinel = write_sentinel(tmp_path, name=".coupling_failed.awiesm3")
    config = make_config(tmp_path)
    assert observe.check_coupling_failure(config) is config
    assert sentinel.exists()


def test_concurrent_other_chain_sentinel_is_ignored(tmp_path):
    sentinel = write_sentinel(tmp_path, name=".coupling_failed.pism")
    config = make_config(tmp_path, mode="concurrent")
    assert observe.check_coupling_failure(config) is config
    assert sentinel.exists()


def test_wait_and_observe_applies_sentinel_check(tmp_path):
    write_sentinel(tmp_path)
    with pytest.raises(SystemExit):
        observe.wait_and_observe(make_config(tmp_path))


@pytest.mark.parametrize(
    "pid, expected",
    [(os.getpid(), True), (str(os.getpid()), True), (-666, False), ("x", False),
     (None, False)],
)
def test_job_is_still_running(pid, expected):
    assert observe.job_is_still_running({"general": {"launcher_pid": pid}}) is expected
