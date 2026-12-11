import os
from unittest.mock import patch

import pytest

from esm_runscripts import resubmit


def test_submit_succeeds_on_zero_status():
    config = {
        "computer": {"batch_system": "slurm"},
        "general": {"submit_command": ["echo ok", "echo ok2"]},
    }
    with patch.object(resubmit.os, "system", return_value=0) as mock_system:
        result = resubmit.submit(config)
    assert result is config
    assert mock_system.call_count == 2


def test_submit_propagates_nonzero_exit_code():
    config = {
        "computer": {"batch_system": "slurm"},
        "general": {"submit_command": ["sbatch job1.run", "sbatch job2.run"]},
    }
    wait_status = 42 << 8
    with patch.object(resubmit.os, "system", return_value=wait_status) as mock_system:
        with pytest.raises(SystemExit) as excinfo:
            resubmit.submit(config)
    assert excinfo.value.code == 42
    # Must stop immediately after the failed command.
    assert mock_system.call_count == 1


def test_submit_propagates_signal_termination():
    config = {
        "computer": {"batch_system": "slurm"},
        "general": {"submit_command": ["sbatch killed.run"]},
    }
    # Low 7 bits = signal number (SIGKILL = 9)
    wait_status = 9
    expected = (
        128 + 9
        if hasattr(os, "waitstatus_to_exitcode")
        else 128 + 9
    )
    with patch.object(resubmit.os, "system", return_value=wait_status):
        with pytest.raises(SystemExit) as excinfo:
            resubmit.submit(config)
    assert excinfo.value.code == expected


def _iterative_config(tmp_path):
    return {
        "general": {
            "expid": "exp",
            "setup_name": "awiesm",
            "experiment_log_dir": str(tmp_path),
            "original_config": {"model1": {}, "model2": {}},
        },
        "model1": {"setup_name": "awiesm"},
        "model2": {"setup_name": "pism_nh"},
    }


@pytest.mark.parametrize(
    "last_line, done",
    [
        (" 2026-12-10 18:03:15.745 | PROGRESS | Experiment over\n", True),
        ("# Experiment over\n", True),
        (" 2026-12-10 18:02:45.618 | PROGRESS | observe_couple_out 3 - start\n", False),
    ],
)
def test_end_of_experiment_all_models_reads_the_other_log(tmp_path, last_line, done):
    (tmp_path / "exp_pism_nh.log").write_text(
        " 2026-12-10 17:50:37.593 | PROGRESS | compute 3 - start\n" + last_line
    )
    assert resubmit.end_of_experiment_all_models(_iterative_config(tmp_path)) is done


def test_end_of_experiment_all_models_without_other_log(tmp_path):
    assert resubmit.end_of_experiment_all_models(_iterative_config(tmp_path)) is False
