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
