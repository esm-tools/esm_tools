"""Tests for the catalog job that runs after tidy (defaults.yaml and catalog.sh)."""

import os
import subprocess

import esm_tools

CATALOG_SH = os.path.join(
    esm_tools.get_config_filepath(), "esm_software/esm_runscripts/catalog.sh"
)


def _workflow_with_defaults(**general):
    """The workflow built from the shared defaults, as ESM-Tools builds it."""
    from esm_parser import choose_blocks
    from esm_runscripts import config_initialization, workflow

    config = {
        "general": {"valid_model_names": ["fesom"], "jobtype": "tidy", **general},
        "fesom": {"nproc": 4},
        "computer": {"partitions": {"compute": {"name": "compute"}, "pp": {"name": "pp"}}},
    }
    config = config_initialization.add_esm_runscripts_defaults_to_config(config)
    choose_blocks(config)
    return workflow.assemble_workflow(config)["general"]["workflow"]


def test_catalog_job_runs_after_tidy_by_default():
    flow = _workflow_with_defaults()

    assert flow["subjob_clusters"]["tidy"]["next_submit"] == ["catalog", "prepcompute"]
    assert flow["subjob_clusters"]["catalog"]["batch_or_shell"] == "batch"
    assert flow["subjob_clusters"]["catalog"]["nproc"] == 1
    assert flow["next_run_triggered_by"] == "tidy"


def test_catalog_job_can_be_switched_off():
    flow = _workflow_with_defaults(catalog=False)

    assert "catalog" not in flow["subjob_clusters"]
    assert flow["subjob_clusters"]["tidy"]["next_submit"] == ["prepcompute"]


def test_catalog_sh_runs_the_scan(tmp_path):
    calls = tmp_path / "calls.txt"
    program = tmp_path / "esm-catalog"
    program.write_text(f'#!/bin/bash\necho "$@" >> {calls}\n')
    program.chmod(0o755)

    result = subprocess.run([CATALOG_SH, str(program), "/exp"])

    assert result.returncode == 0
    assert calls.read_text().split() == ["workflow", "scan", "--exp-root", "/exp"]


def test_catalog_sh_explains_a_failed_scan(tmp_path):
    result = subprocess.run(
        [CATALOG_SH, str(tmp_path / "missing"), "/exp"], capture_output=True, text=True
    )

    assert result.returncode == 1
    assert "general.catalog_command" in result.stderr
