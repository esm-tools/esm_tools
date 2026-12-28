"""general.iterative_coupling_continues: chunk 1 of an experiment that continues
another one couples like any later chunk (couplings/RUNNING.md, section 6b)."""
import importlib.util
import os

from unittest.mock import patch

import pytest

from esm_runscripts import chunky_parts, prepcompute, workflow


def _general(chunk_number, **extra):
    general = {"iterative_coupling": True, "chunk_number": chunk_number}
    general.update(extra)
    return {"general": general}


@pytest.mark.parametrize(
    "chunk_number, continues, expected",
    [
        (1, None, True),
        (1, False, True),
        (1, True, False),
        (1, "true", False),
        (1, "False", True),
        (2, None, False),
        (2, True, False),
    ],
)
def test_first_coupling_chunk(chunk_number, continues, expected):
    extra = {} if continues is None else {"iterative_coupling_continues": continues}
    cfg = chunky_parts.set_first_coupling_chunk(_general(chunk_number, **extra))
    assert cfg["general"]["first_coupling_chunk"] is expected


def _cluster_config(chunk_number, first_coupling_chunk, skip_chunk_number=1):
    cfg = _general(chunk_number, first_coupling_chunk=first_coupling_chunk)
    cfg["general"]["workflow"] = {
        "subjob_clusters": {"couple_in": {"skip_chunk_number": skip_chunk_number}}
    }
    return cfg


def test_couple_in_skipped_at_coupling_start():
    assert workflow.skip_cluster("couple_in", _cluster_config(1, True))


def test_couple_in_runs_in_chunk_1_of_a_continuation():
    assert not workflow.skip_cluster("couple_in", _cluster_config(1, False))


def test_couple_in_runs_in_later_chunks():
    assert not workflow.skip_cluster("couple_in", _cluster_config(2, False))


def test_other_skip_chunk_numbers_unchanged():
    # only skip_chunk_number 1 means "the start of the coupling"
    assert workflow.skip_cluster("couple_in", _cluster_config(3, False, skip_chunk_number=3))


def test_skip_without_flag_keeps_old_behaviour():
    cfg = _cluster_config(1, True)
    del cfg["general"]["first_coupling_chunk"]
    assert workflow.skip_cluster("couple_in", cfg)


def _wait_config(couple_dir, **general):
    cfg = _general(1, experiment_couple_dir=str(couple_dir),
                   files_to_wait_for=["latest_gfw_atmo.nc"],
                   files_to_wait_for_timeout=30)
    cfg["general"].update(general)
    return cfg


def _wait(cfg):
    """Run the wait with a clock that advances by the sleeps; return the sleeps."""
    clock = {"now": 0.0, "sleeps": []}

    def sleep(seconds):
        clock["sleeps"].append(seconds)
        clock["now"] += seconds

    with patch.object(prepcompute.time, "monotonic", lambda: clock["now"]), patch.object(
        prepcompute.time, "sleep", sleep
    ):
        prepcompute.wait_for_iterative_coupling(cfg)
    return clock["sleeps"]


def test_no_wait_at_coupling_start(tmp_path):
    assert _wait(_wait_config(tmp_path, first_coupling_chunk=True)) == []


def test_wait_in_chunk_1_of_a_continuation(tmp_path):
    # the file never appears: the wait polls until the timeout and stops
    with pytest.raises(SystemExit):
        _wait(_wait_config(tmp_path, first_coupling_chunk=False))


def test_wait_in_chunk_1_of_a_continuation_finds_file(tmp_path):
    (tmp_path / "latest_gfw_atmo.nc").write_text("x")
    assert _wait(_wait_config(tmp_path, first_coupling_chunk=False)) == []


def _env_awiesm():
    path = os.path.join(
        os.path.dirname(__file__), "..", "..", "couplings", "envs", "env_awiesm.py"
    )
    spec = importlib.util.spec_from_file_location("env_awiesm", path)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def test_disch_files_empty_at_coupling_start():
    env = _env_awiesm()
    cfg = _general(1, first_coupling_chunk=True)
    cfg["fesom"] = {"disch_file": "/couple/latest_discharge.nc"}
    assert env.fesom_disch_files(cfg) == ""


def test_disch_files_used_in_chunk_1_of_a_continuation():
    env = _env_awiesm()
    cfg = _general(1, first_coupling_chunk=False)
    cfg["fesom"] = {"disch_file": "/couple/latest_discharge.nc"}
    assert env.fesom_disch_files(cfg) == "/couple/latest_discharge.nc"


def _inputs_config(first_coupling_chunk, resolved=True, chunk_number=1):
    cfg = _general(chunk_number, first_coupling_chunk=first_coupling_chunk)
    echam_work = {"jansurf": "unit.24", "vltclim": "unit.90", "vgratclim": "unit.91", "janspec": "unit.23"}
    jsbach_work = {"jsbach": "jsbach.nc", "lctlib": "lctlib.def"}
    echam_src = {"jansurf": "/pool/T63_jan_surf.nc", "vltclim": "/pool/VLTCLIM.nc", "vgratclim": "/pool/VGRATCLIM.nc"}
    jsbach_src = {"jsbach": "/exp/couple/latest_jsbach_init_file.nc", "lctlib": "/model/lctlib_nlct21.def"}
    if resolved:
        echam = {"input_sources": echam_src}
        jsbach = {"input_sources": jsbach_src}
    else:
        # input_files: category -> source key (jsbach: ${jsbach_init_source})
        echam = {"input_files": {k: k for k in echam_src}, "input_sources": echam_src}
        jsbach = {
            "input_files": {"jsbach": "jsbach_ismc", "lctlib": "lctlib"},
            "input_sources": {"jsbach_ismc": jsbach_src["jsbach"], "lctlib": jsbach_src["lctlib"]},
        }
    echam.update(experiment_input_dir="/exp/input/echam/", input_in_work=echam_work)
    jsbach.update(experiment_input_dir="/exp/input/jsbach/", input_in_work=jsbach_work)
    cfg.update(echam=echam, jsbach=jsbach)
    return cfg


EXPECTED_SOURCES = (
    "/pool/T63_jan_surf.nc,/pool/VLTCLIM.nc,/pool/VGRATCLIM.nc,"
    "/exp/couple/latest_jsbach_init_file.nc,/model/lctlib_nlct21.def"
)
EXPECTED_TARGETS = (
    "/exp/input/echam/unit.24,/exp/input/echam/unit.90,/exp/input/echam/unit.91,"
    "/exp/input/jsbach/jsbach.nc,/exp/input/jsbach/lctlib.def"
)


@pytest.mark.parametrize("resolved", [True, False])
def test_continuation_inputs_in_chunk_1_of_a_continuation(resolved):
    env = _env_awiesm()
    assert env.continuation_inputs(_inputs_config(False, resolved)) == (EXPECTED_SOURCES, EXPECTED_TARGETS)


@pytest.mark.parametrize("first, chunk", [(True, 1), (False, 2)])
def test_continuation_inputs_empty_otherwise(first, chunk):
    env = _env_awiesm()
    assert env.continuation_inputs(_inputs_config(first, chunk_number=chunk)) == ("", "")


def test_continuation_inputs_names_a_missing_source():
    env = _env_awiesm()
    cfg = _inputs_config(False)
    del cfg["jsbach"]["input_sources"]["lctlib"]
    sources, targets = env.continuation_inputs(cfg)
    assert sources.split(",")[-1] == "missing:jsbach.lctlib"
    assert targets.split(",")[-1] == "/exp/input/jsbach/lctlib.def"


def test_continuation_inputs_from_input_targets():
    """At couple_in time the config has input_targets, no input_in_work
    (esm_runscripts -c, smallLIS_core2_splittest2_136ka runscripts)."""
    env = _env_awiesm()
    cfg = _inputs_config(False)
    for name in ("echam", "jsbach"):
        work = cfg[name].pop("input_in_work")
        cfg[name]["input_targets"] = {k: "/exp/run_x/work/" + v for k, v in work.items()}
    assert env.continuation_inputs(cfg) == (EXPECTED_SOURCES, EXPECTED_TARGETS)


@pytest.mark.parametrize("chunk", [1, "1"])
def test_continuation_inputs_with_chunk_number_as_string(chunk):
    """chunk_number as a string must not skip the staging (back to exit 49/42)."""
    env = _env_awiesm()
    cfg = _inputs_config(False)
    cfg["general"]["chunk_number"] = chunk
    assert env.continuation_inputs(cfg) == (EXPECTED_SOURCES, EXPECTED_TARGETS)
    assert env.chunk_number(cfg) == 1
    del cfg["general"]["first_coupling_chunk"]
    assert env.first_coupling_chunk(cfg) is True
