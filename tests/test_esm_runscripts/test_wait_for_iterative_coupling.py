from unittest.mock import patch

import pytest

from esm_runscripts import prepcompute


def _config(couple_dir, files, chunk_number=2, **general):
    cfg = {
        "general": {
            "iterative_coupling": True,
            "chunk_number": chunk_number,
            "experiment_couple_dir": str(couple_dir),
            "files_to_wait_for": files,
        }
    }
    cfg["general"].update(general)
    return cfg


class FakeClock:
    """time.monotonic and time.sleep that advance together, without waiting."""

    def __init__(self, on_sleep=None):
        self.now = 1000.0
        self.sleeps = []
        self.on_sleep = on_sleep

    def monotonic(self):
        return self.now

    def sleep(self, seconds):
        self.sleeps.append(seconds)
        self.now += seconds
        if self.on_sleep:
            self.on_sleep(len(self.sleeps))


def _run(cfg, clock):
    with patch.object(prepcompute.time, "monotonic", clock.monotonic), patch.object(
        prepcompute.time, "sleep", clock.sleep
    ):
        return prepcompute.wait_for_iterative_coupling(cfg)


def test_returns_at_once_when_files_exist(tmp_path):
    (tmp_path / "latest_gfw_atmo.nc").write_text("x")
    clock = FakeClock()
    _run(_config(tmp_path, ["latest_gfw_atmo.nc"]), clock)
    assert clock.sleeps == []


def test_waits_until_file_appears(tmp_path):
    target = tmp_path / "latest_gfw_atmo.nc"
    clock = FakeClock(on_sleep=lambda n: n == 3 and target.write_text("x"))
    _run(_config(tmp_path, ["latest_gfw_atmo.nc"]), clock)
    assert clock.sleeps == [10, 10, 10]


def test_stops_after_default_timeout(tmp_path):
    clock = FakeClock()
    with pytest.raises(SystemExit) as excinfo:
        _run(_config(tmp_path, ["missing.nc"]), clock)
    assert excinfo.value.code == 1
    assert len(clock.sleeps) == 90  # 900 s in 10-s steps


def test_timeout_setting_is_used(tmp_path):
    clock = FakeClock()
    with pytest.raises(SystemExit):
        _run(_config(tmp_path, ["missing.nc"], files_to_wait_for_timeout=30), clock)
    assert len(clock.sleeps) == 3


def test_timeout_counts_elapsed_time_not_sleeps(tmp_path):
    clock = FakeClock()
    slow_sleep = clock.sleep

    def sleep_plus_slow_check(seconds):
        slow_sleep(seconds)
        clock.now += 50  # a slow file system makes each round much longer

    clock.sleep = sleep_plus_slow_check
    with pytest.raises(SystemExit):
        _run(_config(tmp_path, ["missing.nc"], files_to_wait_for_timeout=120), clock)
    assert len(clock.sleeps) == 2  # 2 x 60 s, not 12 x 10 s


def test_timeout_is_per_file(tmp_path):
    a, b = tmp_path / "a.nc", tmp_path / "b.nc"

    def appear(n):
        if n == 2:
            a.write_text("x")
        if n == 4:
            b.write_text("x")

    clock = FakeClock(on_sleep=appear)
    _run(_config(tmp_path, ["a.nc", "b.nc"], files_to_wait_for_timeout=30), clock)
    assert len(clock.sleeps) == 4  # 20 s for a, then 20 s for b; 40 s > 30 s in all


@pytest.mark.parametrize(
    "bad", [0, -5, "soon", None, True, float("nan"), float("inf"), "nan", "inf"]
)
def test_invalid_timeout_stops(tmp_path, bad):
    (tmp_path / "f.nc").write_text("x")
    with pytest.raises(SystemExit):
        _run(_config(tmp_path, ["f.nc"], files_to_wait_for_timeout=bad), FakeClock())


def test_no_wait_in_first_chunk_or_without_coupling(tmp_path):
    clock = FakeClock()
    _run(_config(tmp_path, ["missing.nc"], chunk_number=1), clock)
    _run(_config(tmp_path, ["missing.nc"], iterative_coupling=False), clock)
    _run(_config(tmp_path, None), clock)
    assert clock.sleeps == []


def test_single_file_name_is_one_file(tmp_path):
    target = tmp_path / "latest_gfw_atmo.nc"
    clock = FakeClock(on_sleep=lambda n: n == 2 and target.write_text("x"))
    _run(_config(tmp_path, "latest_gfw_atmo.nc"), clock)
    assert clock.sleeps == [10, 10]


def test_single_missing_file_name_names_the_file(tmp_path, capsys):
    with pytest.raises(SystemExit):
        _run(_config(tmp_path, "latest_gfw_atmo.nc"), FakeClock())
    out = capsys.readouterr()
    assert "latest_gfw_atmo.nc" in out.out + out.err
