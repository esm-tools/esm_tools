"""couplings/utils/continue_experiment_slim.py: which dated couple-dir files
continue_experiment.sh --slim leaves out."""
import importlib.util
import os


def _slim():
    path = os.path.join(
        os.path.dirname(__file__), "..", "..", "couplings", "utils", "continue_experiment_slim.py"
    )
    spec = importlib.util.spec_from_file_location("continue_experiment_slim", path)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def _touch(path):
    os.makedirs(os.path.dirname(path), exist_ok=True)
    with open(path, "w") as handle:
        handle.write("x")


def _excluded(couple, capsys):
    assert _slim().main(["x", str(couple)]) == 0
    return set(capsys.readouterr().out.split())


def test_keeps_newest_and_link_targets(tmp_path, capsys):
    c = tmp_path / "couple"
    for y in (3141, 3142, 3143):
        _touch(str(c / ("gfw_atmo_%d-01-01T00:00:00-%d-12-31T00:00:00.nc" % (y, y))))
        _touch(str(c / ("hdpara_%d0101.nc" % y)))
    # the routes of 3141 are still in use (kept since: below min_change)
    _touch(str(c / "hd" / "last_update"))
    (c / "hd" / "last_update").write_text("31410101\n")
    os.symlink(str(c / "hdpara_31410101.nc"), str(c / "latest_hdpara.nc"))
    _touch(str(c / "sea_level_history.dat"))
    out = _excluded(c, capsys)
    assert out == {
        "/gfw_atmo_3141-01-01T00:00:00-3141-12-31T00:00:00.nc",
        "/gfw_atmo_3142-01-01T00:00:00-3142-12-31T00:00:00.nc",
        "/hdpara_31420101.nc",
    }


def test_domain_folders_and_long_years(tmp_path, capsys):
    c = tmp_path / "couple"
    d = c / "pism_nh"
    # 5-digit years sort numerically, not as text
    for y in (9990, 43670):
        _touch(str(d / ("pism_forcing_%d-01-01T00:00:00-%d-12-31T00:00:00.dat" % (y, y + 9))))
        _touch(str(d / ("ocean_forcing4pism_ver1.2.dis.%d-%d.nc" % (y, y + 9))))
    out = _excluded(c, capsys)
    assert out == {
        "/pism_nh/pism_forcing_9990-01-01T00:00:00-9999-12-31T00:00:00.dat",
        "/pism_nh/ocean_forcing4pism_ver1.2.dis.9990-9999.nc",
    }


def test_sealevel_hd_and_undated_untouched(tmp_path, capsys):
    c = tmp_path / "couple"
    for name in ("sealevel/selen_state.nc", "hd/31410101/delta.nc", "hd/31420101/delta.nc",
                 "pism_nh/ice_file_for_atmosphere.nc", "pism_nh/sea_level_reference.dat",
                 "echam6_new_orography_before_calnoro_high_res.nc"):
        _touch(str(c / name))
    assert _excluded(c, capsys) == set()
