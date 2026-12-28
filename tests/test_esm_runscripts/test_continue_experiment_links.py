"""continue_experiment.sh re-points links into the old couple dir to the copy,
also when the coupling wrote them through a symlinked base_dir
(smallLIS_core2_splittest2_136ka: "re-pointed 0 link(s)")."""
import os
import shutil
import subprocess

import pytest

SCRIPT = os.path.join(
    os.path.dirname(__file__), "..", "..", "couplings", "utils", "continue_experiment.sh"
)


@pytest.mark.skipif(shutil.which("rsync") is None, reason="needs rsync")
@pytest.mark.parametrize("via_symlink", [True, False])
def test_links_repointed(tmp_path, via_symlink):
    real = tmp_path / "real"
    old = real / "exp1"
    new = real / "exp2"
    (old / "couple" / "sealevel" / "selen_run").mkdir(parents=True)
    (old / "restart" / "echam").mkdir(parents=True)
    new.mkdir()
    alias = tmp_path / "alias"
    alias.symlink_to(real)
    base = alias if via_symlink else real
    oc = base / "exp1" / "couple"   # the path form the coupling wrote

    rst = old / "restart" / "echam" / "restart_exp1_echam_52001231.nc"
    rst.write_text("r")
    (old / "restart" / "echam" / "restart_exp1_echam.nc").symlink_to(rst)
    (old / "couple" / "atmo_5196.nc").write_text("a")
    (old / "couple" / "jsbach_init_file_A.nc").write_text("j")
    (old / "couple" / "sealevel" / "selen_run" / "sh_real.bin").write_text("s")
    outside = tmp_path / "pool.nc"
    outside.write_text("p")
    links = {
        "latest_atmo_forcing_file.nc": str(oc) + "//atmo_5196.nc",          # double slash as written
        "latest_jsbach_init_file.nc": str(oc) + "/jsbach_init_file_A.nc",
        "link_to_link.nc": str(oc) + "/latest_jsbach_init_file.nc",         # stays a link to the link
        "sealevel/selen_run/sh.bin": str(oc) + "/sealevel/selen_run/sh_real.bin",
        "pool_link.nc": str(outside),                                       # outside: unchanged
        "relative.nc": "atmo_5196.nc",                                      # relative: unchanged
    }
    for name, target in links.items():
        os.symlink(target, old / "couple" / name)

    out = subprocess.run(
        ["bash", SCRIPT, str(base / "exp1"), str(base / "exp2")],
        capture_output=True, text=True,
    )
    assert out.returncode == 0, out.stdout + out.stderr
    assert "re-pointed 4 link(s)" in out.stdout

    nc = new / "couple"
    assert os.readlink(nc / "latest_atmo_forcing_file.nc") == str(nc / "atmo_5196.nc")
    assert os.readlink(nc / "latest_jsbach_init_file.nc") == str(nc / "jsbach_init_file_A.nc")
    assert os.readlink(nc / "link_to_link.nc") == str(nc / "latest_jsbach_init_file.nc")
    assert os.readlink(nc / "sealevel/selen_run/sh.bin") == str(nc / "sealevel/selen_run/sh_real.bin")
    assert os.readlink(nc / "pool_link.nc") == str(outside)
    assert os.readlink(nc / "relative.nc") == "atmo_5196.nc"
    for name in links:
        assert os.path.exists(nc / name), name
