"""The restart conversion is opt-in and only armed on the first branch leg."""
from pathlib import Path

import jinja2
import pytest
import yaml


TEMPLATE = Path(__file__).resolve().parents[2] / "namelists/lpj_guess/lpjg_steps.yaml.j2"


@pytest.mark.parametrize("enabled,run_number,expected", [
    (None, 1, None), (False, 1, None), (False, 2, None),
    (True, 1, True), (True, "1", True), (True, 2, False),
    (True, "12", False),
])
def test_one_time_lu_is_only_armed_on_first_leg(enabled, run_number, expected):
    lpjg = dict(time_step=86400, run_year=1850, run_month=1, run_day=1,
                ndays_per_run=365, resolution="TCO319", grid_product="legacy",
                selected_grid_name="L320", fixed_LU=2021,
                fixed_CO2=2021, fixed_ndep=2021)
    if enabled is not None:
        lpjg["one_time_LU_transfer"] = enabled
    template = jinja2.Environment(undefined=jinja2.StrictUndefined).from_string(
        TEMPLATE.read_text())
    result = yaml.safe_load(template.render(
        lpj_guess=lpjg, general={"run_number": run_number}))
    assert result.get("one_time_LU_transfer") is expected
    if expected is None:
        assert "one_time_LU_transfer" not in result
    assert result["fixed_LU"] == 2021
    assert result["fixed_CO2"] == 2021
    assert result["fixed_ndep"] == 2021
