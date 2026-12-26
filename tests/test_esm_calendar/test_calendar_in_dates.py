"""
Tests that dates use the calendar they are created with.
"""

import os

import pytest

from esm_calendar import Calendar, Date
from esm_runscripts import prepare
from esm_runscripts.prev_run import PrevRunInfo

NO_LEAP = Calendar(0)
GREGORIAN = Calendar(1)
DAYS_30 = Calendar(30)


@pytest.mark.parametrize(
    "calendar, day_of_year", [(NO_LEAP, 60), (GREGORIAN, 61), (DAYS_30, 61)]
)
def test_day_of_year(calendar, day_of_year):
    """1952 is a leap year in the gregorian calendar only."""
    date = Date("1952-03-01", calendar)
    assert date.doy == day_of_year
    assert date.sdoy == str(day_of_year)


def test_default_calendar_is_gregorian():
    assert Date("1952-03-01").doy == 61


@pytest.mark.parametrize(
    "calendar, last_of_february",
    [
        (NO_LEAP, "1952-02-28T00:00:00"),
        (GREGORIAN, "1952-02-29T00:00:00"),
        (DAYS_30, "1952-02-30T00:00:00"),
    ],
)
def test_add_and_subtract(calendar, last_of_february):
    """The results of additions and subtractions stay in the same calendar."""
    first_of_march = Date("1952-02-01", calendar) + (0, 1, 0, 0, 0, 0)
    assert str(first_of_march) == "1952-03-01T00:00:00"
    last_day = first_of_march - (0, 0, 1, 0, 0, 0)
    assert str(last_day) == last_of_february
    assert last_day + (0, 0, 1, 0, 0, 0) == first_of_march


@pytest.mark.parametrize("calendar, days", [(NO_LEAP, 365), (GREGORIAN, 366)])
def test_difference(calendar, days):
    start = Date("1952-01-01", calendar)
    end = start + (1, 0, 0, 0, 0, 0)
    assert (end - start)[2] == days


def test_date_from_date():
    """A date created from another date is a full copy of it."""
    original = Date("1952-03-01T06:00:00", NO_LEAP)
    copied = Date(original)
    assert copied == original
    assert copied.format() == original.format()
    assert copied.sdoy == "60"
    assert copied.smonth == "03"
    assert str(copied - (0, 0, 1, 0, 0, 0)) == "1952-02-28T06:00:00"
    assert Date(original, GREGORIAN).sdoy == "61"


@pytest.mark.parametrize(
    "leapyear, end_date, seconds",
    [
        (False, "1952-02-28T00:00:00", 28 * 86400),
        (True, "1952-02-29T00:00:00", 29 * 86400),
    ],
)
def test_run_dates(leapyear, end_date, seconds):
    """The dates and the length of a run follow ``general.leapyear``."""
    config = {
        "general": {
            "leapyear": leapyear,
            "valid_model_names": [],
            "initial_date": "1952-02-01",
            "current_date": "1952-02-01",
            "final_date": "1953-01-01",
            "nmonth": 1,
        }
    }
    config = prepare.set_restart_chunk(config)
    config = prepare.set_leapyear(config)
    config = prepare.set_overall_calendar(config)
    general = prepare.set_most_dates(config)["general"]
    assert str(general["next_date"]) == "1952-03-01T00:00:00"
    assert str(general["end_date"]) == end_date
    assert general["runtime"][5] == seconds


def test_prev_run_config_file(tmp_path):
    """The config file of the previous run is found by its last day."""
    config_dir = tmp_path / "test" / "config"
    config_dir.mkdir(parents=True)
    config_file = config_dir / "test_finished_config.yaml_19520201-19520228"
    config_file.touch()
    config = {
        "general": {
            "expid": "test",
            "experiment_dir": str(tmp_path / "test"),
            "iterative_coupled_model": "",
            "run_number": 2,
            "current_date": "1952-03-01",
            "calendar": NO_LEAP,
        },
        "fesom": {"time_step": 1800},
    }
    prev_run = PrevRunInfo(config)
    found_file, prev_date = prev_run.find_config("fesom")
    assert os.path.samefile(found_file, config_file)
    assert str(prev_date) == "1952-02-28T23:30:00"
