"""Tests for esm_catalog.scan.workspace."""

from __future__ import annotations

import fcntl

import pytest
from upath import UPath

from esm_catalog.scan import workspace
from esm_catalog.scan.workspace import WorkspaceState, load_state, save_state


def test_load_state_none_when_never_scanned(tmp_path):
    assert load_state(UPath(tmp_path) / "catalog") is None


def test_load_state_none_for_missing_remote_backend_too():
    # A single read_text() + FileNotFoundError, not exists()-then-read_text()
    # -- confirm the exception path also fires on a non-local fsspec backend.
    assert load_state(UPath("memory://workspace/never-scanned/catalog")) is None


def test_load_state_round_trips_saved_state(tmp_path):
    catalog = UPath(tmp_path) / "catalog"
    state = WorkspaceState(experiment_id="exp-alpha")
    save_state(catalog, state)

    loaded = load_state(catalog)

    assert loaded == state


def test_catalog_lock_makes_a_second_scan_wait(tmp_path):
    """While one scan holds the lock, another cannot take it; afterwards it can."""
    catalog = UPath(tmp_path / "catalog")
    with workspace.catalog_lock(catalog):
        with open(catalog / ".lock") as other, pytest.raises(BlockingIOError):
            fcntl.flock(other, fcntl.LOCK_EX | fcntl.LOCK_NB)
    with open(catalog / ".lock") as other:
        fcntl.flock(other, fcntl.LOCK_EX | fcntl.LOCK_NB)


def test_catalog_lock_skips_remote_catalogs():
    """A remote catalog is not locked (and not created)."""
    with workspace.catalog_lock(UPath("memory://catalog")):
        pass


def test_catalog_lock_skips_a_catalog_that_cannot_be_created(tmp_path):
    """No lock (and no error) where the catalog folder cannot be created."""
    not_a_folder = tmp_path / "file"
    not_a_folder.write_text("")
    with workspace.catalog_lock(UPath(not_a_folder / "catalog")):
        pass
