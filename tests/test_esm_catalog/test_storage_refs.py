"""Storage references and schemes: where an asset's file is (STAC storage extension)."""

from __future__ import annotations

from datetime import datetime, timezone

import pytest
from pystac import Asset, Item

import esm_catalog.push as pushmod
from esm_catalog import storage_refs
from esm_catalog.config import Settings
from esm_catalog.item import make_item
from esm_catalog.registry import EXTENSION_URLS, Extension
from esm_catalog.storage_refs import (
    apply_storage,
    merge_schemes,
    scheme_of,
    storage_ref,
)
from esm_catalog.types import StorageMount

from .helpers import make_exp_metadata, make_file_metadata

STORAGE_URL = EXTENSION_URLS[Extension.storage]
HSM = StorageMount(type="HSM", tier="offline", platform="scoutfs://hsm.dmawi.de")


@pytest.fixture(autouse=True)
def _clean_mount_cache():
    storage_refs.configured_mounts.cache_clear()
    yield
    storage_refs.configured_mounts.cache_clear()


def _item(*hrefs: str) -> Item:
    item = Item("echam-main", None, None, datetime(2000, 1, 1, tzinfo=timezone.utc), {})
    for index, href in enumerate(hrefs):
        item.add_asset(f"A{index}", Asset(href=href, roles=["data"]))
    return item


def test_extension_is_registered_with_the_upstream_url():
    assert STORAGE_URL == "https://stac-extensions.github.io/storage/v2.0.0/schema.json"


@pytest.mark.parametrize(
    "href, expected",
    [
        ("file:///isibhv/projects/x/a.nc", "/isibhv"),
        ("file:///albedo/work/user/a.nc", "/albedo"),
        ("file:///isibhv", "/isibhv"),
        ("file:///a%20b/c.nc", "/a b"),
        ("file:///", None),
        ("sftp://albedo0.dmawi.de/albedo/a.nc", None),
        ("https://example.org/a.nc", None),
        ("/isibhv/projects/x/a.nc", None),
    ],
)
def test_the_reference_is_the_first_path_segment_of_a_file_href(href, expected):
    assert storage_ref(href, {}) == expected


def test_the_longest_configured_mount_point_that_contains_the_path_wins():
    mounts = {"/albedo": StorageMount(), "/albedo/scratch": StorageMount(tier="scratch")}
    assert storage_ref("file:///albedo/scratch/user/a.nc", mounts) == "/albedo/scratch"
    assert storage_ref("file:///albedo/work/user/a.nc", mounts) == "/albedo"
    assert storage_ref("file:///albedo/scratchy/a.nc", mounts) == "/albedo"


def test_an_unconfigured_mount_is_online_posix_without_a_region():
    assert scheme_of("/isibhv", {}) == {
        "type": "posix",
        "platform": "file:///isibhv",
        "tier": "online",
    }


def test_a_configured_mount_replaces_the_defaults():
    scheme = scheme_of("/hs", {"/hs": HSM})
    assert scheme == {"type": "HSM", "platform": "scoutfs://hsm.dmawi.de", "tier": "offline"}


def test_region_and_an_empty_tier_are_written_only_when_given():
    mount = StorageMount(region="bremerhaven", tier=None)
    assert scheme_of("/isibhv", {"/isibhv": mount}) == {
        "type": "posix",
        "platform": "file:///isibhv",
        "region": "bremerhaven",
    }


def test_apply_storage_sets_refs_on_assets_and_schemes_on_the_item():
    item = _item("file:///isibhv/a.nc", "file:///albedo/b.nc", "file:///isibhv/c.nc")
    apply_storage(item, {"/isibhv": StorageMount(region="bremerhaven")})

    refs = {key: asset.extra_fields["storage:refs"] for key, asset in item.assets.items()}
    assert refs == {"A0": ["/isibhv"], "A1": ["/albedo"], "A2": ["/isibhv"]}
    schemes = item.properties["storage:schemes"]
    assert set(schemes) == {"/isibhv", "/albedo"}
    assert schemes["/isibhv"]["region"] == "bremerhaven"
    assert "region" not in schemes["/albedo"]
    assert STORAGE_URL in item.stac_extensions


def test_apply_storage_twice_changes_nothing():
    item = _item("file:///isibhv/a.nc")
    apply_storage(item, {})
    first = item.to_dict()
    apply_storage(item, {})
    assert item.to_dict() == first
    assert item.stac_extensions.count(STORAGE_URL) == 1


def test_references_and_schemes_that_are_there_stay():
    item = _item("file:///isibhv/a.nc")
    item.assets["A0"].extra_fields["storage:refs"] = ["/hs"]
    item.properties["storage:schemes"] = {"/hs": scheme_of("/hs", {"/hs": HSM})}
    apply_storage(item, {})

    assert item.assets["A0"].extra_fields["storage:refs"] == ["/isibhv", "/hs"]
    assert set(item.properties["storage:schemes"]) == {"/hs", "/isibhv"}
    assert item.properties["storage:schemes"]["/hs"]["type"] == "HSM"


def test_an_item_without_a_file_asset_is_not_changed():
    item = _item("https://example.org/a.nc", "sftp://host/albedo/b.nc")
    before = item.to_dict()
    apply_storage(item, {})
    assert item.to_dict() == before


def test_make_item_records_the_storage(temp_nc):
    item = make_item(
        temp_nc,
        make_file_metadata(),
        make_exp_metadata(),
        storage_mounts={},
    )
    (asset,) = item.assets.values()
    ref = f"/{temp_nc.parts[1]}"
    assert asset.extra_fields["storage:refs"] == [ref]
    assert item.properties["storage:schemes"][ref]["tier"] == "online"
    assert STORAGE_URL in item.stac_extensions


def test_make_item_uses_the_configured_mounts_by_default(temp_nc, monkeypatch):
    ref = f"/{temp_nc.parts[1]}"
    monkeypatch.setenv(
        "ESM_CATALOG_STORAGE_MOUNTS",
        '{"%s": {"type": "posix", "tier": "scratch", "region": "somewhere"}}' % ref,
    )
    storage_refs.configured_mounts.cache_clear()
    item = make_item(temp_nc, make_file_metadata(), make_exp_metadata())
    scheme = item.properties["storage:schemes"][ref]
    assert scheme["tier"] == "scratch"
    assert scheme["region"] == "somewhere"


def test_the_setting_rejects_an_unknown_key():
    with pytest.raises(ValueError):
        Settings(storage_mounts={"/hs": {"kind": "tape"}})


def test_the_setting_defaults_to_no_mounts():
    assert Settings().storage_mounts == {}


def test_merge_schemes_is_a_union_and_the_first_source_wins():
    first = {"/isibhv": {"type": "posix", "platform": "file:///isibhv", "tier": "online"}}
    second = {
        "/isibhv": {"type": "posix", "platform": "other", "tier": "x"},
        "/hs": {"type": "HSM", "platform": "scoutfs://h"},
    }
    merged = merge_schemes(None, first, second)
    assert set(merged) == {"/isibhv", "/hs"}
    assert merged["/isibhv"]["platform"] == "file:///isibhv"
    assert merge_schemes(None, None) == {}


def _row(item_id, asset_key, href, schemes=None):
    properties = {"start_datetime": "2020-01-01T00:00:00Z", "end_datetime": "2020-01-01T00:00:00Z"}
    if schemes is not None:
        properties["storage:schemes"] = schemes
    return {
        "type": "Feature",
        "id": item_id,
        "collection": "c",
        "properties": properties,
        "assets": {asset_key: {"href": href}},
    }


def test_merge_item_unions_the_schemes_of_a_file_on_another_mount():
    posix = {"type": "posix", "platform": "file:///isibhv", "tier": "online"}
    other = {"type": "posix", "platform": "file:///albedo", "tier": "online"}
    existing = _row("echam-main", "a", "file:///isibhv/a.nc", {"/isibhv": posix})
    incoming = [_row("echam-main", "b", "file:///albedo/b.nc", {"/albedo": other})]

    merged = pushmod.merge_item(existing, incoming)

    assert set(merged["properties"]["storage:schemes"]) == {"/isibhv", "/albedo"}
    assert STORAGE_URL in merged["stac_extensions"]


def test_merge_item_adds_the_extension_to_an_item_that_was_pushed_without_it():
    existing = _row("echam-main", "a", "file:///isibhv/a.nc")
    existing["stac_extensions"] = ["https://stac-extensions.github.io/file/v2.1.0/schema.json"]
    scheme = {"type": "posix", "platform": "file:///isibhv", "tier": "online"}
    incoming = [_row("echam-main", "b", "file:///isibhv/b.nc", {"/isibhv": scheme})]

    merged = pushmod.merge_item(existing, incoming)

    assert merged["stac_extensions"].count(STORAGE_URL) == 1
    assert len(merged["stac_extensions"]) == 2
    assert merged["properties"]["storage:schemes"] == {"/isibhv": scheme}


def test_merge_item_survives_a_row_whose_schemes_are_null():
    # A shard row has a null for every property that only other rows carry.
    scheme = {"type": "posix", "platform": "file:///isibhv", "tier": "online"}
    existing = _row("echam-main", "a", "file:///isibhv/a.nc", {"/isibhv": scheme})
    incoming = [_row("echam-main", "b", "file:///isibhv/b.nc")]
    incoming[0]["properties"]["storage:schemes"] = None

    merged = pushmod.merge_item(existing, incoming)

    assert merged["properties"]["storage:schemes"] == {"/isibhv": scheme}


def test_merge_item_leaves_an_item_without_schemes_alone():
    existing = _row("echam-main", "a", "https://example.org/a.nc")
    incoming = [_row("echam-main", "b", "https://example.org/b.nc")]

    merged = pushmod.merge_item(existing, incoming)

    assert "storage:schemes" not in merged["properties"]
    assert "stac_extensions" not in merged
