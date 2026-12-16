"""Where an asset's file is: the references and schemes of the STAC storage extension.

An asset on a mounted file system gets ``storage:refs``, a list of keys of the item's
``storage:schemes``. The key is a mount point such as ``/isibhv``. By default it is the
first segment of the path and its scheme says the location is online POSIX; mounts that
need more (a tape or HSM mount, a named region) are described in
``Settings.storage_mounts``. A configured mount point may be longer than one segment, and
the longest one that contains the path wins.

The extension fixes only ``type`` and ``platform`` of a scheme. ``tier`` is an addition of
this package, which the extension allows because a scheme accepts further properties.
"""

from __future__ import annotations

from functools import lru_cache
from typing import Mapping, Optional
from urllib.parse import unquote, urlsplit

from pystac import Item

from esm_catalog.registry import Extension
from esm_catalog.stac_ext import apply_extension
from esm_catalog.types import Href, StorageMount, StorageRef, StorageScheme

STORAGE_REFS = "storage:refs"
STORAGE_SCHEMES = "storage:schemes"

DEFAULT_MOUNT = StorageMount()
"""The mount that is assumed for any path that no configured mount contains."""

StorageMounts = Mapping[StorageRef, StorageMount]
"""Configured mounts by mount point, for example ``{"/hs": StorageMount(type="HSM")}``."""


@lru_cache(maxsize=1)
def configured_mounts() -> dict[StorageRef, StorageMount]:
    """The mounts of ``Settings.storage_mounts``, read once.

    Call ``configured_mounts.cache_clear()`` after the configuration has changed.
    """
    from esm_catalog.config import Settings

    return dict(Settings().storage_mounts)


def storage_ref(href: Href, mounts: Optional[StorageMounts] = None) -> Optional[StorageRef]:
    """The reference of a ``file://`` href, or None for any other href.

    Parameters
    ----------
    href : Href
        The asset href.
    mounts : mapping, optional
        Configured mounts; the default is the configured ones.

    Returns
    -------
    StorageRef or None
        The longest configured mount point that contains the path, else the first
        segment of the path (``/isibhv`` for ``file:///isibhv/projects/x.nc``).
    """
    parts = urlsplit(href)
    if parts.scheme != "file":
        return None
    path = unquote(parts.path)
    segments = [segment for segment in path.split("/") if segment]
    if not segments:
        return None
    known = configured_mounts() if mounts is None else mounts
    contained = [
        mount_point
        for mount_point in known
        if path == mount_point or path.startswith(mount_point.rstrip("/") + "/")
    ]
    if contained:
        return max(contained, key=len)
    return f"/{segments[0]}"


def scheme_of(ref: StorageRef, mounts: Optional[StorageMounts] = None) -> StorageScheme:
    """The scheme that a reference stands for.

    Parameters
    ----------
    ref : StorageRef
        A mount point.
    mounts : mapping, optional
        Configured mounts; the default is the configured ones.
    """
    known = configured_mounts() if mounts is None else mounts
    mount = known.get(ref, DEFAULT_MOUNT)
    scheme: StorageScheme = {"type": mount.type, "platform": mount.platform or f"file://{ref}"}
    if mount.tier:
        scheme["tier"] = mount.tier
    if mount.region:
        scheme["region"] = mount.region
    return scheme


def apply_storage(item: Item, mounts: Optional[StorageMounts] = None) -> None:
    """Say where the files of *item* are.

    Every asset with a ``file://`` href gets its reference in ``storage:refs``, and the
    item gets the matching ``storage:schemes`` and the storage extension URL. References
    and schemes that are there already stay, so a second call changes nothing. An item
    without such an asset is not changed.

    Parameters
    ----------
    item : pystac.Item
        The item to update.
    mounts : mapping, optional
        Configured mounts; the default is the configured ones.
    """
    known = configured_mounts() if mounts is None else mounts
    schemes: dict[StorageRef, StorageScheme] = dict(item.properties.get(STORAGE_SCHEMES) or {})
    found = False
    for asset in item.assets.values():
        ref = storage_ref(asset.href, known)
        if ref is None:
            continue
        found = True
        refs = list(asset.extra_fields.get(STORAGE_REFS, []))
        if ref not in refs:
            asset.extra_fields[STORAGE_REFS] = [ref, *refs]
        schemes.setdefault(ref, scheme_of(ref, known))
    if found:
        item.properties[STORAGE_SCHEMES] = schemes
        apply_extension(item, Extension.storage, validate=False)


def merge_schemes(
    *sources: Optional[Mapping[StorageRef, StorageScheme]],
) -> dict[StorageRef, StorageScheme]:
    """The union of several ``storage:schemes`` mappings; the first source wins for a key.

    ``None`` entries are skipped: a row read back from a shard has a null for every
    property that only other rows have.
    """
    merged: dict[StorageRef, StorageScheme] = {}
    for source in sources:
        for ref, scheme in (source or {}).items():
            merged.setdefault(ref, scheme)
    return merged
