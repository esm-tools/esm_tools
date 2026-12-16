"""Build a STAC Item (one asset) for a single output file.

An Item is identified by ``(component, stream)`` -- a growing dataset, not a
file. Many files of the same stream, scanned across many runs, all produce
Items sharing the same id, each carrying exactly one asset for its own file.
Reconciling them into one logical Item with every accumulated asset happens
at push time (see :mod:`esm_catalog.push`), not here -- this module only ever
builds the single-asset view for one file.
"""

from __future__ import annotations

from datetime import datetime, timezone
from pathlib import Path, PurePosixPath
from typing import Mapping, Optional

from pystac import Asset, Item, Link
from upath import UPath

from esm_catalog.models import ExperimentMetadata
from esm_catalog.plugins import get_plugin_manager
from esm_catalog.registry import Extension
from esm_catalog.stac_ext import apply_extension
from esm_catalog.storage_refs import apply_storage
from esm_catalog.types import FileMetadata, Href, StorageMount, StorageRef

ItemId = str
"""A STAC Item id: ``{component}-{stream}``, e.g. 'fesom-restart', 'echam-echam_nc'."""

AssetKey = str
"""A single asset's key within its Item: ``{semantic_name}_{timestamp}`` for a
restart asset (several restart categories share one Item), or just
``{timestamp}`` for a data asset (the stream name already carries the
semantic identity, so only the timestamp disambiguates)."""

FX_FREQUENCY = "fx"
"""The ``properties.frequency`` value marking a time-invariant item (CMIP 'fx');
the scan layer routes these to the mutable fx shard."""


def make_item(
    path: Path | UPath | str,
    file_metadata: FileMetadata,
    exp_metadata: ExperimentMetadata,
    storage_mounts: Optional[Mapping[StorageRef, StorageMount]] = None,
) -> Item:
    """Construct a STAC Item for a single output file.

    Parameters
    ----------
    path : Path or UPath or str
        Path to the source file (local Path, UPath, or URI string).
    file_metadata : FileMetadata
        The file's scanned metadata (a Reader's output, e.g. NetCdfReader).
    exp_metadata : ExperimentMetadata
        Experiment identity and pre-scanned config (experiment_id, namelists,
        paleo config). Contacts are set on the Collection.
    storage_mounts : mapping, optional
        The mounts of ``Settings.storage_mounts``, by mount point; the default
        is the configured ones. They decide the ``storage:schemes`` of the item
        (see :mod:`esm_catalog.storage_refs`).

    Returns
    -------
    pystac.Item
        A STAC Item for the file, with every registered item-contract
        extension (see :mod:`esm_catalog.plugins`) applied where its metadata
        warrants it. A time-invariant (fx) file, one with no per-file
        datetime, is placed across the experiment's run span and marked
        ``frequency == "fx"``.

    Raises
    ------
    ValueError
        If the file has no per-file datetime and the experiment has no run span
        (``run_start``/``run_end``) to place it across.
    """
    if isinstance(path, str):
        path = UPath(path if "://" in path else Path(path).resolve())

    dt_start, dt_end, item_datetime, is_fx = _build_datetime(
        file_metadata, exp_metadata
    )
    # A time-varying file stamps its asset key from its own datetime; a
    # time-invariant (fx) file has none, so it borrows the experiment run
    # span's start (dt_start, set to run_start by _build_datetime).
    id_stamp = file_metadata.datetime_str or dt_start.strftime("%Y%m")
    stream = file_metadata.stream or file_metadata.variable or "unknown"
    item_id = _build_id(file_metadata.component or "unknown", stream)
    asset_key = _build_asset_key(id_stamp, file_metadata.category)

    properties = _build_properties(file_metadata, exp_metadata)
    if is_fx:
        properties["frequency"] = FX_FREQUENCY

    item = Item(
        id=item_id,
        geometry=file_metadata.geometry,
        bbox=file_metadata.bbox,
        datetime=item_datetime,
        properties=properties,
        start_datetime=dt_start,
        end_datetime=dt_end,
        assets={asset_key: _build_asset(path, file_metadata)},
        collection=exp_metadata.collection_id,
    )

    item.add_link(
        Link(
            rel="collection",
            target=f"#{exp_metadata.collection_id}",
            media_type="application/json",
        )
    )

    if file_metadata.checksum or file_metadata.size is not None:
        apply_extension(item, Extension.file, validate=False)

    apply_storage(item, storage_mounts)

    # hints: a free-form payload an extension can use to share values across
    # its own calls (see esm_catalog.namelist/paleo, which memoize their own
    # per-experiment properties internally rather than through this dict) --
    # nothing populates it centrally, so it's empty by default.
    get_plugin_manager().hook.apply_to_item(
        item=item, file_metadata=file_metadata, exp_metadata=exp_metadata, hints={}
    )

    return item


def _build_id(component: str, stream: str) -> ItemId:
    """Build the Item id for a ``(component, stream)`` -- a growing dataset,
    not a file. Every file of this stream, from every scan of this
    experiment, produces an Item sharing this same id (see the module
    docstring for how those get reconciled at push time).
    """
    return f"{component}-{stream}"


def _build_asset_key(timestamp: str, category: Optional[str]) -> str:
    """Build this file's asset key within its Item.

    A restart file's stream ('restart') covers several categories
    (oce_restart, ice_restart, ...) in one Item, so the category prefixes the
    key to keep them distinct; a data file's stream already carries the
    semantic identity, so the timestamp alone is enough.
    """
    return f"{category}_{timestamp}" if category else timestamp


def _build_properties(
    file_metadata: FileMetadata, exp_metadata: ExperimentMetadata
) -> dict:
    """Assemble the STAC item properties from file metadata and experiment.

    Parameters
    ----------
    file_metadata : FileMetadata
        The file's scanned metadata.
    exp_metadata : ExperimentMetadata
        The owning experiment, source of the ``experiment`` property.

    Returns
    -------
    dict
        The STAC item properties. A ``variables`` list is added only when the
        file holds more than one named data variable.
    """

    properties: dict = {
        "variable": file_metadata.variable or "unknown",
        "experiment": exp_metadata.experiment_id,
        "component": file_metadata.component or "unknown",
        "stream": file_metadata.stream or "unknown",
        "format": file_metadata.format or "unknown",
    }
    if file_metadata.frequency:
        properties["frequency"] = file_metadata.frequency

    variable_names = [
        variable.name
        for variable in file_metadata.variables
        if variable.name and variable.name != "unknown"
    ]
    if len(variable_names) > 1:
        properties["variables"] = variable_names

    return properties


def _build_datetime(
    file_metadata: FileMetadata,
    exp_metadata: ExperimentMetadata,
) -> tuple[Optional[datetime], Optional[datetime], Optional[datetime], bool]:
    """Parse and normalise the datetime fields for the item.

    Naive datetimes are assumed UTC and made timezone-aware.

    A time-varying file carries a per-file ``datetime_start``; it keeps that
    time (single instant, or an interval when ``datetime_end`` differs). A
    time-invariant (fx) file has no ``datetime_start``: STAC forbids a truly
    timeless Item, so it is placed across the experiment's run span
    (``run_start``/``run_end``) with a null instant, and flagged as fx.

    Parameters
    ----------
    file_metadata : FileMetadata
        The file's scanned metadata.
    exp_metadata : ExperimentMetadata
        The owning experiment; its ``run_start``/``run_end`` provide the span
        for a time-invariant file.

    Returns
    -------
    tuple of (datetime or None, datetime or None, datetime or None, bool)
        ``(dt_start, dt_end, item_datetime, is_fx)``. For a time-varying file,
        ``item_datetime`` is set only for a single instant (start == end, or no
        end) and ``is_fx`` is False. For an fx file, ``dt_start``/``dt_end`` are
        the run span, ``item_datetime`` is None, and ``is_fx`` is True.

    Raises
    ------
    ValueError
        If the file has no per-file datetime and the experiment has no run span.
    """
    dt_start = _as_utc(file_metadata.datetime_start)
    dt_end = _as_utc(file_metadata.datetime_end)

    if dt_start is None:
        run_start = _as_utc(exp_metadata.run_start)
        run_end = _as_utc(exp_metadata.run_end)
        if run_start is None or run_end is None:
            raise ValueError(
                "cannot place a time-invariant item: experiment has no "
                "run_start/run_end"
            )
        return run_start, run_end, None, True

    single = dt_end is None or dt_start == dt_end
    return dt_start, dt_end, (dt_start if single else None), False


def _as_utc(value: Optional[datetime]) -> Optional[datetime]:
    """Return *value* as a UTC-aware datetime, assuming UTC when it is naive."""
    if value is not None and value.tzinfo is None:
        return value.replace(tzinfo=timezone.utc)
    return value


def _build_asset(path: Path | UPath, file_metadata: FileMetadata) -> Asset:
    """Build this file's asset.

    Parameters
    ----------
    path : Path or UPath
        The source file path, used for the asset href and title.
    file_metadata : FileMetadata
        The file's scanned metadata; its ``format`` selects the media type,
        its ``role`` ('data' or 'restart') becomes the asset's STAC role,
        its ``checksum``/``size`` (if set) become the ``file:`` extension
        fields.

    Returns
    -------
    pystac.Asset
        The file's asset.
    """
    file_format = file_metadata.format or ""
    # ECHAM (and other ESM-Tools models) write GRIB1, not GRIB2 -- the
    # generic media type is correct where the edition-specific ones aren't.
    media_type = "application/grib" if file_format == "grib" else "application/x-netcdf"
    extra_fields = {}
    if file_metadata.checksum:
        extra_fields["file:checksum"] = file_metadata.checksum
    if file_metadata.size is not None:
        extra_fields["file:size"] = file_metadata.size
    return Asset(
        href=_to_href(path),
        media_type=media_type,
        title=PurePosixPath(str(path)).name,
        roles=[file_metadata.role],
        extra_fields=extra_fields or None,
    )


def _to_href(path: Path | UPath) -> Href:
    """Convert a path to a STAC-compatible href (file:// or protocol URI).

    Parameters
    ----------
    path : Path or UPath
        The source file path.

    Returns
    -------
    Href
        A ``file://`` URI for local paths, or a protocol URI (with host where
        the storage options provide one) for remote paths.

    Raises
    ------
    ValueError
        If a host-based remote path carries no host in its storage options, so
        no valid URI can be constructed.
    """
    if hasattr(path, "protocol") and path.protocol and path.protocol != "file":
        protocol = path.protocol
        # UPath 0.3.x omits the host from str(path) for host-based protocols (ssh, sftp).
        # For bucket-based protocols (s3, gcs), str() is correct and storage_options has no host.
        host = getattr(path, "storage_options", {}).get("host", "")
        if host:
            return f"{protocol}://{host}{path.path}"
        uri = str(path)
        if uri.startswith(f"{protocol}:///"):
            raise ValueError(
                f"Cannot construct a valid URI for {path!r}: "
                f"'{protocol}' path has no host in storage_options."
            )
        return uri
    # Local path: as_uri() rejects relative paths, so resolve to absolute first.
    if not path.is_absolute():
        path = Path(path).resolve()
    return path.as_uri()
