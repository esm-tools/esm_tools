"""Shared domain vocabulary for esm_catalog.

Type aliases, ``TypedDict``\\ s, and lightly-validated pydantic models naming
the shapes that recur across the catalog builders and extensions — data that
only needs a shape and, for ``FileMetadata``/``ScannedVariable``, boundary
validation, not behaviour. Models with methods and cross-field validation
(``ExperimentMetadata``, ``Contact``) live in models.py instead. Each alias
carries an attribute docstring so its meaning surfaces on IDE hover wherever
it is used.
"""

from __future__ import annotations

from datetime import datetime
from typing import Optional

from typing_extensions import TypedDict

from pydantic import BaseModel, ConfigDict

ExperimentId = str
"""An experiment identifier, e.g. 'PI-CTRL'."""

ComponentName = str
"""A model component, e.g. 'echam', 'fesom'."""

VariableName = str
"""A data variable name, e.g. 'tas'."""

License = str
"""A license identifier, e.g. an SPDX id or 'proprietary'."""

ExtensionUrl = str
"""A canonical extension schema URL (the value side of the registry; the name
side is the ``Extension`` StrEnum in registry.py)."""

Href = str
"""A STAC asset href — a file:// or protocol URI."""

BBox = list[float]
"""A bounding box, [west, south, east, north]."""

Geometry = dict
"""A GeoJSON geometry object (forwarded verbatim onto the STAC Item)."""


StorageRef = str
"""A reference to a storage scheme of the item: a mount point such as '/isibhv',
the key of the item's ``storage:schemes``."""

StorageScheme = dict[str, str]
"""One entry of ``storage:schemes``: ``type`` and ``platform`` are required by
the storage extension; ``region`` and ``tier`` are optional."""


class StorageMount(BaseModel):
    """What the catalog says about one mount point, from ``Settings.storage_mounts``.

    Every field is optional. A mount that is not configured is online POSIX,
    with ``file://<mount>`` as its platform and no region.
    """

    model_config = ConfigDict(extra="forbid", frozen=True)

    type: str = "posix"
    tier: Optional[str] = "online"
    region: Optional[str] = None
    platform: Optional[str] = None


class CubeDimension(TypedDict, total=False):
    """One entry in a STAC datacube ``cube:dimensions`` mapping.

    ``type`` is ``"temporal"``/``"spatial"``, ``axis`` names the spatial axis
    (``x``/``y``/``z``), ``extent`` is the ``[min, max]`` span, ``unit`` the
    coordinate's units. Any reader produces this shape, not just NetCDF.
    """

    type: str
    axis: str
    extent: list
    unit: str


CubeDimensions = dict[str, CubeDimension]
"""A STAC datacube Dimensions object, keyed by dimension name."""


class ScannedVariable(BaseModel):
    """One entry in a scanner's ``variables`` list, before datacube mapping.

    Every field is optional; ``name`` identifies the variable, the rest are the
    CF-style attributes a scanner may extract. ``extra="allow"`` lets a scanner
    attach attributes not enumerated here.
    """

    model_config = ConfigDict(extra="allow")

    name: Optional[VariableName] = None
    units: Optional[str] = None
    dimensions: list[str] = []
    description: Optional[str] = None
    long_name: Optional[str] = None
    standard_name: Optional[str] = None


class FileMetadata(BaseModel):
    """The metadata a Reader (e.g. NetCDFReader) produces for one file.

    A scanner fills what it can extract; every field is optional and
    ``extra="allow"`` permits keys not enumerated here. Validated at the scan
    boundary, so a malformed reader output is caught where it is produced.
    ``dimensions`` is a STAC datacube Dimensions object, forwarded verbatim.
    """

    model_config = ConfigDict(extra="allow")

    variable: Optional[str] = None
    variables: list[ScannedVariable] = []
    component: Optional[ComponentName] = None
    stream: Optional[str] = None
    role: str = "data"
    category: Optional[str] = None
    format: Optional[str] = None
    dimensions: CubeDimensions = {}
    datetime_start: Optional[datetime] = None
    datetime_end: Optional[datetime] = None
    datetime_str: Optional[str] = None
    frequency: Optional[str] = None
    geometry: Optional[Geometry] = None
    bbox: Optional[BBox] = None
    # Set by the scan layer (not the Reader) from the sourced OutputFile, once
    # it's known which file this metadata belongs to -- see
    # scan/ingest.py:_read_output_file. checksum is a multihash-prefixed
    # string (the file extension's own format), not a bare hex digest.
    checksum: Optional[str] = None
    size: Optional[int] = None
