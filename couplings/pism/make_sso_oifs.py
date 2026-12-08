#!/usr/bin/env python
"""Build the OIFS subgrid orography (sdor, isor, anor, slor) from PISM's surface.

make_usurf_oifs.py hands OIFS PISM's surface as the grid-scale orography; the
gravity-wave drag also reads four subgrid fields, which would otherwise stay
the initial ICMGG's modern Antarctica. This script recomputes them every leg
and writes them next to usurf_oifs as sdor_oifs, isor_oifs, anor_oifs and
slor_oifs, which suorog reads where usurf_oifs > 0.

That region is the whole PISM domain, open ocean included, because
make_usurf_oifs floors usurf_oifs at EPS (0.01 m) wherever PISM covers a cell.
The PISM-based values are written only at OIFS land cells (lsm > 0.5) on which
PISM has a surface above MIN_SURFACE; every other cell gets the ICMGG's own
values. Without this, open ocean got anor 0, cells that OIFS calls ocean but
PISM ice got drag, and land PISM puts at sea level lost its relief.

The computation is ocp-tool's Lott and Miller (compute_sso in
ocp_tool/subgrid_oro_lott_miller.py). PISM's 8 km grid cannot supply the
5 km to grid-length band alone, so the fine orography stays a 1 arc-minute
DEM (ETOPO1 Ice) and PISM enters through projected_surface_delta as the
change it has made at its own resolution:

    D = max(usurf_PISM, 0) - (DEM clipped at 0, averaged onto PISM cells)
    h = DEM + bilinear(D)

D is zero outside the PISM domain and wherever PISM matches the DEM. The
sub-8 km texture stays the modern ice surface's, too smooth where the ice
retreats from rough bedrock. This script supplies only the PISM specifics:
its surface, its CRS and the flip of its y axis.

The PISM grid can be Antarctic (EPSG:3031 with y negated, see pism_lonlat in
make_usurf_oifs) or Greenland's (polar stereographic, lat_0 90, lat_ts 70,
lon_0 -45, y as written). The geometry file's own lon/lat decide which: the
hemisphere picks the projection, and the y orientation is the one that
reproduces lon/lat. A file without lon/lat is taken to be Antarctic, as before.

Usage:
  make_sso_oifs.py <latest_ice_geometry.nc> <ICMGG*INIT> <out_pism2ece.nc> \\
                   <fine DEM> [<ocp-tool checkout>]

Without a checkout, or with an empty one, ocp-tool is imported from the
python that runs this script.

<out_pism2ece.nc> must already carry usurf_oifs (make_usurf_oifs.py runs first);
OIFS applies these fields where usurf_oifs > 0.
"""

import os
import sys
import time

import numpy as np
import netCDF4 as nc

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from make_usurf_oifs import (  # noqa: E402
    LONLAT_CRS, PISM_CRS, pism_lonlat, read_pism_surface,
)

# (variable written, key in compute_sso's result, units, long name, ICMGG paramId)
FIELDS = (
    ("sdor_oifs", "sdor", "m", "standard deviation of subgrid orography", 160),
    ("isor_oifs", "isor", "1", "anisotropy of subgrid orography", 161),
    ("anor_oifs", "anor", "radians", "angle of subgrid orography", 162),
    ("slor_oifs", "slor", "1", "slope of subgrid orography", 163),
)

# PISM's surface (m) above which an OIFS land cell takes the PISM-based
# values. Well above make_usurf_oifs's EPS floor, well below any real ice.
MIN_SURFACE = 1.0


# Greenland's PISM grid (piGrSIA5 and the like): EPSG:3413's projection.
PISM_CRS_NORTH = ("+proj=stere +lat_0=90 +lat_ts=70 +lon_0=-45 +k=1 +x_0=0 "
                  "+y_0=0 +ellps=WGS84 +units=m +no_defs")
# Largest lon/lat mismatch (degrees) accepted when checking a projection
# against the geometry file's own lon/lat.
CRS_TOLERANCE = 0.01


def pism_grid_crs(geom_path, x, y):
    """(CRS, y sign, northern) of the PISM grid in geom_path.

    y sign -1 means PISM writes y in the opposite sense to the CRS (Antarctica,
    see pism_lonlat). Checked against the file's lon/lat; without them the grid
    is taken to be Antarctic.
    """
    from pyproj import Transformer

    with nc.Dataset(geom_path) as ds:
        if "lon" not in ds.variables or "lat" not in ds.variables:
            return PISM_CRS, -1.0, False
        lon = np.asarray(ds["lon"][:], dtype=float)
        lat = np.asarray(ds["lat"][:], dtype=float)
    lon, lat = lon.reshape(lon.shape[-2:]), lat.reshape(lat.shape[-2:])
    northern = bool(np.nanmean(lat) > 0.0)
    crs = PISM_CRS_NORTH if northern else PISM_CRS
    to_lonlat = Transformer.from_crs(crs, LONLAT_CRS, always_xy=True)
    away_from_pole = np.abs(lat) < 89.9
    errors = {}
    for sign in (-1.0, 1.0):
        lo, la = to_lonlat.transform(*np.meshgrid(x, sign * np.asarray(y)))
        dlon = np.abs((lo - lon + 180.0) % 360.0 - 180.0)[away_from_pole]
        errors[sign] = max(float(np.nanmax(np.abs(la - lat))),
                           float(np.nanmax(dlon)) if dlon.size else 0.0)
    sign = min(errors, key=errors.get)
    if errors[sign] > CRS_TOLERANCE:
        raise SystemExit(f"make_sso_oifs: {os.path.basename(geom_path)}: neither y "
                         f"orientation of {crs} reproduces the file's lon/lat "
                         f"(off by {errors[-1.0]:.3g} and {errors[1.0]:.3g} degrees)")
    return crs, sign, northern


def pism_xy(crs=PISM_CRS, y_sign=-1.0):
    """lon, lat -> PISM's own (x, y); by default EPSG:3031 with y negated."""
    from pyproj import Transformer

    to_pism = Transformer.from_crs(LONLAT_CRS, crs, always_xy=True)

    def transform(lon, lat):
        X, Y = to_pism.transform(lon, lat)
        return X, y_sign * Y

    return transform


def main():
    if len(sys.argv) < 5:
        raise SystemExit(__doc__)
    geom_path, icmgg_path, out_path, dem_path = sys.argv[1:5]
    ocp_tool_dir = sys.argv[5] if len(sys.argv) > 5 else ""
    t0 = time.time()

    if ocp_tool_dir:
        sys.path.insert(0, ocp_tool_dir)
    try:
        from ocp_tool.paleo_input import read_grib_field
        from ocp_tool.subgrid_oro_lott_miller import (
            FineOrography, compute_sso, projected_surface_delta, read_target_grid,
        )
    except ImportError as err:
        raise SystemExit(f"make_sso_oifs: cannot import ocp-tool from "
                         f"{ocp_tool_dir or sys.executable}: {err}")

    if not os.path.exists(out_path):
        raise SystemExit(f"make_sso_oifs: {out_path} missing; make_usurf_oifs "
                         "has to run first, its footprint is the one applied")
    with nc.Dataset(out_path) as ds:
        if "usurf_oifs" not in ds.variables:
            raise SystemExit(f"make_sso_oifs: {out_path} has no usurf_oifs")
        usurf_oifs = np.asarray(ds["usurf_oifs"][:], dtype=float).ravel()
    footprint = usurf_oifs > 0.0

    grid = read_target_grid(icmgg_path)
    if footprint.size != grid.size:
        raise SystemExit(f"make_sso_oifs: usurf_oifs has {footprint.size} points, "
                         f"{os.path.basename(icmgg_path)} has {grid.size}")
    lsm = read_grib_field(icmgg_path, 172)[0]
    if lsm is None:
        raise SystemExit(f"make_sso_oifs: no land-sea mask (172) in {icmgg_path}")
    # The ICMGG's own fields, written wherever the PISM-based ones do not apply.
    stock = {}
    for _, key, _, _, param in FIELDS:
        stock[key] = read_grib_field(icmgg_path, param)[0]
        if stock[key] is None:
            raise SystemExit(f"make_sso_oifs: no paramId {param} ({key}) in {icmgg_path}")
    use = footprint & (lsm > 0.5) & (usurf_oifs > MIN_SURFACE)

    usurf, x, y, how = read_pism_surface(geom_path)
    print(f"make_sso_oifs: PISM surface from {how}, DEM {dem_path}")
    fine = FineOrography(dem_path)
    crs, y_sign, northern = pism_grid_crs(geom_path, x, y)
    if northern:
        # ocp-tool reads the DEM from the South Pole up to lat_max + 0.5, so a
        # northern grid needs all of it: slower, same result.
        lat_max = 90.0
        print(f"  northern PISM grid ({crs}, y {'negated' if y_sign < 0 else 'as written'})")
    else:
        _, lat_p = pism_lonlat(x, y)
        lat_max = float(np.nanmax(lat_p))
    delta = projected_surface_delta(x, y, usurf, fine, pism_xy(crs, y_sign),
                                    lat_max, verbose=True)
    sso = compute_sso(fine, grid, delta=delta, land_fraction=lsm, verbose=True)

    # What the run had before, for the log: the same cells in the ICMGG.
    print(f"  OIFS cells in the PISM footprint: {int(footprint.sum())}, of which "
          f"{int(use.sum())} land cells with PISM's surface above {MIN_SURFACE:g} m "
          f"take the PISM-based values; the other {int((footprint & ~use).sum())} "
          "keep the ICMGG's")
    if use.any():
        for name, key, _, _, _ in FIELDS:
            new, old = sso[key][use], stock[key][use]
            print(f"  {name}: mean {new.mean():.4g} (ICMGG {old.mean():.4g}), "
                  f"range [{new.min():.4g}, {new.max():.4g}]")

    with nc.Dataset(out_path, "a") as tgt:
        for name, key, units, long_name, _ in FIELDS:
            values = np.where(use, sso[key], stock[key])
            v = (tgt[name] if name in tgt.variables
                 else tgt.createVariable(name, "f8", ("ny", "nx")))
            v.units = units
            v.long_name = (f"{long_name}, OIFS GP order, applied where usurf_oifs > 0; "
                           f"PISM-based at land cells with usurf_oifs > {MIN_SURFACE:g} m, "
                           "the ICMGG's elsewhere")
            v[:] = values.reshape(1, -1)
    print(f"make_sso_oifs: wrote {', '.join(f[0] for f in FIELDS)} to "
          f"{os.path.basename(out_path)} in {time.time() - t0:.0f} s")


if __name__ == "__main__":
    main()
