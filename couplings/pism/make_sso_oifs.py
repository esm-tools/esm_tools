#!/usr/bin/env python
"""Build the OIFS subgrid orography (sdor, isor, anor, slor) from PISM's surface.

make_usurf_oifs.py hands OIFS PISM's surface as the grid-scale orography. The
gravity-wave drag also reads four subgrid fields, which describe the
orography between about 5 km and the OIFS grid length, and without this they
stay whatever the initial ICMGG had: modern Antarctica, whatever PISM does.
This script recomputes them every leg and writes them next to usurf_oifs, as
sdor_oifs, isor_oifs, anor_oifs and slor_oifs. suorog reads them where
usurf_oifs > 0 and callpar puts them into the surface buffer.

That region is the whole PISM domain, open ocean included: make_usurf_oifs
floors usurf_oifs at EPS (0.01 m) wherever PISM covers a cell. The PISM-based
values are therefore written only where they mean something, at OIFS land
cells (lsm > 0.5) on which PISM has a surface above sea level
(usurf_oifs > MIN_SURFACE). Every other cell gets the ICMGG's own values, so
OIFS overwrites them with what it already had. Without this, open ocean got
anor 0 instead of the ICMGG's value, cells that OIFS calls ocean but PISM
ice got drag, and land that PISM puts at sea level (the tip of the Antarctic
Peninsula) lost its relief to the anomaly method.

The statistics are ocp-tool's Lott and Miller computation
(ocp_tool/subgrid_oro_lott_miller.py, validated against ECMWF's
climate.v020), not a second implementation. PISM's 8 km grid cannot supply
them on its own: most of the band they describe is finer than PISM. So the
fine orography stays a 1 arc-minute DEM (ETOPO1 Ice) and PISM enters only as
the change it has made at its own resolution:

    D     = max(usurf_PISM, 0) - (DEM clipped at 0, averaged onto PISM cells)
    h     = DEM + bilinear(D)

The DEM keeps the texture PISM does not resolve; everything PISM resolves is
PISM's. Where PISM's surface matches the DEM, D is zero and the fields come out
as for the modern DEM. Outside the PISM domain D is zero, and at the domain
edge, which lies in the ocean, both terms are zero, so there is no seam.

The DEM's sub-8 km texture is the modern ice surface's. Where the ice retreats
and leaves rough bedrock, that texture is too smooth; the 8 km and coarser
part of the new relief is still PISM's.

Usage:
  make_sso_oifs.py <latest_ice_geometry.nc> <ICMGG*INIT> <out_pism2ece.nc> \\
                   <fine DEM> <ocp-tool checkout>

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


def icmgg_field(icmgg_path, param):
    """One gridpoint field from the ICMGG, by paramId."""
    import eccodes as ec

    with open(icmgg_path, "rb") as f:
        while True:
            gid = ec.codes_grib_new_from_file(f)
            if gid is None:
                return None
            try:
                if ec.codes_get(gid, "paramId") == param:
                    return np.asarray(ec.codes_get_values(gid), dtype=float)
            finally:
                ec.codes_release(gid)


def pism_delta(usurf, x, y, fine, prefilter_arcmin=3.0):
    """compute_sso delta that replaces the DEM's large scales by PISM's.

    The reference is the DEM as compute_sso sees it, clipped at sea level and
    block-averaged to the same prefilter, then averaged onto PISM cells. Both
    sides of D are therefore surfaces at PISM's resolution, and the bilinear
    D added back carries no structure finer than PISM's grid.
    """
    from pyproj import Transformer
    from scipy.interpolate import RegularGridInterpolator

    to_pism = Transformer.from_crs(LONLAT_CRS, PISM_CRS, always_xy=True)
    _, lat_p = pism_lonlat(x, y)
    lat_hi = float(np.nanmax(lat_p)) + 0.5

    # The DEM rows the PISM domain reaches, prefiltered as compute_sso does.
    ds, flat, flon = fine.open()
    try:
        src_arcmin = 360.0 * 60.0 / len(flon)
        blk = max(int(round(prefilter_arcmin / src_arcmin)), 1)
        ny2 = (len(flat) // blk) * blk
        nx2 = (len(flon) // blk) * blk
        nrow = int(np.searchsorted(flat[:ny2], lat_hi))
        nrow = min(((nrow + blk - 1) // blk) * blk, ny2)
        h = np.asarray(ds[fine.variable][:nrow, :nx2], dtype=np.float32)
    finally:
        ds.close()
    h = np.maximum(h, 0.0)
    h = h.reshape(nrow // blk, blk, nx2 // blk, blk).mean(axis=(1, 3))
    blat = flat[:nrow].reshape(-1, blk).mean(axis=1)
    blon = flon[:nx2].reshape(-1, blk).mean(axis=1)

    # Each DEM point into the PISM cell holding it. PISM's own y is the
    # negative of the projected coordinate (see pism_lonlat).
    LON, LAT = np.meshgrid(blon, blat)
    X, Yc = to_pism.transform(LON, LAT)
    dx, dy = x[1] - x[0], y[1] - y[0]
    i = np.rint((X - x[0]) / dx).astype(np.int64)
    j = np.rint((-Yc - y[0]) / dy).astype(np.int64)
    inside = (i >= 0) & (i < x.size) & (j >= 0) & (j < y.size)
    cell = j[inside] * x.size + i[inside]
    count = np.bincount(cell, minlength=x.size * y.size).reshape(y.size, x.size)
    total = np.bincount(cell, weights=h[inside].astype(np.float64),
                        minlength=x.size * y.size).reshape(y.size, x.size)

    surface = np.maximum(np.where(np.isfinite(usurf), usurf, 0.0), 0.0)
    D = np.where(count > 0, surface - total / np.maximum(count, 1), 0.0)
    print(f"  PISM minus DEM at PISM resolution: mean {D[count > 0].mean():.1f} m, "
          f"RMS {np.sqrt((D[count > 0] ** 2).mean()):.1f} m, "
          f"range [{D.min():.0f}, {D.max():.0f}] m, over {int((count > 0).sum())} cells")

    # Ascending axes for the interpolator.
    ox, oy = np.argsort(x), np.argsort(y)
    interp = RegularGridInterpolator((y[oy], x[ox]), D[np.ix_(oy, ox)],
                                     bounds_error=False, fill_value=0.0)

    def delta(lat, lon):
        out = np.zeros((lat.size, lon.size), dtype=np.float32)
        rows = np.nonzero(lat <= lat_hi)[0]
        if rows.size:
            LONr, LATr = np.meshgrid(lon, lat[rows])
            Xr, Ycr = to_pism.transform(LONr, LATr)
            out[rows] = interp((-Ycr, Xr)).astype(np.float32)
        return out

    return delta


def main():
    if len(sys.argv) < 6:
        raise SystemExit(__doc__)
    geom_path, icmgg_path, out_path, dem_path, ocp_tool_dir = sys.argv[1:6]
    t0 = time.time()

    sys.path.insert(0, ocp_tool_dir)
    try:
        from ocp_tool.subgrid_oro_lott_miller import (
            FineOrography, compute_sso, read_target_grid,
        )
    except ImportError as err:
        raise SystemExit(f"make_sso_oifs: cannot import ocp-tool from "
                         f"{ocp_tool_dir}: {err}")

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
    lsm = icmgg_field(icmgg_path, 172)
    if lsm is None:
        raise SystemExit(f"make_sso_oifs: no land-sea mask (172) in {icmgg_path}")
    # The ICMGG's own fields, written wherever the PISM-based ones do not apply.
    stock = {}
    for _, key, _, _, param in FIELDS:
        stock[key] = icmgg_field(icmgg_path, param)
        if stock[key] is None:
            raise SystemExit(f"make_sso_oifs: no paramId {param} ({key}) in {icmgg_path}")
    use = footprint & (lsm > 0.5) & (usurf_oifs > MIN_SURFACE)

    usurf, x, y, how = read_pism_surface(geom_path)
    print(f"make_sso_oifs: PISM surface from {how}, DEM {dem_path}")
    fine = FineOrography(dem_path)
    delta = pism_delta(usurf, x, y, fine)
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
