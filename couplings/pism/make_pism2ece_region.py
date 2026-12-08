#!/usr/bin/env python3
"""Write a whole {prefix}_pism2ece.nc for an ice sheet without a moving ocean.

The feedback file has two consumers on two grids:

  OIFS suorog      usurf_oifs, plit_oifs   OIFS grid-point order, (ny=1, nx)
  ISM-mapper       plit                    the PISM grid, (time, y, x)

For Antarctica the three come from three writers, because plit_oifs follows
the coastline FESOM's moving cavity regenerates (make_plit_oifs.py, from the
new ICMGG land-sea mask). An ice sheet whose ocean does not move (Greenland:
no cavities on the CORE3 mesh) has no such coastline, so this one writer
builds all three from the PISM geometry alone:

  plit        1 where PISM has land ice (grounded or floating), as
              make_pism2ece_plit.py
  plit_oifs   the fraction of each OIFS cell's PISM footprint covered by
              GROUNDED ice. OIFS switches its land-ice surface physics on where
              it exceeds ECE_LANDICE_THRESH (0.5); floating ice lies on OIFS
              ocean cells, where that physics does not apply.
  usurf_oifs  the PISM surface elevation averaged over the OIFS cell, floored
              at EPS inside the footprint and 0 outside, as make_usurf_oifs.py
              (see there for why the floor)

Only the ice sheet's own region counts (region_mask.py: land not connected to
the domain edge). Land that is (Iceland, Svalbard, Baffin pieces of the
Greenland grid) gets no plit, and an OIFS cell is patched only if it holds
some of the region's land; elsewhere usurf_oifs is 0 and OIFS keeps its own
orography. Inside a patched cell the mean is over all its PISM cells, ocean
included, as make_usurf_oifs.py does.

Cells are assigned to OIFS cells from the file's own lat/lon, so no
projection and no axis orientation is assumed (make_usurf_oifs.py has to flip
the antarct_cr y axis; nothing here does). At 5 km into ~100 km cells that is
an area mean to within the boundary sliver.

Input is PISM's geometry extract (latest_ice_geometry*.nc: lat, lon, mask,
usurf) or a PISM state (lat, lon, thk, topg), for the chunk-1 file.

Usage:
  make_pism2ece_region.py <geometry.nc> <ICMGG*INIT> <out_pism2ece.nc> [n_records]
"""
import os
import sys

import numpy as np
import netCDF4 as nc

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from region_mask import region  # noqa: E402

EPS = 0.01          # m, as make_usurf_oifs.py
THK_MIN = 1.0       # m, as make_pism2ece_plit.py
RHO_ICE = 910.0     # PISM defaults
RHO_SEAWATER = 1028.0
GROUNDED, FLOATING = 2, 3   # PISM mask values


def oifs_grid(icmgg_path):
    """(points per row, row latitude, first index of each row, total points)."""
    import eccodes as ec

    with open(icmgg_path, "rb") as f:
        while True:
            gid = ec.codes_grib_new_from_file(f)
            if gid is None:
                break
            try:
                if ec.codes_get(gid, "gridType") != "reduced_gg":
                    continue
                pl = np.asarray(ec.codes_get_array(gid, "pl"), dtype=np.int64)
                lat = np.asarray(ec.codes_get_array(gid, "latitudes"), float)
            finally:
                ec.codes_release(gid)
            start = np.concatenate([[0], np.cumsum(pl)[:-1]])
            return pl, lat[start], start, int(pl.sum())
    raise SystemExit(f"make_pism2ece_region: no reduced Gaussian message in {icmgg_path}")


def read_geometry(path):
    """lat, lon, surface elevation, land-ice mask, grounded-ice mask, land."""
    with nc.Dataset(path) as ds:
        def last(name):
            v = np.ma.filled(np.asarray(ds[name][:], dtype=np.float64), np.nan)
            return v[-1] if v.ndim == 3 else v

        lat, lon = last("lat"), last("lon")
        if "mask" in ds.variables:
            mask = last("mask")
            ice = np.isin(mask, (GROUNDED, FLOATING))
            grounded = mask == GROUNDED
            if "usurf" not in ds.variables:
                raise SystemExit(f"make_pism2ece_region: {path} has mask but no usurf")
            usurf = last("usurf")
            land = np.isfinite(mask) & (mask <= FLOATING)
            how = "mask and usurf"
        elif "thk" in ds.variables and "topg" in ds.variables:
            thk, topg = last("thk"), last("topg")
            floating = RHO_ICE * thk < RHO_SEAWATER * np.maximum(-topg, 0.0)
            ice = thk > THK_MIN
            grounded = ice & ~floating
            usurf = np.where(floating, thk * (1.0 - RHO_ICE / RHO_SEAWATER), topg + thk)
            usurf = np.where((thk <= 0.0) & (topg < 0.0), 0.0, usurf)
            land = ice | (topg > 0.0)
            how = "thk and topg"
        else:
            raise SystemExit(f"make_pism2ece_region: {path} has neither mask+usurf "
                             f"nor thk+topg")
    if lat.shape != ice.shape:
        raise SystemExit(f"make_pism2ece_region: lat {lat.shape} vs fields {ice.shape}")
    usurf = np.where(np.isfinite(usurf), usurf, 0.0)
    return lat, lon, usurf, ice, grounded, land, how


def to_oifs(lat, lon, icmgg_path):
    """OIFS grid-point index of every PISM cell, and the OIFS size."""
    pl, row_lat, row_start, n_oifs = oifs_grid(icmgg_path)
    flat_lat = lat.ravel()
    # nearest row; rows are sorted, so searchsorted would do, argmin is clearer
    r = np.abs(row_lat[None, :] - flat_lat[:, None]).argmin(axis=1)
    col = np.floor((lon.ravel() % 360.0) / (360.0 / pl[r])).astype(np.int64) % pl[r]
    return row_start[r] + col, n_oifs


def write_oifs_half(tgt, name, values, units, long_name, n_oifs):
    if "ny" not in tgt.dimensions:
        tgt.createDimension("ny", 1)
    if "nx" not in tgt.dimensions:
        tgt.createDimension("nx", n_oifs)
    elif tgt.dimensions["nx"].size != n_oifs:
        raise SystemExit(f"make_pism2ece_region: nx={tgt.dimensions['nx'].size}, "
                         f"this ICMGG gives {n_oifs}")
    v = tgt[name] if name in tgt.variables else tgt.createVariable(name, "f8", ("ny", "nx"))
    v.units = units
    v.long_name = long_name
    v[:] = values.reshape(1, -1)


def main():
    if len(sys.argv) < 4:
        raise SystemExit(__doc__)
    geom_path, icmgg_path, out_path = sys.argv[1:4]
    nrec = int(sys.argv[4]) if len(sys.argv) > 4 else 14

    lat, lon, usurf, ice, grounded, land, how = read_geometry(geom_path)
    own = region(land)
    ice, grounded = ice & own, grounded & own
    idx, n_oifs = to_oifs(lat, lon, icmgg_path)

    count = np.bincount(idx, minlength=n_oifs).astype(float)
    own_land = np.bincount(idx, weights=own.ravel().astype(float), minlength=n_oifs)
    covered = own_land > 0
    if not covered.any():
        raise SystemExit("make_pism2ece_region: the region covers no OIFS cell")

    total = np.bincount(idx, weights=np.maximum(usurf, 0.0).ravel(), minlength=n_oifs)
    usurf_oifs = np.zeros(n_oifs)
    usurf_oifs[covered] = np.maximum(total[covered] / count[covered], EPS)

    gnd = np.bincount(idx, weights=grounded.ravel().astype(float), minlength=n_oifs)
    plit_oifs = np.zeros(n_oifs)
    plit_oifs[covered] = gnd[covered] / count[covered]

    plit = ice.astype(np.float64)
    ny, nx = plit.shape

    # A fresh file every time: this writer owns all of it, and a stale
    # variable from another geometry must not survive.
    tmp = out_path + ".tmp"
    with nc.Dataset(tmp, "w", format="NETCDF4") as tgt:
        tgt.source = f"make_pism2ece_region.py from {os.path.basename(geom_path)} ({how})"
        write_oifs_half(tgt, "usurf_oifs", usurf_oifs, "m",
                        "ice sheet surface elevation, OIFS GP order, 0 outside the region",
                        n_oifs)
        write_oifs_half(tgt, "plit_oifs", plit_oifs, "1",
                        "grounded land-ice fraction of the PISM footprint, OIFS GP order",
                        n_oifs)
        for name, size in (("time", nrec), ("y", ny), ("x", nx)):
            tgt.createDimension(name, size)
        v = tgt.createVariable("plit", "f8", ("time", "y", "x"))
        v.units = "1"
        v.long_name = "land ice mask on the PISM grid (1=ice)"
        v[:] = np.broadcast_to(plit, (nrec, ny, nx))
    os.replace(tmp, out_path)

    print(f"make_pism2ece_region: {os.path.basename(geom_path)} ({how}) -> "
          f"{os.path.basename(out_path)}")
    print(f"  region: {int(own.sum())} of {int(land.sum())} land cells "
          f"({int((land & ~own).sum())} connected to the domain edge dropped)")
    print(f"  OIFS cells patched (holding region land): {int(covered.sum())} of {n_oifs}")
    print(f"  usurf_oifs: mean {usurf_oifs[covered].mean():.1f} m, "
          f"max {usurf_oifs[covered].max():.1f} m")
    print(f"  plit_oifs > 0.5: {int((plit_oifs > 0.5).sum())} cells, "
          f"sum {plit_oifs.sum():.1f}")
    print(f"  plit: {int(plit.sum())} of {plit.size} PISM cells "
          f"({100 * plit.mean():.1f}%), {nrec} records")


if __name__ == "__main__":
    main()
