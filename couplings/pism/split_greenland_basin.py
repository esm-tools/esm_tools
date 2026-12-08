#!/usr/bin/env python3
"""Split runoff basin 1 (Greenland + eastern Canadian Arctic) into two.

The runoff mapper can only drop the atmosphere's runoff by basin
(NAMRNFMAP IgnoreAtmRunoffBasins). Basin 1 of runoff_maps_core3_beta_v1.1.nc
holds Greenland AND Ellesmere/Devon/Baffin pieces west to 112 W, and spreads
its runoff evenly over 547 arrival points, 119 of them on the Canadian side.
So with Greenland coupled, ignoring basin 1 drops the Canadian islands'
atmospheric runoff, and Greenland's meltwater partly enters the ocean in the
Canadian Archipelago.

This writes a copy in which the Canadian part is a new basin, NEW_ID: in all
three maps (drainage_basin_id, arrival_point_id, calving_point_id), as the
mapper requires the same highest id in all three. Basin ids 1..66 are all in
use, so the only id that is free and keeps the numbering continuous (the
mapper takes NumBasins = MAXVAL) is 67; the script checks this.

Which side a basin-1 cell is on: west or east of a line along the middle of
Davis Strait, Baffin Bay and Nares Strait (BOUNDARY, lat/lon pairs, the
median between the two coasts). Basin 1 holds no land other than Greenland
and the Canadian islands, so one line separates them, and it also places
the sea points (arrival, calving) correctly: a nearest-land rule would hand
Denmark Strait's Greenland points to Iceland. The line is checked against
the 5 km Greenland grid: all of Greenland (land not connected to the grid
edge, region_mask.py) must lie east of it, and the script stops otherwise.

Usage:
  split_greenland_basin.py <runoff_maps.nc> <greenland_geometry.nc> <out.nc>
"""
import os
import shutil
import sys

import numpy as np
import netCDF4 as nc

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from region_mask import region  # noqa: E402

OLD_ID = 1
MAPS = ("drainage_basin_id", "arrival_point_id", "calving_point_id")


# (lat, lon) along the middle of Davis Strait, Baffin Bay, Smith Sound, Kane
# Basin, Kennedy and Robeson Channels and into the Lincoln Sea
BOUNDARY = np.array([
    (50.0, -57.5), (66.5, -57.5), (70.0, -61.0), (74.0, -66.0), (76.0, -72.0),
    (77.5, -74.0), (78.5, -73.5), (79.5, -70.0), (80.5, -67.5), (81.5, -64.5),
    (82.3, -61.5), (83.0, -58.0), (90.0, -50.0)])


def canadian(lat, lon):
    """True west of BOUNDARY (and north of 50 N, east of 140 W)."""
    lat = np.asarray(lat, float)
    lon180 = (np.asarray(lon, float) + 180.0) % 360.0 - 180.0
    blon = np.interp(lat, BOUNDARY[:, 0], BOUNDARY[:, 1])
    return (lat >= BOUNDARY[0, 0]) & (lon180 < blon) & (lon180 > -140.0)


def main():
    if len(sys.argv) != 4:
        raise SystemExit(__doc__)
    src, geom, out = sys.argv[1:4]

    with nc.Dataset(geom) as g:
        def last(n):
            v = np.ma.filled(np.asarray(g[n][:], dtype=float), np.nan)
            return v[-1] if v.ndim == 3 else v
        lat, lon = last("lat"), last("lon")
        if "mask" in g.variables:
            m = last("mask")
            land = np.isfinite(m) & (m <= 3)
        else:
            land = (last("thk") > 1.0) | (last("topg") > 0.0)
    own = region(land)
    west = canadian(lat, lon)
    if (own & west).any():
        raise SystemExit(f"{int((own & west).sum())} Greenland land cells lie west of "
                         f"BOUNDARY: move the line")
    print(f"check: all {int(own.sum())} Greenland land cells east of the line; "
          f"{int((land & ~own & west).sum())} other land cells of the grid west of it")

    with nc.Dataset(src) as d:
        rlat, rlon = np.asarray(d["lat"][:]), np.asarray(d["lon"][:])
        maps = {k: np.asarray(d[k][:]) for k in MAPS}
    new_id = max(int(v.max()) for v in maps.values()) + 1
    for k, v in maps.items():
        used = set(np.unique(v[v > 0]).tolist())
        if new_id in used or used != set(range(1, new_id)):
            raise SystemExit(f"{k}: ids are not 1..{new_id - 1}, cannot add {new_id}")

    LON, LAT = np.meshgrid(rlon, rlat)
    cdn = canadian(LAT, LON)
    out_maps = {}
    for k, v in maps.items():
        sel = v == OLD_ID
        w = v.copy()
        w[sel & cdn] = new_id
        out_maps[k] = w
        grl = sel & ~cdn
        lon180 = (LON + 180) % 360 - 180
        c = w == new_id
        print(f"{k}: basin {OLD_ID} {int(sel.sum())} cells -> {OLD_ID} {int(grl.sum())}, "
              f"basin {new_id} {int(c.sum())} (lon {lon180[c].min():.1f}..{lon180[c].max():.1f}); "
              f"Greenland lon {lon180[w == OLD_ID].min():.1f}..{lon180[w == OLD_ID].max():.1f}")
        if not c.any() or not (w == OLD_ID).any():
            raise SystemExit(f"{k}: one side of the split is empty")

    tmp = out + ".tmp"
    shutil.copyfile(src, tmp)
    with nc.Dataset(tmp, "a") as d:
        for k, w in out_maps.items():
            d[k][:] = w
        d.setncattr("greenland_split",
                    f"basin {OLD_ID} split by split_greenland_basin.py: Greenland "
                    f"(land of {os.path.basename(geom)} not connected to the grid edge) "
                    f"stays {OLD_ID}, the Canadian Arctic part is {new_id}; from "
                    f"{os.path.basename(src)}")
    os.replace(tmp, out)
    print(f"wrote {out}")


if __name__ == "__main__":
    main()
