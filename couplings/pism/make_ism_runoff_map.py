#!/usr/bin/env python3
"""Conservative, land-only OASIS map: ice-sheet grid -> runoff mapper (RnfA).

The ISM-mapper sends dEBM2's runoff (times plit) on the ice-sheet grid to the
runoff mapper, which gathers it by the drainage basin of each RnfA cell and
spreads every basin's total over that basin's arrival points. With a
BILINEAR map two things lose water:

* Much of an ice sheet's runoff lies in RnfA cells the runoff map calls sea
  (drainage_basin_id -2), on ice shelves and the ice margin. There it goes to
  the mapper's virtual basin 0 and is never discharged. Measured on dbq6b5
  (1940-49): only 34 % of the 19 Gt/yr of Antarctic dEBM2 runoff arrived;
  Greenland loses 6 % (uniform over the ice) to 18 % (ice below 1500 m).
* BILINEAR is not conservative: it samples the field at RnfA cell centres.

This map sends every ice-sheet cell wholly to ONE RnfA land cell of the ice
sheet's own basin(s): the cell containing it if that is such a cell, else
the nearest such cell. The weight is A_src / A_dst with the OASIS areas
(areas.nc: the RnfA areas are the ones the runoff mapper reads), so
sum(dst * A_dst) = sum(src * A_src) exactly. Inside a basin the mapper
spreads the total evenly over the arrival points anyway, so sending the water
to the right basin loses nothing.

Every source cell is mapped, ocean included: the field is runoff * plit, zero
off the ice sheet and, for Greenland, on land connected to the grid edge
(make_pism2ece_region.py), so those links carry nothing.

Usage:
  make_ism_runoff_map.py --oasis-dir DIR --runoff-maps runoff_maps.nc
      --src-grid ismg --basins 1 [--basins ...] --out rmp_ismg_to_RnfA_CONSLAND.nc
"""
import argparse
import os

import numpy as np
import netCDF4 as nc


def xyz(lat, lon):
    la, lo = np.radians(lat), np.radians(lon)
    return np.stack([np.cos(la) * np.cos(lo), np.cos(la) * np.sin(lo), np.sin(la)], -1)


def main():
    ap = argparse.ArgumentParser(description=__doc__.split("\n\n")[0])
    ap.add_argument("--oasis-dir", required=True, help="holds grids.nc, areas.nc, masks.nc")
    ap.add_argument("--runoff-maps", required=True)
    ap.add_argument("--src-grid", required=True)
    ap.add_argument("--dst-grid", default="RnfA")
    ap.add_argument("--basins", type=int, action="append", required=True)
    ap.add_argument("--out", required=True)
    a = ap.parse_args()
    from scipy.spatial import cKDTree

    s, t = a.src_grid, a.dst_grid
    with nc.Dataset(os.path.join(a.oasis_dir, "grids.nc")) as g:
        slat = np.asarray(g[f"{s}.lat"][:], float)
        slon = np.asarray(g[f"{s}.lon"][:], float)
        tlat = np.asarray(g[f"{t}.lat"][:], float).ravel()
        tlon = np.asarray(g[f"{t}.lon"][:], float).ravel()
    sdims = slat.shape
    slat, slon = slat.ravel(), slon.ravel()
    with nc.Dataset(os.path.join(a.oasis_dir, "areas.nc")) as ar:
        sarea = np.asarray(ar[f"{s}.srf"][:], float).ravel()
        tarea = np.asarray(ar[f"{t}.srf"][:], float).ravel()
    smask = tmask = None
    mpath = os.path.join(a.oasis_dir, "masks.nc")
    if os.path.exists(mpath):
        with nc.Dataset(mpath) as mk:
            if f"{s}.msk" in mk.variables:
                smask = np.asarray(mk[f"{s}.msk"][:]).ravel()
            if f"{t}.msk" in mk.variables:
                tmask = np.asarray(mk[f"{t}.msk"][:]).ravel()

    with nc.Dataset(a.runoff_maps) as rm:
        rlat = np.asarray(rm["lat"][:], float)
        rlon = np.asarray(rm["lon"][:], float)
        basin = np.asarray(rm["drainage_basin_id"][:])
    nlat, nlon = basin.shape
    # RnfA in OASIS is the runoff map's grid, lon fastest
    if not np.allclose(np.repeat(rlat, nlon), tlat, atol=1e-3):
        raise SystemExit(f"{t} in grids.nc is not ordered as {a.runoff_maps}")
    basin = basin.ravel()
    target_ok = np.isin(basin, a.basins) & (tarea > 0)
    if tmask is not None:
        target_ok &= tmask == 0          # OASIS: 0 = valid
    if not target_ok.any():
        raise SystemExit(f"no {t} cell of basin(s) {a.basins}")

    # RnfA cell containing each source cell centre (regular lat-lon grid)
    edges = np.concatenate([[rlat[0] - (rlat[1] - rlat[0]) / 2],
                            (rlat[1:] + rlat[:-1]) / 2,
                            [rlat[-1] + (rlat[-1] - rlat[-2]) / 2]])
    if edges[0] > edges[-1]:
        iy = nlat - 1 - np.clip(np.searchsorted(edges[::-1], slat) - 1, 0, nlat - 1)
    else:
        iy = np.clip(np.searchsorted(edges, slat) - 1, 0, nlat - 1)
    dlon = rlon[1] - rlon[0]
    ix = np.floor(((slon - rlon[0] + dlon / 2) % 360.0) / dlon).astype(int) % nlon
    dst = iy * nlon + ix
    inside = target_ok[dst]

    cand = np.where(target_ok)[0]
    tree = cKDTree(xyz(tlat[cand], tlon[cand]))
    _, k = tree.query(xyz(slat[~inside], slon[~inside]))
    dst[~inside] = cand[k]

    src_ok = sarea > 0
    if smask is not None:
        src_ok &= smask == 0
    src = np.where(src_ok)[0]
    dst = dst[src]
    w = sarea[src] / tarea[dst]
    order = np.argsort(dst, kind="stable")       # OASIS reads links by target
    src, dst, w = src[order], dst[order], w[order]

    tmp = a.out + ".tmp"
    with nc.Dataset(tmp, "w", format="NETCDF4") as o:
        o.title = os.path.basename(a.out)
        o.normalization = "no norm"
        o.map_method = ("land-only conservative binning (make_ism_runoff_map.py): every "
                        f"{s} cell to one {t} cell of basin(s) {a.basins}, weight A_src/A_dst")
        o.conventions = "SCRIP"
        o.source_grid = s
        o.dest_grid = t
        o.createDimension("src_grid_size", slat.size)
        o.createDimension("dst_grid_size", tlat.size)
        o.createDimension("src_grid_corners", 1)
        o.createDimension("dst_grid_corners", 1)
        o.createDimension("src_grid_rank", 2)
        o.createDimension("dst_grid_rank", 2)
        o.createDimension("num_links", src.size)
        o.createDimension("num_wgts", 1)
        o.createVariable("src_grid_dims", "i4", ("src_grid_rank",))[:] = [sdims[1], sdims[0]]
        o.createVariable("dst_grid_dims", "i4", ("dst_grid_rank",))[:] = [nlon, nlat]
        for side, la, lo, ar_, mk in (("src", slat, slon, sarea, smask),
                                      ("dst", tlat, tlon, tarea, tmask)):
            for n, v in ((f"{side}_grid_center_lat", la), (f"{side}_grid_center_lon", lo)):
                x = o.createVariable(n, "f8", (f"{side}_grid_size",))
                x.units = "radians"
                x[:] = np.radians(v)
            for n, v in ((f"{side}_grid_corner_lat", la), (f"{side}_grid_corner_lon", lo)):
                x = o.createVariable(n, "f8", (f"{side}_grid_size", f"{side}_grid_corners"))
                x.units = "radians"
                x[:] = np.radians(v)[:, None]
            x = o.createVariable(f"{side}_grid_imask", "i4", (f"{side}_grid_size",))
            x.units = "unitless"
            x[:] = 1 if mk is None else (mk == 0).astype(int)
            x = o.createVariable(f"{side}_grid_area", "f8", (f"{side}_grid_size",))
            x.units = "square radians"
            x[:] = ar_ / 6371229.0 ** 2
            x = o.createVariable(f"{side}_grid_frac", "f8", (f"{side}_grid_size",))
            x.units = "unitless"
            x[:] = 1.0
        o.createVariable("src_address", "i4", ("num_links",))[:] = src + 1
        o.createVariable("dst_address", "i4", ("num_links",))[:] = dst + 1
        o.createVariable("remap_matrix", "f8", ("num_links", "num_wgts"))[:] = w[:, None]
    os.replace(tmp, a.out)

    moved = int((~inside).sum())
    print(f"make_ism_runoff_map: {s} -> {t} basin(s) {a.basins}: {src.size} links to "
          f"{np.unique(dst).size} {t} cells; {moved} source cells moved to the nearest "
          f"basin cell -> {os.path.basename(a.out)}")


if __name__ == "__main__":
    main()
