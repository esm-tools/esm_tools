#!/usr/bin/env python3
"""Make a chunk-1 bundle with a second ice sheet from an existing one.

The chunk-1 bundle (general.pism_cavity_ini_dir) holds what the first awiesm3
leg starts from: the OASIS grids, masks, areas, weights and the ISM-mapper
restart, the {prefix}_pism2ece.nc files and the ice geometry for dEBM2. This
copies an existing bundle and adds one more ice-sheet region to it:

  oasis/grids.nc masks.nc areas.nc   + the PISM grid <grid_name> (ocp-tool's
                                       PISM grid, the same code the per-leg
                                       regeneration runs)
  oasis/rstism.nc                    + <prefix>_plit from the initial thickness
  oasis/rmp_*<grid_name>*.nc         the three ocp-tool ISM links
                                       (awiesm3_ismp_links) and the dEBM2 runoff
                                       link <grid_name> -> RnfA
  <prefix>_pism2ece.nc               plit, plit_oifs, usurf_oifs
                                       (make_pism2ece_region.py)
  <prefix>_latest_ice_geometry.nc    lat, lon, x, y, mask, usurf, as pism2esm's
                                       geometry extract, for dEBM2's first leg

Everything else is linked to the source bundle, so the first ice sheet's
chunk-1 state is untouched. The weights are made by ocp-tool's
generate_weights and need an allocation (srun) or run sequentially without.

Usage:
  add_ice_region_to_bundle.py --src SRC --dst DST --grid-file PISM_STATE.nc
      --grid-name ismg --prefix grnl --icmgg ICMGG...INIT --ocp-tool-dir DIR
      --worker-py PY --oasis-build DIR [--threads N]
"""
import argparse
import os
import shutil
import subprocess
import sys
from pathlib import Path
from types import SimpleNamespace

import numpy as np
import netCDF4 as nc

RHO_ICE, RHO_SEAWATER = 910.0, 1028.0
THK_MIN = 1.0
COPIED = ("grids.nc", "masks.nc", "areas.nc", "rstism.nc")


def link_bundle(src: Path, dst: Path) -> None:
    dst.mkdir(parents=True, exist_ok=True)
    for entry in src.iterdir():
        target = dst / entry.name
        if entry.name == "oasis" or target.exists() or target.is_symlink():
            continue
        target.symlink_to(entry.resolve())
    (dst / "oasis").mkdir(exist_ok=True)
    for entry in (src / "oasis").iterdir():
        target = dst / "oasis" / entry.name
        if target.exists() or target.is_symlink():
            continue
        if entry.name in COPIED:
            shutil.copy2(entry, target)
        else:
            target.symlink_to(entry.resolve())


def geometry_extract(state: Path, out: Path) -> None:
    """pism2esm's geometry variables from a PISM state (thk, topg)."""
    with nc.Dataset(state) as ds:
        def last(name):
            v = np.asarray(ds[name][:], dtype=np.float64)
            return v[-1] if v.ndim == 3 else v
        thk, topg = last("thk"), last("topg")
        lat, lon = last("lat"), last("lon")
        x, y = np.asarray(ds["x"][:]), np.asarray(ds["y"][:])
        mapping = {k: ds["mapping"].getncattr(k) for k in ds["mapping"].ncattrs()} \
            if "mapping" in ds.variables else {}
    floating = RHO_ICE * thk < RHO_SEAWATER * np.maximum(-topg, 0.0)
    ice = thk > THK_MIN
    # PISM's mask: 0 ice-free land, 2 grounded, 3 floating, 4 ice-free ocean
    mask = np.where(ice, np.where(floating, 3, 2), np.where(topg >= 0.0, 0, 4))
    usurf = np.where(floating, thk * (1.0 - RHO_ICE / RHO_SEAWATER), topg + thk)
    usurf = np.where(~ice & (topg < 0.0), 0.0, np.where(ice, usurf, np.maximum(topg, 0.0)))
    with nc.Dataset(out, "w", format="NETCDF4") as ds:
        ds.source = f"add_ice_region_to_bundle.py from {state}"
        ds.createDimension("time", None)
        ds.createDimension("y", lat.shape[0])
        ds.createDimension("x", lat.shape[1])
        ds.createVariable("time", "f8", ("time",))[:] = [0.0]
        ds.createVariable("x", "f8", ("x",))[:] = x
        ds.createVariable("y", "f8", ("y",))[:] = y
        ds.createVariable("lat", "f8", ("y", "x"))[:] = lat
        ds.createVariable("lon", "f8", ("y", "x"))[:] = lon
        if mapping:
            m = ds.createVariable("mapping", "f8")
            m.setncatts(mapping)
        for name, val in (("mask", mask), ("usurf", usurf),
                          ("thk", np.where(ice, thk, 0.0)), ("topg", topg)):
            ds.createVariable(name, "f8", ("time", "y", "x"))[:] = val[None]
    print(f"geometry: {out}  grounded {int((mask == 2).sum())}, floating "
          f"{int((mask == 3).sum())}, ice-free land {int((mask == 0).sum())} cells")


def main() -> None:
    ap = argparse.ArgumentParser(description=__doc__.split("\n\n")[0])
    ap.add_argument("--src", required=True, type=Path)
    ap.add_argument("--dst", required=True, type=Path)
    ap.add_argument("--grid-file", required=True, type=Path,
                    help="PISM state on the region's grid: x, y, lat, lon, mapping, thk, topg")
    ap.add_argument("--grid-name", required=True)
    ap.add_argument("--prefix", required=True)
    ap.add_argument("--icmgg", required=True, type=Path)
    ap.add_argument("--ocp-tool-dir", required=True, type=Path)
    ap.add_argument("--worker-py", required=True)
    ap.add_argument("--oasis-build", required=True)
    ap.add_argument("--threads", type=int, default=16)
    ap.add_argument("--skip-weights", action="store_true")
    a = ap.parse_args()

    if len(a.grid_name) != 4:
        sys.exit(f"--grid-name must have 4 characters, got {a.grid_name!r}")
    here = Path(__file__).resolve().parent
    sys.path.insert(0, str(a.ocp_tool_dir))
    from ocp_tool import oasis_writer
    from ocp_tool.oasis_weights import Link, awiesm3_ismp_links, generate_weights

    link_bundle(a.src, a.dst)
    oasis = a.dst / "oasis"

    region = SimpleNamespace(name=a.grid_name, prefix=a.prefix, grid_file=a.grid_file)
    cfg = SimpleNamespace(ice=SimpleNamespace(enabled=True, regions=[region]),
                          output_paths=SimpleNamespace(oasis=oasis))
    oasis_writer._append_pism_grid_to_oasis_files(cfg, ["grids", "masks", "areas"])
    oasis_writer._write_ismm_restart(cfg)
    with nc.Dataset(oasis / "grids.nc") as ds:
        if f"{a.grid_name}.lat" not in ds.variables:
            sys.exit(f"grid {a.grid_name} was not written to {oasis / 'grids.nc'}")

    if not a.skip_weights:
        links = awiesm3_ismp_links(atm_grid="A096", ice_grid=a.grid_name, method="gauswgt")
        # dEBM2's runoff to the runoff mapper: EC-Earth4's ISM-mapper ->
        # runoff-mapper map, as the namcouple entry (BILINEAR LR SCALAR LATITUDE 1)
        links.append(Link(a.grid_name, "RnfA", "BILINEAR LR SCALAR LATITUDE 1"))
        print("weight links:", [(l.source, l.target, l.scrip) for l in links], flush=True)
        generate_weights(str(oasis), links=links, atm_grid="A096", method="existing",
                         threads=a.threads, use_corners=False,
                         worker_python=a.worker_py, oasis_build_path=a.oasis_build)

    geometry_extract(a.grid_file, a.dst / f"{a.prefix}_latest_ice_geometry.nc")
    subprocess.check_call([sys.executable, str(here / "make_pism2ece_region.py"),
                           str(a.grid_file), str(a.icmgg),
                           str(a.dst / f"{a.prefix}_pism2ece.nc")])
    print("done:", sorted(p.name for p in oasis.glob(f"*{a.grid_name}*")))


if __name__ == "__main__":
    main()
