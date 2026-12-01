#!/usr/bin/env python3
"""
Adds the named OASIS grids to grids.nc, masks.nc and areas.nc of the work directory, from the pool,
for a coupling the parent did not have. Existing variables stay untouched; links are replaced by
copies first; missing files are created.

Usage: add_pool_grids.py <work dir> <pool dir> <grid> [<grid> ...]
"""

import os
import shutil
import sys
from pathlib import Path

import netCDF4


def add_grids(work, pool, grids, name):
    target = Path(work) / name
    source = Path(pool) / name
    with netCDF4.Dataset(source) as src:
        wanted = [v for v in src.variables if v.split(".")[0] in grids]
        if not wanted:
            sys.exit(f"add_pool_grids: {source} has none of the grids {grids}")
        present = set()
        if target.exists():
            with netCDF4.Dataset(target) as old:
                present = set(old.variables)
        missing = [v for v in wanted if v not in present]
        if not missing:
            print(f" *   add_pool_grids: {name} already has {', '.join(grids)}")
            return
        tmp = target.with_name(name + ".add_pool_grids")
        if target.exists():
            shutil.copyfile(target, tmp)
            mode = "a"
        else:
            mode = "w"
        with netCDF4.Dataset(tmp, mode, format="NETCDF3_64BIT_OFFSET") as out:
            for key in missing:
                var = src[key]
                for dim in var.dimensions:
                    if dim in out.dimensions:
                        if len(out.dimensions[dim]) != len(src.dimensions[dim]):
                            sys.exit(f"add_pool_grids: dimension {dim} differs between {target} and {source}")
                    else:
                        out.createDimension(dim, len(src.dimensions[dim]))
                fill = {"fill_value": var.getncattr("_FillValue")} if "_FillValue" in var.ncattrs() else {}
                new = out.createVariable(key, var.dtype, var.dimensions, **fill)
                new.setncatts({k: var.getncattr(k) for k in var.ncattrs() if k != "_FillValue"})
                new[:] = var[:]
        os.replace(tmp, target)
        print(f" *   add_pool_grids: {name} + {', '.join(missing)} from {source}")


def main():
    if len(sys.argv) < 4:
        sys.exit(__doc__)
    work, pool, grids = sys.argv[1], sys.argv[2], sys.argv[3:]
    for name in ["grids.nc", "masks.nc", "areas.nc"]:
        add_grids(work, pool, grids, name)


if __name__ == "__main__":
    main()
