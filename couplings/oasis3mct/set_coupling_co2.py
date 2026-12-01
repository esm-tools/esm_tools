#!/usr/bin/env python3
"""
Sets the coupled CO2 (A_XCO2_oce in rst_co2_ao.nc, XCO2Veg in rst_co2_av.nc, LOCTRANS sums
included) to one value, matching an OpenIFS CO2 tracer reset. Links become copies first.

Usage: set_coupling_co2.py <work dir> <CO2 mass mixing ratio in kg/kg>
"""

import os
import shutil
import sys
from pathlib import Path

import netCDF4

# OpenIFS yomcst: RMD, RMCO2
RMD, RMCO2 = 28.9644, 44.0095


def set_field(path, name, value):
    if not path.exists():
        print(f" *   set_coupling_co2: no {path.name}, skipped")
        return
    tmp = path.with_name(path.name + ".set_coupling_co2")
    shutil.copyfile(path, tmp)
    with netCDF4.Dataset(tmp, "a") as ds:
        ds[name][:] = value
        for key in ds.variables:
            if key.startswith("loc") and key.endswith("_" + name):
                count = ds[key.split("_")[0] + "_cnt"][:].max()
                ds[key][:] = value * count
    os.replace(tmp, path)
    print(f" *   set_coupling_co2: {path.name} {name} = {value}")


def main():
    if len(sys.argv) != 3:
        sys.exit(__doc__)
    work, mmr = Path(sys.argv[1]), float(sys.argv[2])
    set_field(work / "rst_co2_ao.nc", "A_XCO2_oce", mmr)
    set_field(work / "rst_co2_av.nc", "XCO2Veg", mmr * RMD / RMCO2 * 1.0e6)


if __name__ == "__main__":
    main()
