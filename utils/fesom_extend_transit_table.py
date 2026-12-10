#!/usr/bin/env python3
"""Extend the FESOM2 transient tracer table with a CMIP7 ScenarioMIP scenario.

FESOM reads the atmospheric CFC-12 and SF6 histories for its transient tracers
(mod_transit.F90, read_transit_input) from a text table: 22 header lines, then
one row per year (Year, CO2, D14C_NH, D14C_TZ, D14C_SH, d13C, CFC11_NH,
CFC11_SH, CFC12_NH, CFC12_SH, SF6_NH, SF6_SH). It aborts when the model year
leaves the table (gen_modules_clock.F90), and table v25.08.1 ends in 2022, so a
scenario run (esm-scen7-*, 2022-2100) needs the table continued.

This script keeps the rows of the base table up to the last year with CFC-12
and SF6 in both hemispheres (2022 for v25.08.1) and appends the following
years from the CMIP7 ScenarioMIP concentrations (Climate Resource, CR-<s>-1-1-0):

  CFC-12, SF6  yearly hemispheric means, grid gr1z (lat = -45, 45):
               <var>_input4MIPs_GHGConcentrations_ScenarioMIP_CR-<s>-1-1-0_gr1z_2022-2100.nc
  CO2          yearly global mean, grid gm (optional):
               co2_input4MIPs_GHGConcentrations_ScenarioMIP_CR-<s>-1-1-0_gm_2022-2100.nc

To join the two sources without a step, each scenario series is scaled by the
ratio base table / scenario in the last base year, separately per hemisphere
(the ratios are printed; they are close to 1). D14C, d13C and CFC-11 are not in
the scenario files and are written as nan, as the base table already does for
its last years; FESOM reads them but uses them only with the 14C/13C or CFC-11
tracers. Without --co2 the CO2 column is nan as well.

The header keeps its 22 lines (FESOM skips exactly 22); the first line names the
scenario. The number of data rows, for fesom.transit_length, is printed.

Example (albedo):

    python3 fesom_extend_transit_table.py \\
        --table /albedo/pool/FESOM2/forcing/transit_tracers/Table_CO2_isoC_CFCs1112_SF6_v25.08.1.txt \\
        --cfc12 cfc12_input4MIPs_GHGConcentrations_ScenarioMIP_CR-h-1-1-0_gr1z_2022-2100.nc \\
        --sf6 sf6_input4MIPs_GHGConcentrations_ScenarioMIP_CR-h-1-1-0_gr1z_2022-2100.nc \\
        --co2 /albedo/pool/oifs-48r1/cmip7-data/ghg/ScenarioMIP/co2_input4MIPs_GHGConcentrations_ScenarioMIP_CR-h-1-1-0_gm_2022-2100.nc \\
        --label scen7-h \\
        --out Table_CO2_isoC_CFCs1112_SF6_v25.08.1_scen7-h.txt
"""
import argparse
import math
import os
import sys

import netCDF4
import numpy as np

NHEADER = 22
NCOL = 12
# columns of the table
C_YEAR, C_CO2 = 0, 1
C_F12_NH, C_F12_SH, C_SF6_NH, C_SF6_SH = 8, 9, 10, 11


def read_table(path):
    with open(path) as f:
        lines = f.readlines()
    header = lines[:NHEADER]
    if not header[-1].startswith("#") or not header[-2].startswith("#"):
        sys.exit(f"{path}: line {NHEADER} is not the end of the header")
    rows = []
    for line in lines[NHEADER:]:
        if not line.strip():
            continue
        vals = [float(x) for x in line.split()]
        if len(vals) != NCOL:
            sys.exit(f"{path}: {len(vals)} columns in: {line.strip()}")
        rows.append(vals)
    return header, np.array(rows)


def years_of(ds):
    t = ds["time"]
    dates = netCDF4.num2date(t[:], t.units, getattr(t, "calendar", "standard"))
    return np.array([d.year for d in dates])


def read_hemispheres(path, var):
    """yearly SH and NH series of var, as {year: (nh, sh)}"""
    with netCDF4.Dataset(path) as ds:
        lat = np.asarray(ds["lat"][:])
        if lat.shape != (2,) or not (lat[0] < 0 < lat[1]):
            sys.exit(f"{path}: expected two hemispheric bands (lat -45, 45), got {lat}")
        data = np.asarray(ds[var][:], dtype=float)
        years = years_of(ds)
    if len(set(years)) != len(years):
        sys.exit(f"{path}: not a yearly file")
    return {int(y): (data[i, 1], data[i, 0]) for i, y in enumerate(years)}


def read_global(path, var):
    with netCDF4.Dataset(path) as ds:
        data = np.asarray(ds[var][:], dtype=float).reshape(len(ds["time"]), -1)[:, 0]
        years = years_of(ds)
    if len(set(years)) != len(years):
        sys.exit(f"{path}: not a yearly file")
    return {int(y): data[i] for i, y in enumerate(years)}


def fmt_row(vals):
    # as the base table: year with one decimal, values right-aligned, tab after each
    out = [f"{vals[0]:.1f}"]
    for v in vals[1:]:
        out.append("    nan" if math.isnan(v) else f"{v:7.2f}")
    return "\t".join(out) + "\t\n"


def main():
    p = argparse.ArgumentParser(description=__doc__.split("\n\n")[0])
    p.add_argument("--table", required=True, help="base FESOM transit table")
    p.add_argument("--cfc12", required=True, help="CMIP7 ScenarioMIP cfc12, yearly, gr1z")
    p.add_argument("--sf6", required=True, help="CMIP7 ScenarioMIP sf6, yearly, gr1z")
    p.add_argument("--co2", help="CMIP7 ScenarioMIP co2, yearly, gm (optional)")
    p.add_argument("--label", required=True, help="scenario name for the header, e.g. scen7-h")
    p.add_argument("--last-year", type=int, default=2100, help="last year to write (default 2100)")
    p.add_argument("--out", required=True)
    p.add_argument("--force", action="store_true", help="overwrite --out")
    a = p.parse_args()

    if os.path.exists(a.out) and not a.force:
        sys.exit(f"{a.out} exists (use --force)")

    header, rows = read_table(a.table)
    complete = ~np.isnan(rows[:, [C_F12_NH, C_F12_SH, C_SF6_NH, C_SF6_SH]]).any(axis=1)
    last = int(np.nonzero(complete)[0][-1])
    if not complete[: last + 1].all():
        sys.exit(f"{a.table}: gaps in CFC-12/SF6 before row {last + 1}")
    rows = rows[: last + 1]
    y0 = int(math.floor(rows[-1, C_YEAR]))
    if rows[0, C_YEAR] != math.floor(rows[0, C_YEAR]) + 0.5:
        sys.exit(f"{a.table}: years are not at mid-year")

    f12 = read_hemispheres(a.cfc12, "cfc12")
    sf6 = read_hemispheres(a.sf6, "sf6")
    co2 = read_global(a.co2, "co2") if a.co2 else None
    for name, d in (("cfc12", f12), ("sf6", sf6)) + ((("co2", co2),) if co2 else ()):
        need = set(range(y0, a.last_year + 1))
        if not need <= set(d):
            sys.exit(f"{name}: missing years {sorted(need - set(d))[:5]}...")

    base = rows[-1]
    r_f12 = (base[C_F12_NH] / f12[y0][0], base[C_F12_SH] / f12[y0][1])
    r_sf6 = (base[C_SF6_NH] / sf6[y0][0], base[C_SF6_SH] / sf6[y0][1])
    r_co2 = base[C_CO2] / co2[y0] if co2 and not math.isnan(base[C_CO2]) else 1.0
    print(f"base table ends {y0}; ratios table/scenario in {y0}:")
    print(f"  CFC-12 NH {r_f12[0]:.4f} SH {r_f12[1]:.4f}")
    print(f"  SF6    NH {r_sf6[0]:.4f} SH {r_sf6[1]:.4f}")
    if co2:
        print(f"  CO2       {r_co2:.4f}")

    new = []
    for y in range(y0 + 1, a.last_year + 1):
        v = [float("nan")] * NCOL
        v[C_YEAR] = y + 0.5
        if co2:
            v[C_CO2] = co2[y] * r_co2
        v[C_F12_NH], v[C_F12_SH] = f12[y][0] * r_f12[0], f12[y][1] * r_f12[1]
        v[C_SF6_NH], v[C_SF6_SH] = sf6[y][0] * r_sf6[0], sf6[y][1] * r_sf6[1]
        new.append(v)

    header = list(header)
    header[0] = (header[0].rstrip("\n")
                 + f"; from {y0 + 1} CMIP7 ScenarioMIP {a.label} (CR-1-1-0), "
                 + "fesom_extend_transit_table.py\n")
    with open(a.out, "w") as f:
        f.writelines(header)
        with open(a.table) as src:
            # base rows as they are, byte for byte
            data = [l for l in src.readlines()[NHEADER:] if l.strip()]
        f.writelines(data[: last + 1])
        f.writelines(fmt_row(v) for v in new)

    n = len(rows) + len(new)
    print(f"wrote {a.out}: {n} rows, {rows[0, C_YEAR]:.1f}-{a.last_year + 0.5:.1f} "
          f"(fesom.transit_length: {n})")


if __name__ == "__main__":
    main()
