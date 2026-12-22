#!/usr/bin/env python3
"""Stage ALBEDO TCO95 ScenarioMIP inputs outside the shared pool, or check them."""
import argparse
import fcntl
import os
from pathlib import Path
import subprocess
import sys
import tempfile

import netCDF4 as nc
import numpy as np


POOL = Path("/albedo/pool")
LPJ = POOL / "lpj-guess"
OIFS = POOL / "oifs-48r1/cmip7-data"
BASE = "https://esgf-node.ornl.gov/thredds/fileServer/user_pub_work/input4MIPs/CMIP7/ScenarioMIP"
# LUH3-L v20261217 is hosted by NERSC rather than the ORNL mirror.
NERSC = "https://g-eba899.6b7bd8.0ec8.data.globus.org/user_pub_work/input4MIPs/CMIP7/ScenarioMIP"
# FZJ, IIASA surface, LUH3 release dates.
RELEASES = {
    "hl": ("20260706", "20260327", "20260929"),
    "m": ("20260706", "20260327", "20260630"),
    "ml": ("20260930", "20260410", "20261112"),
    "ln": ("20260930", "20260410", "20261102"),
    "l": ("20260930", "20260410", "20261217"),
}
GRID = LPJ / "land_use/grid_descriptions/TCO95_reduced_grid.txt"
TABLE = "Table_CO2_isoC_CFCs1112_SF6_v25.08.1"
# Exact bytes from the release (reject incomplete downloads).
# CFC12, SF6, dryNHx, dryNOy, wetNHx, wetNOy, O3 (2), surface, air, states, management, transitions, plume
SIZES = {
    "hl": (44935, 44947, 45122366, 45516296, 45129787, 44572132,
           1041353302, 1126724361, 689140934, 1593867606, 653210092, 465528285, 2063947257, 12120),
    "m": (44935, 44947, 45162127, 45490446, 45160705, 44567159,
           1042007211, 1125870765, 671345181, 1582760791, 676874544, 503155680, 2317189392, 12120),
    "ml": (44935, 44947, 45150696, 45509285, 45155516, 44568795,
           1041140389, 1125597905, 677525079, 1587771219, 668382794, 456140816, 1915865126, 12120),
    "l": (44935, 44947, 45127651, 45543808, 45142333, 44590741,
           1041186888, 1125722942, 665724493, 1586803268, 677528184, 446561349, 2181667565, 12120),
    "ln": (44935, 44947, 45135153, 45521171, 45148840, 44549910,
           1040808199, 1125514737, 690048261, 1583045409, 684952706, 477894401, 2296345257, 12120),
}


def sources(s):
    fzj, surface, land = RELEASES[s]
    for v in ("cfc12", "sf6"):
        name = f"{v}_input4MIPs_GHGConcentrations_ScenarioMIP_CR-{s}-1-1-0_gr1z_2022-2100.nc"
        yield f"{BASE}/CR/CR-{s}-1-1-0/atmos/yr/{v}/gr1z/v20260327/{name}", "source"
    for v in ("drynhx", "drynoy", "wetnhx", "wetnoy"):
        name = f"{v}_input4MIPs_surfaceFluxes_ScenarioMIP_FZJ-CMIP-nitrogen-{s}-1-0_gn_202201-210012.nc"
        yield f"{BASE}/FZJ/FZJ-CMIP-nitrogen-{s}-1-0/atmos/mon/{v}/gn/v{fzj}/{name}", "source"
    for period in ("202201-205912", "206001-210012"):
        name = f"vmro3_input4MIPs_ozone_ScenarioMIP_FZJ-CMIP-ozone-{s}-1-0_gn_{period}.nc"
        yield f"{BASE}/FZJ/FZJ-CMIP-ozone-{s}-1-0/atmos/mon/vmro3/gn/v{fzj}/{name}", "cmip7-data/ozone/ScenarioMIP"
    for var, version, date in (("CO2_em_anthro", "1-1-1", surface), ("CO2_em_AIR_anthro", "1-1-2", "20260624")):
        sid = f"IIASA-IAMC-{s}-{version}"
        name = f"{var.replace('_', '-')}_input4MIPs_emissions_ScenarioMIP_{sid}_gn_202201-210012.nc"
        yield f"{BASE}/IIASA-IAMC/{sid}/atmos/mon/{var}/gn/v{date}/{name}", f"cmip7-data/emissions/IIASA-IAMC-{s}"
    land_base = NERSC if s == "l" else BASE
    sid = f"UofMD-landState-{s}-3-1"
    for kind in ("states", "management", "transitions"):
        period = "2022-2099" if kind == "transitions" else "2022-2100"
        name = f"multiple-{kind}_input4MIPs_landState_ScenarioMIP_{sid}_gn_{period}.nc"
        yield f"{land_base}/UofMD/{sid}/land/yr/multiple-{kind}/gn/v{land}/{name}", "source"
    yield f"https://zenodo.org/records/19845296/files/Simple_plumes_SPv2.1_CMIP7_{s}_scenario.nc", "cmip7-data/macv2sp"


def download(url, path, size):
    path.parent.mkdir(parents=True, exist_ok=True)
    part = path.with_suffix(".nc.part")
    if path.exists():
        if path.stat().st_size == size:
            return
        raise RuntimeError(f"Incomplete existing file: {path} (wait for any other download)")
    print("Downloading", path.name, flush=True)
    subprocess.run(["curl", "-fsSL", "--retry", "4", "--connect-timeout", "20",
                    "--speed-time", "90", "--speed-limit", "4000", "-C", "-",
                    "-o", part, url], check=True)
    if part.stat().st_size != size:
        raise RuntimeError(f"Wrong size: {part}")
    with nc.Dataset(part):
        pass
    part.rename(path)


def link(src, dest):
    if not src.exists():
        raise FileNotFoundError(src)
    if dest.exists() and dest.samefile(src):
        return
    dest.parent.mkdir(parents=True, exist_ok=True)
    dest.symlink_to(src)


def link_common(root):
    data = root / "cmip7-data"
    for folder in ("dust", "ghg", "solar", "strat_aer", "emissions/CEDS-CMIP-2025-04-18"):
        link(OIFS / folder, data / folder)
    for pattern in ("macv2sp/SP*.nc", "ozone/*_CMIP_*.nc"):
        for src in OIFS.glob(pattern):
            link(src, data / src.relative_to(OIFS))
    ba = "fire/TCO95/simfire_monthly_ba.nc"
    link(LPJ / ba, root / ba)


def population(s, path):
    raw = LPJ / f"fire/TCO95/pop-dens_input4MIPs_population_ScenarioMIP_PIK-{s}-1-0-0_gr_2022-2100_TCO95.nc"
    hist = LPJ / "fire/TCO95/annual_population_density.nc"
    with nc.Dataset(hist) as h, nc.Dataset(raw) as future, nc.Dataset(path, "w") as out:
        for k in ("lon", "lat"):
            np.testing.assert_allclose(h[k][:], future[k][:], atol=0.00051, rtol=0)
        t = future["time"]
        years = [dt.year for dt in nc.num2date(t[:], t.units, t.calendar)]
        np.testing.assert_array_equal(years, np.arange(2022, 2101))
        np.testing.assert_array_equal(h["time"][:172] + 1661, np.arange(1850, 2022))
        out.createDimension("time", None)
        out.createDimension("ncells", len(h.dimensions["ncells"]))
        out.history = f"{hist.name} through 2021; {raw.name} from 2022"
        for k in ("lon", "lat", "time", "population"):
            var = h[k]
            dst = out.createVariable(k, var.dtype, var.dimensions)
            dst.setncatts(var.__dict__)
            if k == "population":
                dst[:172] = var[:172]
                dst[172:251] = future["pop_dens"][:]
            elif k == "time":
                dst[:] = np.arange(1850, 2101) - 1661
            else:
                dst[:] = var[:]


def remap(raw, target):
    target.parent.mkdir(parents=True, exist_ok=True)
    with tempfile.TemporaryDirectory(dir=target.parent) as tmp:
        tmp = Path(tmp)
        local = tmp / "remapped.nc"
        subprocess.run(["cdo", "-s", "-P", "2", "-f", "nc4", "-z", "zip_4",
                        f"remapnn,{GRID}", raw, local], check=True)
        if raw.name.startswith("multiple-transitions"):
            # LPJ-GUESS consumes transition Y-1 in year Y. ncrcat matches by name.
            hist = LPJ / "land_use/TCO95/multiple-transitions_input4MIPs_landState_CMIP_UofMD-landState-3-1-2_gn_0850-2023_TCO95.nc"
            subprocess.run(["ncks", "-d", "time,1171,1171", hist, tmp / "2021.nc"], check=True)
            subprocess.run(["ncrcat", tmp / "2021.nc", local, tmp / "joined.nc"], check=True)
            local = tmp / "joined.nc"
        with nc.Dataset(local) as ds:
            t = ds["time"]
            years = [dt.year for dt in nc.num2date(t[:], t.units, t.calendar)]
            if raw.name.startswith("multiple-transitions"):
                expected = np.arange(2021, 2100)
            else:
                expected = np.repeat(np.arange(2022, 2101), 1 if raw.name.startswith("multiple-") else 12)
            np.testing.assert_array_equal(years, expected)
            if ds["lon"].size != 40320:
                raise ValueError(f"{raw}: not TCO95")
        local.rename(target)


def stage(s, root, prepare=False, fetch=False):
    if prepare:
        link_common(root)
    missing = []
    raw = []
    for (url, folder), size in zip(sources(s), SIZES[s], strict=True):
        f = root / folder / url.rsplit("/", 1)[-1]
        if fetch:
            download(url, f, size)
        if not f.is_file() or f.stat().st_size != size:
            missing.append(f.name)
        elif folder == "source":
            raw.append(f)

    pop = root / f"fire/TCO95/annual_population_density_{s}.nc"
    table = root / f"{TABLE}_scen7-{s}.txt"
    if prepare and not pop.exists():
        with tempfile.TemporaryDirectory(dir=pop.parent) as tmp:
            tmpfile = Path(tmp) / pop.name
            population(s, tmpfile)
            tmpfile.rename(pop)
    if prepare and not table.exists():
        files = {f.name.split("_")[0]: f for f in raw}
        if "cfc12" in files and "sf6" in files:
            subprocess.run([sys.executable, Path(__file__).with_name("fesom_extend_transit_table.py"),
                            "--table", POOL / f"FESOM2/forcing/transit_tracers/{TABLE}.txt",
                            "--cfc12", files["cfc12"], "--sf6", files["sf6"],
                            "--co2", OIFS / f"ghg/ScenarioMIP/co2_input4MIPs_GHGConcentrations_ScenarioMIP_CR-{s}-1-1-0_gm_2022-2100.nc",
                            "--label", f"scen7-{s}", "--out", table], check=True)

    for f in raw:
        if f.name.startswith(("cfc12_", "sf6_")):
            continue
        folder = "land_use" if f.name.startswith("multiple-") else "ndep"
        name = f.stem.replace("2022-2099", "2021-2099") + "_TCO95.nc"
        target = root / folder / "TCO95" / name
        if prepare and not target.exists():
            remap(f, target)
        if not target.is_file():
            missing.append(name)
    for f in (pop, table, root / "fire/TCO95/simfire_monthly_ba.nc",
              root / "cmip7-data/strat_aer/CMIP7_stratospheric_aerosols_opt_EC_EARTH_historical-scenario_1750-2100_2-2-2_L91.nc"):
        if not f.is_file():
            missing.append(f.name)
    print(f"{s}: {len(missing)} missing or incomplete inputs", *missing, sep="\n  ")
    return not missing


if __name__ == "__main__":
    cli = argparse.ArgumentParser(description=__doc__)
    cli.add_argument("scenario", choices=RELEASES)
    cli.add_argument("--root", type=Path, default=Path("/albedo/work/user") / os.environ["USER"] / "input")
    cli.add_argument("--fetch", action="store_true", help="Download missing raw inputs; resume partial transfers")
    cli.add_argument("--prepare", action="store_true", help="Stage common files and remap available data (CDO, NCO)")
    args = cli.parse_args()
    directory = args.root / f"esm-scen7-{args.scenario}"
    if args.prepare or args.fetch:
        directory.mkdir(parents=True, exist_ok=True)
        with (directory / ".prepare.lock").open("a") as lock:
            fcntl.flock(lock, fcntl.LOCK_EX | fcntl.LOCK_NB)
            ok = stage(args.scenario, directory, args.prepare, args.fetch)
    else:
        ok = stage(args.scenario, directory)
    sys.exit(0 if ok else 1)
