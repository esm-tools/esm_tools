#!/usr/bin/env python3
"""Barystatic sea level from all coupled ice domains (sea_level_coupling).

Stage 1 of the sea-level coupling: one number for the whole ocean,
    delta_SL = - sum over domains of Delta V_af * rho_ice / rho_fresh_water / A_ocean,
where V_af is the ice volume that does not displace sea water ("above
flotation") and Delta is taken against the state at the start of the coupled
run. This is PISM's own sea_level_rise_potential (same V_af, same densities and
ocean area, and the same cells: thicker than PISM's
output.ice_free_thickness_standard), summed over every ice sheet, so
Antarctica sees Greenland's loss and the other way round. V_af is taken at the
fixed sea level of the start of the coupled run (the reference input), not at
the coupled sea level PISM runs with: a sea level change alone moves no ice
and must not count as a contribution (no feedback). While the coupled sea
level is 0 this equals PISM's sea_level_rise_potential (to 1e-14 m). Every PISM domain
gets the sum through PISM's sea level modifier
    -sea_level constant,delta_sl -ocean_delta_sl_file latest_sea_level_forcing.nc
(a time series of delta_SL in m on the domain's own time axis).

Subcommands
-----------
vaf      (ice side, pism2atmosphere) V_af of the chunk's input and restart
         -> <domain>/ice_sea_level.dat. The first one written also becomes
         <domain>/sea_level_reference.dat (the start of the coupled run).
init     (ice side, couple_in) the forcing file before any coupling: delta_SL
         = 0 at the time of the PISM input file, if there is no history yet.
         check: the history reaches the time of the PISM input file (else the
         AWI-ESM side did not update it).
combine  (AWI-ESM side, ice2echam) the sum over all domains, appended to each
         domain's history (one record per coupling, at the domain's own time
         of the end of the chunk; a rerun replaces its record), the forcing
         file rewritten from it, and a line in the global report.

PISM interpolates linearly between the records and keeps the last value
beyond the last record, so during a chunk PISM sees the value of the end of
the previous chunk: constant within the chunk, one chunk late.
"""

import argparse
import os
import sys

import numpy as np
from netCDF4 import Dataset

DAT_KEYS_FLOAT = ("time_start", "time_end", "vaf_start", "vaf_end", "rho_ice",
                  "rho_sea_water", "rho_fresh_water", "ocean_area", "sea_level_mean_end",
                  "grounded_area_end", "ice_free_thickness")


# ---------------------------------------------------------------------------
# small file helpers
# ---------------------------------------------------------------------------
def read_dat(path):
    out = {}
    with open(path) as handle:
        for line in handle:
            line = line.strip()
            if not line or line.startswith("#"):
                continue
            key, _, value = line.partition(" ")
            value = value.strip()
            if key in DAT_KEYS_FLOAT:
                value = float(value)
            elif key == "coupling_chunk_number":
                value = int(value)
            out[key] = value
    return out


def write_dat(path, values, header):
    tmp = path + ".tmp"
    with open(tmp, "w") as handle:
        handle.write("# " + header + "\n")
        for key, value in values.items():
            if isinstance(value, float):
                handle.write("%s %.17g\n" % (key, value))
            else:
                handle.write("%s %s\n" % (key, value))
    os.replace(tmp, path)


def read_history(path):
    """[(time, delta_SL, tag)] sorted by time."""
    rows = []
    if os.path.exists(path):
        with open(path) as handle:
            for line in handle:
                line = line.strip()
                if not line or line.startswith("#"):
                    continue
                parts = line.split()
                rows.append((float(parts[0]), float(parts[1]),
                             parts[2] if len(parts) > 2 else "-"))
    rows.sort(key=lambda row: row[0])
    return rows


def write_history(path, rows, units, calendar):
    tmp = path + ".tmp"
    with open(tmp, "w") as handle:
        handle.write("# time [%s, %s]  delta_SL [m]  written by\n" % (units, calendar))
        for time, value, tag in sorted(rows, key=lambda row: row[0]):
            handle.write("%.17g %.17g %s\n" % (time, value, tag))
    os.replace(tmp, path)


def upsert(rows, time, value, tag, tolerance):
    """Replace the record at `time` (a rerun of the same coupling) or add it."""
    kept = [row for row in rows if abs(row[0] - time) > tolerance]
    kept.append((time, value, tag))
    kept.sort(key=lambda row: row[0])
    return kept


def write_forcing(path, rows, units, calendar, variable="delta_SL"):
    """PISM's -ocean_delta_sl_file: delta_SL(time) in m."""
    tmp = path + ".tmp"
    with Dataset(tmp, "w") as nc:
        nc.createDimension("time", None)
        time = nc.createVariable("time", "f8", ("time",))
        time.units = units
        time.calendar = calendar
        time.axis = "T"
        time.long_name = "time"
        var = nc.createVariable(variable, "f8", ("time",))
        var.units = "m"
        var.long_name = "sea level change from all coupled ice sheets (barystatic)"
        time[:] = np.array([row[0] for row in rows])
        var[:] = np.array([row[1] for row in rows])
        nc.comment = ("utils/sea_level_barystatic.py: -sum(Delta V_af) * rho_ice / "
                      "rho_fresh_water / A_ocean over all ice domains, against the start "
                      "of the coupled run. One record per coupling at the end of the chunk.")
    os.replace(tmp, path)


# ---------------------------------------------------------------------------
# volume above flotation
# ---------------------------------------------------------------------------
def pism_constant(nc, names, default):
    if "pism_config" in nc.variables:
        conf = nc.variables["pism_config"]
        for name in names:
            if name in conf.ncattrs():
                return float(conf.getncattr(name))
    return float(default)


def ice_free_thickness(nc):
    """PISM's threshold for ice in its diagnostics (sea_level_rise_potential)."""
    return pism_constant(nc, ("output.ice_free_thickness_standard",), 10.0)


def last_record(var):
    data = var[:]
    if "time" in var.dimensions and data.ndim == 3:
        data = data[-1]
    return np.ma.filled(np.ma.asarray(data, dtype="f8"), 0.0)


def file_time(nc):
    if "time" not in nc.variables:
        return 0.0, "seconds since 1-1-1", "365_day"
    var = nc.variables["time"]
    values = np.atleast_1d(var[:])
    value = float(values[-1]) if values.size else 0.0
    return (value, getattr(var, "units", "seconds since 1-1-1"),
            getattr(var, "calendar", "365_day"))


def file_sea_level(nc, shape):
    """PISM's sea level in an open file (effective_sea_level_elevation), else 0."""
    for name in ("effective_sea_level_elevation", "sea_level"):
        if name in nc.variables:
            field = last_record(nc.variables[name])
            if field.shape == shape:
                return field
    return np.zeros(shape)


def reference_sea_level(path, shape):
    """The fixed sea level V_af is taken at: that of the reference input."""
    if not path:
        return None
    with Dataset(path) as nc:
        return file_sea_level(nc, shape)


def volume_above_flotation(path, sea_level_file=None):
    """V_af (m3), the time, grounded area and the mean sea level PISM used.

    V_af = sum over grounded cells of dx*dy*max(0, thk - max(0, sl - topg)*rho_w/rho_i),
    sl = the sea level of sea_level_file (the start of the coupled run, fixed),
    or of `path` itself without it. A coupled sea level change alone thus does
    not change V_af. Cell area dx*dy, the area PISM's mass budget uses. Only
    cells thicker than PISM's output.ice_free_thickness_standard (10 m) count,
    as in PISM's own sea_level_rise_potential.
    """
    with Dataset(path) as nc:
        thk = last_record(nc.variables["thk"])
        topg = last_record(nc.variables["topg"])
        own_sea_level = file_sea_level(nc, thk.shape)
        x = np.asarray(nc.variables["x"][:], dtype="f8")
        y = np.asarray(nc.variables["y"][:], dtype="f8")
        rho_i = pism_constant(nc, ("constants.ice.density", "ice_density"), 910.0)
        rho_w = pism_constant(nc, ("constants.sea_water.density", "sea_water_density"), 1028.0)
        rho_f = pism_constant(nc, ("constants.fresh_water.density", "fresh_water_density"), 1000.0)
        area_ocean = pism_constant(nc, ("constants.global_ocean_area",), 3.625e14)
        thin = ice_free_thickness(nc)
        time, units, calendar = file_time(nc)
    sea_level = reference_sea_level(sea_level_file, thk.shape)
    if sea_level is None:
        sea_level = own_sea_level
    cell_area = abs(float(np.mean(np.diff(x)))) * abs(float(np.mean(np.diff(y))))
    depth = np.maximum(sea_level - topg, 0.0)
    grounded = (thk > thin) & (thk * rho_i / rho_w >= depth)
    above = np.where(grounded, np.maximum(thk - depth * rho_w / rho_i, 0.0), 0.0)
    return {
        "vaf": float(above.sum() * cell_area),
        "time": time, "units": units, "calendar": calendar,
        "rho_ice": rho_i, "rho_sea_water": rho_w, "rho_fresh_water": rho_f, "ocean_area": area_ocean,
        "grounded_area": float(grounded.sum() * cell_area),
        "sea_level_mean": float(own_sea_level[thk > 0.0].mean()) if (thk > 0.0).any() else 0.0,
        "ice_free_thickness": thin,
    }


def cmd_vaf(args):
    # V_af at the sea level of the start of the coupled run: the reference's
    # input, or this chunk's input when it becomes (or is rerun as) the reference
    level_file = args.input
    if args.reference and os.path.exists(args.reference):
        ref = read_dat(args.reference)
        if ref.get("coupling_chunk") != args.chunk:
            level_file = ref.get("sea_level_of", ref.get("input", ""))
            if not os.path.exists(level_file):
                # this chunk's input carries the coupled sea level: using it
                # would bring the feedback back, so stop instead
                print("the start of the coupled run (%s, from %s) is not there: cannot take V_af "
                      "at the start's sea level" % (level_file, args.reference))
                return 2
    start = volume_above_flotation(args.input, level_file)
    end = volume_above_flotation(args.restart, level_file)
    values = {
        "coupling_chunk_number": int(args.chunk_number),
        "coupling_chunk": args.chunk,
        "time_units": end["units"],
        "calendar": end["calendar"],
        "time_start": start["time"],
        "time_end": end["time"],
        "vaf_start": start["vaf"],
        "vaf_end": end["vaf"],
        "rho_ice": end["rho_ice"],
        "rho_sea_water": end["rho_sea_water"],
        "rho_fresh_water": end["rho_fresh_water"],
        "ocean_area": end["ocean_area"],
        "grounded_area_end": end["grounded_area"],
        "ice_free_thickness": end["ice_free_thickness"],
        "sea_level_mean_end": end["sea_level_mean"],
        "input": os.path.abspath(args.input),
        "restart": os.path.abspath(args.restart),
        "sea_level_of": os.path.abspath(level_file),
    }
    write_dat(args.out, values, "ice volume above flotation (m3) of this chunk, sea_level_barystatic.py vaf")
    if args.reference:
        if os.path.exists(args.reference):
            ref = read_dat(args.reference)
            # a rerun of the coupling that wrote the reference writes it again
            if ref.get("coupling_chunk") == args.chunk:
                write_dat(args.reference, values, "start of the coupled run (first coupling)")
        else:
            write_dat(args.reference, values, "start of the coupled run (first coupling)")
        ref = read_dat(args.reference)
        print("V_af start of chunk %.6e m3, end %.6e m3, reference %.6e m3 (%s)"
              % (start["vaf"], end["vaf"], ref["vaf_start"], ref.get("coupling_chunk")))
    return 0


# ---------------------------------------------------------------------------
# ice side, couple_in
# ---------------------------------------------------------------------------
def cmd_init(args):
    """Start the history with delta_SL = 0 at the input's time, if empty."""
    rows = read_history(args.history)
    time, units, calendar = file_time(Dataset(args.input))
    if rows:
        print("sea level history has %d record(s); not starting a new one" % len(rows))
    else:
        rows = [(time, 0.0, "start")]
        write_history(args.history, rows, units, calendar)
        print("sea level history started: delta_SL = 0 m at time %.0f (%s)" % (time, units))
    if not os.path.exists(args.forcing):
        write_forcing(args.forcing, rows, units, calendar)
    return 0


def cmd_check(args):
    """The history must reach the input's time: the AWI-ESM side updated it."""
    rows = read_history(args.history)
    time, units, _ = file_time(Dataset(args.input))
    if not rows:
        print("no sea level history in %s" % args.history)
        return 1
    last = rows[-1][0]
    if last < time - args.tolerance:
        print("the sea level history ends at %.0f, the PISM input is at %.0f (%s):" % (last, time, units))
        print("the AWI-ESM side did not add the last coupling (general.sea_level_coupling?)")
        return 1
    print("sea level for this chunk: delta_SL = %.4f m (record at %.0f, input at %.0f)"
          % (rows[-1][1], last, time))
    return 0


# ---------------------------------------------------------------------------
# AWI-ESM side, ice2echam
# ---------------------------------------------------------------------------
def cmd_combine(args):
    domains = []
    for directory in args.domain_dirs:
        name = os.path.basename(os.path.normpath(directory)) or directory
        dat = os.path.join(directory, "ice_sea_level.dat")
        ref = os.path.join(directory, "sea_level_reference.dat")
        if not os.path.exists(dat) or not os.path.exists(ref):
            print("%s: no ice_sea_level.dat / sea_level_reference.dat in %s" % (name, directory))
            return 2
        domains.append((name, directory, read_dat(dat), read_dat(ref)))

    total = 0.0
    lines = []
    for name, directory, now, ref in domains:
        if args.expect_chunks:
            expected = dict(item.split("=", 1) for item in args.expect_chunks.split(","))
            if name in expected and str(now["coupling_chunk_number"]) != expected[name]:
                print("%s: ice_sea_level.dat is from run %s, ice_file_for_atmosphere.nc from run %s"
                      % (name, now["coupling_chunk_number"], expected[name]))
                return 3
        change = -(now["vaf_end"] - ref["vaf_start"]) * now["rho_ice"] / now["rho_fresh_water"] / now["ocean_area"]
        total += change
        lines.append((name, change, now))
    for name, change, now in lines:
        print("  %-12s Delta V_af %+.4e m3 -> %+.5f m" % (name, -change * now["ocean_area"] * now["rho_fresh_water"] / now["rho_ice"], change))
    print("  barystatic sea level change, all domains: %+.5f m" % total)

    for name, directory, now, ref in domains:
        history = os.path.join(directory, "sea_level_history.dat")
        rows = read_history(history)
        if not rows:
            rows = [(ref["time_start"], 0.0, "start")]
        rows = upsert(rows, now["time_end"], total, "awiesm_run_%s" % args.awiesm_chunk, args.tolerance)
        write_history(history, rows, now["time_units"], now["calendar"])
        write_forcing(os.path.join(directory, args.forcing_name), rows, now["time_units"], now["calendar"])

    if args.report:
        header = "# awiesm_run  barystatic_delta_SL_m  " + "  ".join(
            "%s_m" % name for name, _, _ in lines) + "\n"
        kept = []
        if os.path.exists(args.report):
            with open(args.report) as handle:
                kept = [line for line in handle
                        if not line.startswith("#") and line.split()[:1] != [str(args.awiesm_chunk)]]
        new = "%s  %+.6f  " % (args.awiesm_chunk, total) + "  ".join(
            "%+.6f" % change for _, change, _ in lines) + "\n"
        kept.append(new)
        kept.sort(key=lambda line: int(line.split()[0]) if line.split()[0].isdigit() else 0)
        with open(args.report + ".tmp", "w") as handle:
            handle.write(header)
            handle.writelines(kept)
        os.replace(args.report + ".tmp", args.report)
    return 0


def main(argv=None):
    parser = argparse.ArgumentParser(description=__doc__.split("\n")[0])
    sub = parser.add_subparsers(dest="command", required=True)

    p = sub.add_parser("vaf")
    p.add_argument("input", help="PISM file at the start of the chunk")
    p.add_argument("restart", help="PISM restart at the end of the chunk")
    p.add_argument("out", help="ice_sea_level.dat")
    p.add_argument("--reference", help="sea_level_reference.dat (written once)")
    p.add_argument("--chunk-number", default=0)
    p.add_argument("--chunk", default="-")
    p.set_defaults(func=cmd_vaf)

    p = sub.add_parser("init")
    p.add_argument("input", help="PISM input file of this chunk")
    p.add_argument("history")
    p.add_argument("forcing")
    p.set_defaults(func=cmd_init)

    p = sub.add_parser("check")
    p.add_argument("input")
    p.add_argument("history")
    p.add_argument("--tolerance", type=float, default=86400.0)
    p.set_defaults(func=cmd_check)

    p = sub.add_parser("combine")
    p.add_argument("domain_dirs", nargs="+")
    p.add_argument("--awiesm-chunk", default="0")
    p.add_argument("--forcing-name", default="latest_sea_level_forcing.nc")
    p.add_argument("--report")
    p.add_argument("--expect-chunks", default="", help="name=run,... from ice_file_for_atmosphere.nc")
    p.add_argument("--tolerance", type=float, default=86400.0)
    p.set_defaults(func=cmd_combine)

    args = parser.parse_args(argv)
    return args.func(args)


if __name__ == "__main__":
    sys.exit(main())
