#!/usr/bin/env python3
"""Build the HD parameter file for the current ice sheets from DynamicHD output.

Usage:
    hd_merge_changed_catchments.py MODE START TOOL_BASE TOOL_NEW OUT [--report FILE]
                                   [--max-flag-diff FRAC]

MODE        full | changed_catchments
START       the hdpara.nc the experiment started with (FLAG and ocean cells
            are always taken from it)
TOOL_BASE   DynamicHD output for the reference orography (no ice-sheet change)
TOOL_NEW    DynamicHD output for the current orography
OUT         the merged hdpara file

changed_catchments
    Changed cells are land cells where FDIR differs between TOOL_BASE and
    TOOL_NEW. Comparing the tool with itself keeps START's own differences to
    the tool (hand-edited routes, other algorithm) out of "changed". The
    replaced region S is the union of TOOL_NEW catchments that contain a
    changed cell or a cell of a TOOL_BASE catchment that contains one. S
    consists of whole TOOL_NEW catchments, so a path inside S stays inside S
    and ends at a TOOL_NEW mouth; a START path outside S either ends as in
    START or enters S. No loop can form. In S every routing variable comes from
    TOOL_NEW, elsewhere from START.

full
    S is every land cell: TOOL_NEW replaces the routing completely. Only for a
    START that DynamicHD itself made.

FLAG is never changed. Cells where TOOL_NEW's FLAG differs from START's keep
START's values. More than --max-flag-diff (fraction of land cells, default
0.001) such cells means the tool did not get START's land-sea mask: exit 3.

Checks on OUT (exit 2 if one fails), the same as HD's own
hydrology_slm_invariants plus routing:
    * land FDIR in 1..9, ocean FDIR in {-1, 0, 5}
    * ARF_N, ALF_N >= 0.5 on land unless FDIR == 5, and 0 on ocean
    * AGF_K == 0 where FDIR == 5
    * every land cell drains to an ocean cell or an internal sink (FDIR 5),
      no loops, no flow off the grid
"""
import argparse
import sys

import numpy as np
import netCDF4

ROUTING_VARS = ["FDIR", "ALF_K", "ALF_N", "ARF_K", "ARF_N", "AGF_K", "FILNEW", "FIBNEW"]


def read(path):
    with netCDF4.Dataset(path) as ds:
        out = {}
        for v in ["FLAG", "AREA"] + ROUTING_VARS:
            if v in ds.variables:
                out[v] = np.ma.filled(ds.variables[v][:].astype(np.float64), np.nan)
        out["lat"] = ds.variables["lat"][:]
    return out


def downstream(fdir, flag):
    """Flat index of the downstream cell; -1 for terminal cells (ocean, sink)."""
    nlat, nlon = fdir.shape
    d = np.nan_to_num(fdir, nan=-1).astype(int)
    land = (flag > 0.5) & (d >= 1) & (d <= 9) & (d != 5)
    jb, jl = np.indices(fdir.shape)
    # HD's convention (mo_hydrology, routing): rows run north to south
    ib = 1 - (d - 1) // 3
    il = (d - 1) % 3 - 1
    jbn = jb + ib
    jln = (jl + il) % nlon
    off = land & ((jbn < 0) | (jbn >= nlat))
    nxt = np.where(land & ~off, jbn * nlon + jln, -1).ravel()
    return nxt, off.ravel()


def terminals(nxt):
    """Terminal cell of every cell (pointer jumping); -2 where a loop is found."""
    n = nxt.size
    idx = np.arange(n)
    term = np.where(nxt < 0, idx, nxt)
    for _ in range(64):            # pointer jumping: 2**64 steps cover any path
        nxt2 = term[term]
        if np.array_equal(nxt2, term):
            break
        term = nxt2
    # cells whose terminal is not terminal are on (or lead into) a loop
    looped = nxt[term] >= 0
    term = np.where(looped, -2, term)
    return term


def check(res, report):
    ok = True
    flag, fdir = res["FLAG"], res["FDIR"]
    land, ocean = flag > 0.5, flag <= 0.5
    d = np.nan_to_num(fdir, nan=-99)
    bad = land & ~np.isin(d, np.arange(1, 10))
    bad |= ocean & ~np.isin(d, [-1, 0, 5])
    if bad.any():
        report.append(f"FAIL FLAG/FDIR mismatch on {int(bad.sum())} cells")
        ok = False
    for v in ["ARF_N", "ALF_N"]:
        if v in res:
            b = (land & (res[v] < 0.5) & (d != 5)) | (ocean & (res[v] > 0.5))
            if b.any():
                report.append(f"FAIL {v} does not match FLAG on {int(b.sum())} cells")
                ok = False
    if "AGF_K" in res:
        b = (d == 5) & (res["AGF_K"] > 0)
        if b.any():
            report.append(f"FAIL baseflow over internal sinks on {int(b.sum())} cells")
            ok = False
    nxt, off = downstream(fdir, flag)
    if off.any():
        report.append(f"FAIL {int(off.sum())} cells drain off the grid")
        ok = False
    term = terminals(nxt)
    nloop = int((term == -2).sum())
    if nloop:
        report.append(f"FAIL {nloop} land cells drain into a loop")
        ok = False
    return ok, term


def main():
    p = argparse.ArgumentParser(description=__doc__.split("\n")[0])
    p.add_argument("mode", choices=["full", "changed_catchments"])
    p.add_argument("start")
    p.add_argument("tool_base")
    p.add_argument("tool_new")
    p.add_argument("out")
    p.add_argument("--report")
    p.add_argument("--max-flag-diff", type=float, default=0.001)
    a = p.parse_args()

    start, base, new = read(a.start), read(a.tool_base), read(a.tool_new)
    rep = []
    if not np.allclose(start["lat"], new["lat"]) or start["FLAG"].shape != new["FLAG"].shape:
        print("hd_merge: START and TOOL_NEW are not on the same grid", file=sys.stderr)
        return 3
    land = start["FLAG"] > 0.5
    flag_same = (start["FLAG"] > 0.5) == (new["FLAG"] > 0.5)
    nflag = int((~flag_same).sum())
    rep.append(f"FLAG of the tool differs from the start file on {nflag} cells "
               f"({nflag / land.sum():.5f} of land)")
    if nflag / land.sum() > a.max_flag_diff:
        rep.append("FAIL the tool did not get the start file's land-sea mask")
        print("\n".join(rep))
        if a.report:
            open(a.report, "w").write("\n".join(rep) + "\n")
        return 3

    nxt_new, _ = downstream(new["FDIR"], new["FLAG"])
    term_new = terminals(nxt_new)
    if a.mode == "full":
        S = land & flag_same
        nchg = int(S.sum())
        rep.append(f"mode full: routing of all {nchg} land cells from the tool")
    else:
        nxt_base, _ = downstream(base["FDIR"], base["FLAG"])
        term_base = terminals(nxt_base)
        both = land & (base["FLAG"] > 0.5) & (new["FLAG"] > 0.5)
        chg = both & (np.nan_to_num(base["FDIR"]) != np.nan_to_num(new["FDIR"]))
        nchg = int(chg.sum())
        tb, tn = term_base.reshape(land.shape), term_new.reshape(land.shape)
        base_labels = np.unique(tb[chg])
        in_base_c = np.isin(tb, base_labels) & both
        new_labels = np.unique(np.concatenate([tn[chg], tn[in_base_c]]))
        new_labels = new_labels[new_labels >= 0]
        S = np.isin(tn, new_labels) & land & flag_same
        rep.append(f"mode changed_catchments: {nchg} land cells with a changed direction")
        rep.append(f"  catchments replaced: {new_labels.size} (tool), cells: {int(S.sum())} "
                   f"of {int(land.sum())} land cells")
    a_all = np.broadcast_to(start["AREA"].reshape(land.shape[0], -1), land.shape) \
        if "AREA" in start else np.ones(land.shape)
    rep.append(f"  area replaced: {a_all[S].sum() / 1e12:.2f} million km2 "
               f"({a_all[S].sum() / a_all[land].sum():.4f} of the land)")

    res = {k: v.copy() for k, v in start.items()}
    for v in ROUTING_VARS:
        if v in start and v in new:
            res[v][S] = new[v][S]

    ok, term_out = check(res, rep)
    # where the water of each land cell now reaches the ocean
    nxt_start, _ = downstream(start["FDIR"], start["FLAG"])
    term_start = terminals(nxt_start)
    # AREA is stored per latitude (lat, 1) in the HD files
    area = np.broadcast_to(start["AREA"].reshape(land.shape[0], -1), land.shape).ravel() \
        if "AREA" in start else np.ones(land.size)
    moved = land.ravel() & (term_out != term_start)
    rep.append(f"land area whose outlet moved: {area[moved].sum() / area[land.ravel()].sum():.4f} "
               f"of the land ({int(moved.sum())} cells)")
    if moved.any():
        labs, inv = np.unique(term_out[moved], return_inverse=True)
        sums = np.bincount(inv, weights=area[moved])
        k = int(np.argmax(sums))
        jb, jl = divmod(int(labs[k]), land.shape[1])
        rep.append(f"largest catchment with a moved outlet: {sums[k] / 1e6:.0f} km2 "
                   f"(new outlet at row {jb}, column {jl})")
    rep.append("checks: " + ("passed" if ok else "FAILED"))

    with netCDF4.Dataset(a.start) as src, netCDF4.Dataset(a.out, "w") as dst:
        dst.setncatts(src.__dict__)
        for name, dim in src.dimensions.items():
            dst.createDimension(name, None if dim.isunlimited() else len(dim))
        for name, var in src.variables.items():
            fill = getattr(var, "_FillValue", None)
            out = dst.createVariable(name, var.datatype, var.dimensions, fill_value=fill)
            out.setncatts({k: var.getncattr(k) for k in var.ncattrs() if k != "_FillValue"})
            if name in ROUTING_VARS:
                out[:] = res[name]
            else:
                out[:] = var[:]
        dst.hd_update_mode = a.mode
        dst.hd_update_tool_base = a.tool_base
        dst.hd_update_tool_new = a.tool_new
        dst.hd_update_cells_replaced = int(S.sum())

    print("\n".join(rep))
    if a.report:
        open(a.report, "w").write("\n".join(rep) + "\n")
    return 0 if ok else 2


if __name__ == "__main__":
    sys.exit(main())
