#!/usr/bin/env python3
"""Keep the HD reservoirs draining after the river routes changed.

Usage: hd_fold_restart.py HDRESTART HDPARA

HD's riverflow cascade (mo_hydrology, kasglob) passes water through the slots
FRFMEM1 .. FRFMEM<NINT(ARF_N)> of a cell. Water in a slot above the cell's
current NINT(ARF_N) is never touched again: it stays in the restart and never
reaches the ocean. When new routes lower ARF_N, the water of those slots is
moved into slot NINT(ARF_N) of the same cell (slot 1 where NINT(ARF_N) is 0),
so the cell's storage is unchanged and drains again. The same for the
overland-flow reservoir FLFMEM where NINT(ALF_N) is 0 is not possible (it has
one slot); that volume is only reported.

HDRESTART is rewritten in place (through a temporary file). Running it twice
changes nothing the second time. Prints the volumes moved (m3).
"""
import os
import shutil
import sys

import numpy as np
import netCDF4


def main():
    if len(sys.argv) != 3:
        print(__doc__)
        return 1
    rst, para = sys.argv[1], sys.argv[2]
    with netCDF4.Dataset(para) as p:
        flag = p["FLAG"][:] > 0.5
        # Fortran NINT rounds halves away from zero (numpy's rint to even)
        nn = np.floor(np.ma.filled(p["ARF_N"][:], 0) + 0.5).astype(int)
        nl = np.floor(np.ma.filled(p["ALF_N"][:], 0) + 0.5).astype(int)
    tmp = rst + ".fold.tmp"
    shutil.copy2(rst, tmp)
    with netCDF4.Dataset(tmp, "a") as r:
        names = sorted([v for v in r.variables if v.startswith("FRFMEM")],
                       key=lambda v: int(v[6:]))
        mem = np.stack([np.ma.filled(r[v][:], 0.0) for v in names])
        if mem.shape[1:] != flag.shape:
            print(f"hd_fold_restart: {rst} and {para} are not on the same grid", file=sys.stderr)
            os.remove(tmp)
            return 3
        nslot = len(names)
        target = np.clip(nn, 1, nslot)
        j = np.arange(1, nslot + 1)[:, None, None]
        above = (j > target) & (mem != 0)
        moved = np.where(above, mem, 0.0)
        total_before = mem.sum()
        add = moved.sum(axis=0)
        mem = np.where(above, 0.0, mem)
        for k in range(nslot):
            mem[k] += np.where(target == k + 1, add, 0.0)
        for k, v in enumerate(names):
            r[v][:] = mem[k]
        still = mem[0][flag & (nn == 0)].sum()
        flf = np.ma.filled(r["FLFMEM"][:], 0.0)[flag & (nl == 0)].sum() if "FLFMEM" in r.variables else 0.0
        if abs(mem.sum() - total_before) > 1e-9 * max(abs(total_before), 1.0):
            print("hd_fold_restart: storage not conserved", file=sys.stderr)
            os.remove(tmp)
            return 2
    os.replace(tmp, rst)
    print(f"riverflow water moved into the active slots: {add.sum():.6g} m3 in {int((add != 0).sum())} cells "
          f"(of {total_before:.6g} m3 in the cascade)")
    print(f"not drained (cells without riverflow reservoir): riverflow {still:.6g} m3, overland flow {flf:.6g} m3")
    return 0


if __name__ == "__main__":
    sys.exit(main())
