#!/usr/bin/env python3
"""The part of a regional PISM domain that is the ice sheet's own land.

A rectangular domain around an ice sheet also cuts into its neighbours: the
5 km Greenland grid reaches Iceland's Westfjords, Svalbard and Baffin Island.
Land there is not Greenland, and it lies on the domain's edge. Two things go
wrong if the coupling treats it as Greenland:

* OASIS fills every target cell of an ice-grid -> atmosphere/runoff map, also
  those far outside the domain, from the domain's EDGE cells (measured on the
  ismg -> RnfA and ismg -> A096 weights: all far links come from the edge).
  dEBM2 runoff on an edge cell would be copied into ~30 000 runoff-mapper
  cells around the globe.
* Its runoff lands in another runoff basin, where the atmosphere's own runoff
  is kept, so it would be counted twice.

So the region is the land that is NOT connected (4-neighbour, over land and
ice) to the domain edge. For Greenland that is Greenland itself and its
islands; Iceland, Svalbard and Baffin pieces are dropped. A domain whose edge
is all ocean (antarct_cr) loses nothing.

As a module: edge_connected(land) and region(land).
As a tool, for the PISM surface forcing mask:
  region_mask.py apply <mask.nc> <state.nc>
      sets the first data variable (not lat/lon) of mask.nc to 0 on land connected to the edge;
      land = thk > 1 m or topg > 0 in the last record of state.nc
"""
import sys

import numpy as np


def edge_connected(land: np.ndarray) -> np.ndarray:
    """Land cells 4-connected to the domain edge."""
    land = np.asarray(land, dtype=bool)
    seed = np.zeros_like(land)
    seed[0, :] = land[0, :]
    seed[-1, :] = land[-1, :]
    seed[:, 0] |= land[:, 0]
    seed[:, -1] |= land[:, -1]
    reached = seed
    while True:
        grown = reached.copy()
        grown[1:, :] |= reached[:-1, :]
        grown[:-1, :] |= reached[1:, :]
        grown[:, 1:] |= reached[:, :-1]
        grown[:, :-1] |= reached[:, 1:]
        grown &= land
        if np.array_equal(grown, reached):
            return reached
        reached = grown


def region(land: np.ndarray) -> np.ndarray:
    """Land cells that belong to the ice sheet's own region."""
    land = np.asarray(land, dtype=bool)
    return land & ~edge_connected(land)


def _apply(mask_path: str, state_path: str) -> None:
    import netCDF4 as nc

    with nc.Dataset(state_path) as ds:
        def last(name):
            v = np.ma.filled(np.asarray(ds[name][:], dtype=np.float64), 0.0)
            return v[-1] if v.ndim == 3 else v
        # thk > 1 m, not > 0: PISM leaves ~1e-14 m films on open ocean, which
        # could link the ice sheet itself to the edge
        land = (last("thk") > 1.0) | (last("topg") > 0.0)
    drop = edge_connected(land)
    with nc.Dataset(mask_path, "a") as ds:
        # the mask field: the first variable on the ice-sheet grid (last two
        # dimensions as the state's) that is not a coordinate. Not just the
        # first 2-d one: cdo puts time_bnds (time, bnds) first (grtest3 chunks
        # 2-3 stopped here, and PISM kept the previous chunk's forcing).
        coords = {"lat", "lon", "lat_bnds", "lon_bnds", "x", "y", "time", "time_bnds"}
        names = [n for n, v in ds.variables.items()
                 if n not in coords and v.ndim >= 2 and tuple(v.shape[-2:]) == drop.shape]
        if not names:
            raise SystemExit(f"region_mask: no variable of shape (..., {drop.shape[0]}, "
                             f"{drop.shape[1]}) in {mask_path} (grid of {state_path})")
        name = names[0]
        v = ds[name]
        data = np.asarray(v[:])
        data[..., drop] = 0.0
        v[:] = data
    print(f"region_mask: {int(drop.sum())} land cells connected to the domain edge "
          f"set to 0 in {mask_path}:{name}")


if __name__ == "__main__":
    if len(sys.argv) != 4 or sys.argv[1] != "apply":
        raise SystemExit(__doc__)
    _apply(sys.argv[2], sys.argv[3])
