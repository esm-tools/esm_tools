#!/usr/bin/env python3
"""Update packed JSBACH, veg, and optional yasso restarts after glacier/orography changes.

Operates directly on the 1-D ``landpoint`` arrays of the restart files (no
Fortran ``unpack``/``pack`` or CDO tile-splitting pipeline needed), keeping the
cold-start pioneer-tundra model of ``ice2echam`` while fixing:

  1. Tile layout independence: identifies glacier tiles and the pioneer
     grass/tundra tile from ``cover_type`` + ``lctlib.def`` instead of
     hard-coding 11 tiles, tile 1 = glacier, tile 7 = tundra, and ``1 - 1e-9``.
  2. Clean glacier advance: resets ``lai``, ``lai_max``, ``lai_layer``,
     ``veg_ratio``, ``veg_ratio_max``, ``rock_fract`` (= 1), ``laiMax_dyn``,
     ``LAI_previousDayMean``, ``LAI_yDayMean``, ``LAI_sum``, ``act_fpc``,
     ``pot_fpc``, ``bare_fpc`` (= 1), ``desert_fpc``, ``sum_green_bio_memory``,
     ``Cpool_*``, ``boxC_*``, ``max_green_bio``, ``fuel``, and (when present)
     Yasso ``YCpool_*``/``boxYC_*`` on newly glaciated cells.
  3. Consistent soil hydrology: updates ``layer_moisture`` from ``new_init``
     and recomputes root-zone ``soil_moisture`` and ``rel_soil_moisture`` from
     ``soil_layer_depth``, ``soil_depth``, ``root_depth`` and ``maxmoist``
     (clearing ``soil_ice_content`` on transitioned cells).
  4. Orography metadata sync: keeps ``elevation`` and ``orography_std_dev`` in
     the JSBACH restart aligned with ``new_init`` (JSBACH restores both from
     the restart on resumed runs).
  5. Always-on self-healing: runs even on chunks with zero glacier-mask flips,
     repairing pre-existing ice-free cells trapped with ``laiMax_dyn <= 1e-4``,
     ``rock_fract >= 1``, or newly repaired soil (``old soil_depth <= 0`` and
     ``new soil_depth > 0``).
  6. Post-update invariant checks: verifies cover closure, ``act_fpc + bare_fpc``
     closure, ``lai <= laiMax_dyn``, ``rock_fract`` bounds, and finiteness.

Usage:
    jsbach_update_restarts.py \\
        --jsbach-restart PATH \\
        --veg-restart PATH \\
        [--yasso-restart PATH] \\
        --old-init PATH \\
        --new-init PATH \\
        --lctlib PATH
"""

from __future__ import annotations

import argparse
import sys
from pathlib import Path

import numpy as np

try:
    from netCDF4 import Dataset
except ImportError:  # pragma: no cover
    sys.exit("jsbach_update_restarts.py: needs netCDF4 (module load python3)")


FRACT_SMALL = 1.0e-10
PIONEER_ACT_FPC = 0.05
LAI_NEGLIGIBLE = 1.0e-5
TRAPPED_LAI_MAX = 1.0e-4  # > LAI_negligible (1e-5), far below any vegetated MaxLAI
GLACIER_ROCK_TOL = 1.0e-6
CLOSURE_TOL = 1.0e-12


def read_lctlib(path: str | Path) -> dict[str, dict[int, float]]:
    """Parse LctNumber, MaxLAI, and classification flags from lctlib.def."""
    wanted = {
        "LctNumber",
        "MaxLAI",
        "LandcoverClass",
        "C4flag",
        "DYNAMIC_PFT",
        "WOODY_PFT",
        "ClumpinessFactor",
    }
    raw: dict[str, list[float]] = {}
    with open(path) as stream:
        for line in stream:
            parts = line.split("#", 1)[0].split()
            if not parts or parts[0] not in wanted:
                continue
            raw[parts[0]] = [float(p) for p in parts[1:]]

    if "MaxLAI" not in raw:
        sys.exit(f"jsbach_update_restarts.py: no MaxLAI line in {path}")
    maxlai_vals = raw["MaxLAI"]
    if "LctNumber" in raw:
        numbers = [int(round(v)) for v in raw["LctNumber"]]
    else:
        numbers = list(range(1, len(maxlai_vals) + 1))

    result: dict[str, dict[int, float]] = {}
    for key, vals in raw.items():
        if key == "LctNumber":
            continue
        if len(vals) != len(numbers):
            sys.exit(
                f"jsbach_update_restarts.py: {path}: {len(numbers)} LctNumber "
                f"but {len(vals)} {key} values"
            )
        result[key] = dict(zip(numbers, vals))
    return result


def glacier_lct_set(lct: dict[str, dict[int, float]]) -> set[int]:
    lclass = lct.get("LandcoverClass")
    if lclass:
        found = {n for n, cls in lclass.items() if int(round(cls)) == 1}
        if found:
            return found
    return {1}


def is_dynamic_pft(ct: int, lct: dict[str, dict[int, float]]) -> bool:
    dyn = lct.get("DYNAMIC_PFT")
    if dyn is not None:
        return int(round(dyn.get(ct, 0.0))) == 1
    return ct not in glacier_lct_set(lct) and lct["MaxLAI"].get(ct, 0.0) > 0.0


def choose_pioneer_tile(
    cell_cover_types: np.ndarray, lct: dict[str, dict[int, float]]
) -> int:
    """Pick the pioneer grass/tundra tile index for a deglaciated cell."""
    glaciers = glacier_lct_set(lct)
    lclass = lct.get("LandcoverClass", {})
    c4flag = lct.get("C4flag", {})
    dyn = lct.get("DYNAMIC_PFT", {})
    woody = lct.get("WOODY_PFT", {})
    maxlai = lct["MaxLAI"]
    types = [int(c) for c in cell_cover_types]

    # 1. C3 natural dynamic grass (LctNumber 12 in standard 21-LCT lctlib;
    #    tile 7 in 8/10/11-tile layouts, tile 8 in 9/12-tile layouts).
    for idx, ct in enumerate(types):
        if (
            ct not in glaciers
            and int(round(lclass.get(ct, -1))) == 4
            and int(round(c4flag.get(ct, 0))) == 0
            and int(round(dyn.get(ct, 1))) == 1
            and int(round(woody.get(ct, 0))) == 0
        ):
            return idx

    # 2. Any dynamic non-woody PFT.
    for idx, ct in enumerate(types):
        if (
            ct not in glaciers
            and int(round(dyn.get(ct, 0))) == 1
            and int(round(woody.get(ct, 1))) == 0
        ):
            return idx

    # 3. Natural grassland or explicit tundra (LctNumber 17).
    for idx, ct in enumerate(types):
        if ct not in glaciers and (int(round(lclass.get(ct, -1))) == 4 or ct == 17):
            return idx

    # 4. Any dynamic or vegetated non-glacier tile.
    for idx, ct in enumerate(types):
        if ct not in glaciers and (
            int(round(dyn.get(ct, 0))) == 1 or maxlai.get(ct, 0.0) > 0.0
        ):
            return idx

    sys.exit(
        f"jsbach_update_restarts.py: no vegetated pioneer tile in cover_type={types}"
    )


def _plain(arr) -> np.ndarray:
    return np.asarray(np.ma.filled(np.ma.asarray(arr, dtype=np.float64), np.nan))


def _same_lat_orientation(lat_a, lat_b, what: str) -> bool:
    if lat_a is None or lat_b is None:
        return True
    if lat_a.shape == lat_b.shape and np.allclose(lat_a, lat_b, atol=1.0e-6):
        return True
    if lat_a.shape == lat_b.shape and np.allclose(lat_a, lat_b[::-1], atol=1.0e-6):
        return False
    sys.exit(f"jsbach_update_restarts.py: latitudes of {what} do not match the restart")


def _extract_grid_field(
    ds: Dataset, name: str, ref_lat: np.ndarray | None, what: str
) -> np.ndarray:
    var = ds.variables[name]
    data = _plain(var[:])
    dims = list(var.dimensions)
    # Squeeze any singleton time/extra leading dims while keeping tiles/soil + lat/lon
    while data.ndim > 2 and dims[0] not in (
        "ntiles",
        "tiles",
        "soillev",
        "nsoil",
        "soil_layer",
        "belowsurface",
        "lat",
        "lon",
    ):
        if data.shape[0] != 1:
            sys.exit(
                f"jsbach_update_restarts.py: unexpected dimensions {var.dimensions} for {what}:{name}"
            )
        data = data[0]
        dims.pop(0)
    if dims[-2:] == ["lon", "lat"]:
        data = np.swapaxes(data, -2, -1)
    elif dims[-2:] != ["lat", "lon"]:
        sys.exit(
            f"jsbach_update_restarts.py: {what}:{name} does not end with (lat, lon): {var.dimensions}"
        )
    lat_i = _plain(ds.variables["lat"][:]) if "lat" in ds.variables else None
    if not _same_lat_orientation(ref_lat, lat_i, what):
        data = data[..., ::-1, :]
    return data


def _pack(field: np.ndarray, flat_lp: np.ndarray) -> np.ndarray:
    nlat, nlon = field.shape[-2:]
    leading = field.shape[:-2]
    return field.reshape(*leading, nlat * nlon)[..., flat_lp]


def _read_landpoint_mapping(ds: Dataset) -> tuple[np.ndarray, int, int, np.ndarray | None]:
    lat = _plain(ds.variables["lat"][:]) if "lat" in ds.variables else None
    if "lat" in ds.dimensions and "lon" in ds.dimensions:
        nlat = len(ds.dimensions["lat"])
        nlon = len(ds.dimensions["lon"])
    elif "landseamask" in ds.variables:
        nlat, nlon = ds.variables["landseamask"].shape[-2:]
    else:
        sys.exit("jsbach_update_restarts.py: JSBACH restart lacks lat/lon dimensions")

    if "landpoint" in ds.variables:
        lp = np.rint(_plain(ds.variables["landpoint"][:])).astype(np.int64) - 1
    elif "landseamask" in ds.variables:
        lsm = _plain(ds.variables["landseamask"][:])
        lp = np.flatnonzero(lsm.reshape(nlat * nlon) > 0.5).astype(np.int64)
    else:
        sys.exit(
            "jsbach_update_restarts.py: JSBACH restart lacks both landpoint and landseamask"
        )
    if lp.ndim != 1 or np.any(lp < 0) or np.any(lp >= nlat * nlon):
        sys.exit("jsbach_update_restarts.py: invalid landpoint indices in JSBACH restart")
    return lp, nlat, nlon, lat


def _compute_root_zone_moisture(
    layer_moisture: np.ndarray,
    soil_depth: np.ndarray,
    root_depth: np.ndarray,
    layer_thickness: np.ndarray,
) -> np.ndarray:
    """JSBACH 5-layer root-zone moisture from layer_moisture (mo_soil_hydrology.f90)."""
    top = np.concatenate([[0.0], np.cumsum(layer_thickness)[:-1]])[:, None]
    dz = layer_thickness[:, None]
    depth = np.maximum(soil_depth[None, :], 0.0)
    root = np.minimum(np.maximum(root_depth[None, :], 0.0), depth)
    dsoil = np.clip(depth - top, 0.0, dz)
    droot = np.clip(root - top, 0.0, dz)
    root_frac = np.divide(droot, dsoil, out=np.zeros_like(dsoil), where=dsoil > 0.0)
    return np.sum(layer_moisture * root_frac, axis=0)


def _is_carbon_or_biomass_var(name: str) -> bool:
    low = name.lower()
    return (
        low.startswith("cpool_")
        or low.startswith("boxc_")
        or low.startswith("box_cpools")
        or low in {"max_green_bio", "fuel"}
    )


def _is_yasso_pool_var(name: str) -> bool:
    low = name.lower()
    return low.startswith("ycpool_") or low.startswith("boxyc_")


def _zero_landpoints(var, mask: np.ndarray) -> None:
    if not mask.any() or "landpoint" not in var.dimensions:
        return
    axis = var.dimensions.index("landpoint")
    data = _plain(var[:])
    slc = [slice(None)] * data.ndim
    slc[axis] = mask
    data[tuple(slc)] = 0.0
    var[:] = data.astype(var.dtype)


def update_restarts(
    jsbach_restart: str | Path,
    veg_restart: str | Path,
    old_init: str | Path,
    new_init: str | Path,
    lctlib_path: str | Path,
    yasso_restart: str | Path | None = None,
) -> dict[str, int]:
    lct = read_lctlib(lctlib_path)
    maxlai_map = lct["MaxLAI"]
    glaciers = glacier_lct_set(lct)

    with Dataset(jsbach_restart, "r+") as js, Dataset(veg_restart, "r+") as veg, Dataset(
        old_init
    ) as oinit, Dataset(new_init) as ninit:
        flat_lp, nlat, nlon, ref_lat = _read_landpoint_mapping(js)
        nland = flat_lp.size
        if "landpoint" not in veg.dimensions or len(veg.dimensions["landpoint"]) != nland:
            sys.exit("jsbach_update_restarts.py: veg restart landpoint count differs from jsbach")
        if "landpoint" in veg.variables and "landpoint" in js.variables:
            if not np.array_equal(
                np.rint(_plain(veg.variables["landpoint"][:])),
                np.rint(_plain(js.variables["landpoint"][:])),
            ):
                sys.exit("jsbach_update_restarts.py: veg and jsbach landpoint mappings differ")

        old_glac = (
            np.nan_to_num(_pack(_extract_grid_field(oinit, "glac", ref_lat, str(old_init)), flat_lp), nan=0.0)
            > 0.5
        )
        new_glac = (
            np.nan_to_num(_pack(_extract_grid_field(ninit, "glac", ref_lat, str(new_init)), flat_lp), nan=0.0)
            > 0.5
        )
        to_glac = ~old_glac & new_glac
        to_land = old_glac & ~new_glac
        non_glac = ~new_glac

        soil_gained = np.zeros(nland, dtype=bool)
        if "soil_depth" in oinit.variables and "soil_depth" in ninit.variables:
            old_sdepth = np.nan_to_num(
                _pack(_extract_grid_field(oinit, "soil_depth", ref_lat, str(old_init)), flat_lp),
                nan=0.0,
            )
            new_sdepth = np.nan_to_num(
                _pack(_extract_grid_field(ninit, "soil_depth", ref_lat, str(new_init)), flat_lp),
                nan=0.0,
            )
            soil_gained = (~old_glac & ~new_glac) & ~(old_sdepth > 0.0) & (new_sdepth > 0.0)
        else:
            new_sdepth = (
                np.nan_to_num(
                    _pack(_extract_grid_field(ninit, "soil_depth", ref_lat, str(new_init)), flat_lp),
                    nan=0.0,
                )
                if "soil_depth" in ninit.variables
                else None
            )

        cover_type = np.rint(
            _pack(_extract_grid_field(ninit, "cover_type", ref_lat, str(new_init)), flat_lp)
        ).astype(int)
        ntiles = cover_type.shape[0]
        if "tiles" in js.dimensions and len(js.dimensions["tiles"]) != ntiles:
            sys.exit("jsbach_update_restarts.py: jsbach restart and init tile counts differ")
        if "tiles" in veg.dimensions and len(veg.dimensions["tiles"]) != ntiles:
            sys.exit("jsbach_update_restarts.py: veg restart and init tile counts differ")

        init_vrm = np.clip(
            _pack(_extract_grid_field(ninit, "veg_ratio_max", ref_lat, str(new_init)), flat_lp),
            FRACT_SMALL,
            1.0,
        )

        # Detect pre-existing non-glacier cells still trapped in glacier state.
        trapped_rock = np.zeros(nland, dtype=bool)
        if "rock_fract" in js.variables:
            rock_before = _plain(js.variables["rock_fract"][:])
            trapped_rock = non_glac & ~to_land & (rock_before >= 1.0 - GLACIER_ROCK_TOL)

        trapped_lai = np.zeros(nland, dtype=bool)
        if "laiMax_dyn" in veg.variables:
            laimax_before = _plain(veg.variables["laiMax_dyn"][:])
            trapped_lai = (
                non_glac & ~to_land & ~to_glac & np.all(laimax_before <= TRAPPED_LAI_MAX, axis=0)
            )

        # 1. Sync elevation & orography_std_dev in JSBACH restart (always checked).
        elev_updated = 0
        for field_name in ("elevation", "orography_std_dev"):
            if field_name in js.variables and field_name in ninit.variables:
                target = _pack(
                    _extract_grid_field(ninit, field_name, ref_lat, str(new_init)), flat_lp
                )
                current = _plain(js.variables[field_name][:])
                diff = np.isfinite(target) & (np.abs(current - target) > 1.0e-9)
                if diff.any():
                    updated = np.where(diff, target, current)
                    js.variables[field_name][:] = updated.astype(js.variables[field_name].dtype)
                    if field_name == "elevation":
                        elev_updated = int(diff.sum())

        # Precompute glacier tile and pioneer tile per transitioned cell.
        glacier_tile_for = {}
        for idx in np.flatnonzero(to_glac):
            matches = [t for t in range(ntiles) if int(cover_type[t, idx]) in glaciers]
            if not matches:
                sys.exit(
                    f"jsbach_update_restarts.py: new glacier landpoint {idx} has no glacier "
                    f"cover_type in {new_init} (cover_type={cover_type[:, idx].tolist()})"
                )
            glacier_tile_for[int(idx)] = matches[0]

        pioneer_tile_for = {}
        for idx in np.flatnonzero(to_land):
            pioneer_tile_for[int(idx)] = choose_pioneer_tile(cover_type[:, idx], lct)

        # 2. Update cover_fract and cover_fract_pot (cover_type-aware, any ntiles).
        if to_glac.any() or to_land.any():
            for name in ("cover_fract", "cover_fract_pot"):
                if name not in js.variables:
                    continue
                arr = _plain(js.variables[name][:])
                for idx, gtile in glacier_tile_for.items():
                    arr[:, idx] = 0.0
                    arr[gtile, idx] = 1.0
                for idx, ptile in pioneer_tile_for.items():
                    col = np.zeros(ntiles, dtype=np.float64)
                    non_glac_tiles = [
                        t for t in range(ntiles) if int(cover_type[t, idx]) not in glaciers
                    ]
                    other_tiles = [t for t in non_glac_tiles if t != ptile]
                    for t in other_tiles:
                        col[t] = FRACT_SMALL
                    col[ptile] = 1.0 - len(other_tiles) * FRACT_SMALL
                    arr[:, idx] = col
                js.variables[name][:] = arr.astype(js.variables[name].dtype)

        # 3. Update rock_fract and veg_ratio_max in JSBACH restart.
        reset_rock_and_desert = to_land | trapped_rock | soil_gained
        if "rock_fract" in js.variables and (to_glac.any() or reset_rock_and_desert.any()):
            rock = _plain(js.variables["rock_fract"][:])
            rock[to_glac] = 1.0
            rock[reset_rock_and_desert] = 0.0
            js.variables["rock_fract"][:] = rock.astype(js.variables["rock_fract"].dtype)

        if "veg_ratio_max" in js.variables and (to_glac.any() or reset_rock_and_desert.any()):
            vrm = _plain(js.variables["veg_ratio_max"][:])
            vrm[to_glac] = 0.0
            vrm[reset_rock_and_desert] = init_vrm[reset_rock_and_desert]
            js.variables["veg_ratio_max"][:] = vrm.astype(js.variables["veg_ratio_max"].dtype)

        lai_unlock = to_land | trapped_lai | soil_gained

        # 4. Reset LAI & veg_ratio on transitioned cells (and unlock lai_max on repaired cells).
        if to_glac.any() or to_land.any():
            if "veg_ratio" in js.variables:
                vr = _plain(js.variables["veg_ratio"][:])
                vr[:, to_glac] = 0.0
                vr[:, to_land] = 0.0
                js.variables["veg_ratio"][:] = vr.astype(js.variables["veg_ratio"].dtype)

            for name in ("lai", "lai_layer"):
                if name in js.variables:
                    _zero_landpoints(js.variables[name], to_glac | to_land)

        if "lai_max" in js.variables and (to_glac.any() or lai_unlock.any()):
            lmax = _plain(js.variables["lai_max"][:])
            lmax[:, to_glac] = 0.0
            for idx in np.flatnonzero(lai_unlock):
                for t in range(ntiles):
                    ct = int(cover_type[t, idx])
                    if ct in glaciers:
                        if to_land[idx]:
                            lmax[t, idx] = 0.0
                        continue
                    target_lmax = maxlai_map.get(ct, 0.0)
                    lmax[t, idx] = (
                        target_lmax if to_land[idx] else max(target_lmax, lmax[t, idx])
                    )
            js.variables["lai_max"][:] = lmax.astype(js.variables["lai_max"].dtype)

        # 5. Update soil hydrology (layer_moisture, soil_moisture, rel_soil_moisture, soil_ice_content).
        soil_cells = to_land | to_glac | soil_gained
        if soil_cells.any():
            maxmoist = (
                _pack(_extract_grid_field(ninit, "maxmoist", ref_lat, str(new_init)), flat_lp)
                if "maxmoist" in ninit.variables
                else None
            )
            root_store = None
            if (
                "layer_moisture" in js.variables
                and "layer_moist" in ninit.variables
                and "soil_layer_depth" in ninit.variables
                and new_sdepth is not None
                and "root_depth" in ninit.variables
            ):
                new_layer_moist = _pack(
                    _extract_grid_field(ninit, "layer_moist", ref_lat, str(new_init)), flat_lp
                )
                lmoist = _plain(js.variables["layer_moisture"][:])
                if lmoist.shape != new_layer_moist.shape:
                    sys.exit(
                        f"jsbach_update_restarts.py: layer_moisture {lmoist.shape} != "
                        f"init layer_moist {new_layer_moist.shape}"
                    )
                lmoist[:, soil_cells] = np.where(
                    new_glac[None, soil_cells], 0.0, np.nan_to_num(new_layer_moist[:, soil_cells], nan=0.0)
                )
                js.variables["layer_moisture"][:] = lmoist.astype(
                    js.variables["layer_moisture"].dtype
                )
                thickness = _plain(ninit.variables["soil_layer_depth"][:])
                rdepth = _pack(
                    _extract_grid_field(ninit, "root_depth", ref_lat, str(new_init)), flat_lp
                )
                root_store = _compute_root_zone_moisture(lmoist, new_sdepth, rdepth, thickness)
                root_store = np.where(new_glac, 0.0, root_store)
                if maxmoist is not None:
                    root_store = np.where(
                        maxmoist > 0.0, np.clip(root_store, 0.0, maxmoist), 0.0
                    )
            elif "layer_moisture" in js.variables and "layer_moist" in ninit.variables:
                new_layer_moist = _pack(
                    _extract_grid_field(ninit, "layer_moist", ref_lat, str(new_init)), flat_lp
                )
                lmoist = _plain(js.variables["layer_moisture"][:])
                lmoist[:, soil_cells] = np.where(
                    new_glac[None, soil_cells], 0.0, np.nan_to_num(new_layer_moist[:, soil_cells], nan=0.0)
                )
                js.variables["layer_moisture"][:] = lmoist.astype(
                    js.variables["layer_moisture"].dtype
                )
            elif "init_moist" in ninit.variables:
                init_moist = _pack(
                    _extract_grid_field(ninit, "init_moist", ref_lat, str(new_init)), flat_lp
                )
                root_store = np.where(new_glac, 0.0, np.nan_to_num(init_moist, nan=0.0))

            if root_store is not None and "soil_moisture" in js.variables:
                sm = _plain(js.variables["soil_moisture"][:])
                sm[..., soil_cells] = root_store[soil_cells]
                js.variables["soil_moisture"][:] = sm.astype(js.variables["soil_moisture"].dtype)

            if root_store is not None and maxmoist is not None and "rel_soil_moisture" in js.variables:
                rel = _plain(js.variables["rel_soil_moisture"][:])
                rel_new = np.divide(
                    root_store, maxmoist, out=np.zeros_like(root_store), where=(maxmoist > 0.0) & ~new_glac
                )
                rel[..., soil_cells] = np.clip(rel_new[soil_cells], 0.0, 1.0)
                js.variables["rel_soil_moisture"][:] = rel.astype(
                    js.variables["rel_soil_moisture"].dtype
                )

            if "soil_ice_content" in js.variables:
                _zero_landpoints(js.variables["soil_ice_content"], soil_cells)

        # 6. Update veg restart (FPC, desert memory, laiMax_dyn, LAI history, new-glacier carbon).
        repaired_non_glac = (trapped_rock | trapped_lai | soil_gained) & ~to_land & ~to_glac
        fpc_seeded_repaired = np.zeros(nland, dtype=bool)
        if to_glac.any() or to_land.any() or repaired_non_glac.any():
            if "act_fpc" in veg.variables and "bare_fpc" in veg.variables:
                act = _plain(veg.variables["act_fpc"][:])
                bare = _plain(veg.variables["bare_fpc"][:])
                fpc_changed = False
                if to_glac.any():
                    act[:, to_glac] = 0.0
                    bare[to_glac] = 1.0
                    fpc_changed = True
                for idx, ptile in pioneer_tile_for.items():
                    act[:, idx] = 0.0
                    if is_dynamic_pft(int(cover_type[ptile, idx]), lct):
                        act[ptile, idx] = PIONEER_ACT_FPC
                        bare[idx] = 1.0 - PIONEER_ACT_FPC
                    else:
                        bare[idx] = 1.0
                    fpc_changed = True
                for idx in np.flatnonzero(repaired_non_glac):
                    if float(np.sum(act[:, idx])) <= CLOSURE_TOL:
                        ptile = choose_pioneer_tile(cover_type[:, idx], lct)
                        act[:, idx] = 0.0
                        if is_dynamic_pft(int(cover_type[ptile, idx]), lct):
                            act[ptile, idx] = PIONEER_ACT_FPC
                            bare[idx] = 1.0 - PIONEER_ACT_FPC
                        else:
                            bare[idx] = 1.0
                        fpc_seeded_repaired[idx] = True
                        fpc_changed = True
                if fpc_changed:
                    veg.variables["act_fpc"][:] = act.astype(veg.variables["act_fpc"].dtype)
                    veg.variables["bare_fpc"][:] = bare.astype(veg.variables["bare_fpc"].dtype)

        if to_glac.any() or to_land.any():
            if "pot_fpc" in veg.variables and to_glac.any():
                _zero_landpoints(veg.variables["pot_fpc"], to_glac)

            for name in ("LAI_previousDayMean", "LAI_yDayMean", "LAI_sum"):
                if name in veg.variables:
                    _zero_landpoints(veg.variables[name], to_glac | to_land)

        if to_glac.any() or reset_rock_and_desert.any():
            if "desert_fpc" in veg.variables:
                desert = _plain(veg.variables["desert_fpc"][:])
                desert[to_glac] = 1.0 - 2.0 * np.finfo(np.float64).eps
                desert[reset_rock_and_desert] = np.clip(
                    1.0 - init_vrm[reset_rock_and_desert], 0.0, 1.0
                )
                veg.variables["desert_fpc"][:] = desert.astype(veg.variables["desert_fpc"].dtype)

            if "sum_green_bio_memory" in veg.variables:
                mem = _plain(veg.variables["sum_green_bio_memory"][:])
                mem[to_glac] = 0.0
                mem[reset_rock_and_desert] = init_vrm[reset_rock_and_desert]
                veg.variables["sum_green_bio_memory"][:] = mem.astype(
                    veg.variables["sum_green_bio_memory"].dtype
                )

        if "laiMax_dyn" in veg.variables and (to_glac.any() or lai_unlock.any()):
            laimax = _plain(veg.variables["laiMax_dyn"][:])
            laimax[:, to_glac] = LAI_NEGLIGIBLE
            unknown: set[int] = set()
            for idx in np.flatnonzero(lai_unlock):
                for t in range(ntiles):
                    ct = int(cover_type[t, idx])
                    if ct in glaciers:
                        continue
                    if ct not in maxlai_map:
                        unknown.add(ct)
                        continue
                    laimax[t, idx] = max(maxlai_map[ct], laimax[t, idx])
            if unknown:
                print(
                    f" ! cover types without MaxLAI in {lctlib_path}: {sorted(unknown)} "
                    "-> laiMax_dyn left unchanged there"
                )
            veg.variables["laiMax_dyn"][:] = laimax.astype(veg.variables["laiMax_dyn"].dtype)

        if to_glac.any():
            for name, var in veg.variables.items():
                if _is_carbon_or_biomass_var(name):
                    _zero_landpoints(var, to_glac)

        js.sync()
        veg.sync()

        # 7. Update optional Yasso restart (zero pools under new glaciers).
        yasso_vars_zeroed = 0
        if yasso_restart is not None and Path(yasso_restart).is_file() and to_glac.any():
            with Dataset(yasso_restart, "r+") as yasso:
                if (
                    "landpoint" not in yasso.dimensions
                    or len(yasso.dimensions["landpoint"]) != nland
                ):
                    sys.exit(
                        "jsbach_update_restarts.py: yasso restart landpoint count differs from jsbach"
                    )
                for name, var in yasso.variables.items():
                    if _is_yasso_pool_var(name) and "landpoint" in var.dimensions:
                        _zero_landpoints(var, to_glac)
                        yasso_vars_zeroed += 1
                yasso.sync()

        # 8. Post-update invariant checks.
        if to_glac.any() or to_land.any():
            for name in ("cover_fract", "cover_fract_pot"):
                if name in js.variables:
                    arr = _plain(js.variables[name][:])
                    if not np.all(np.isfinite(arr)):
                        sys.exit(f"jsbach_update_restarts.py: non-finite values in {name}")
                    err = float(np.max(np.abs(np.sum(arr, axis=0) - 1.0)))
                    if err > CLOSURE_TOL:
                        sys.exit(
                            f"jsbach_update_restarts.py: {name} closure error {err:.3e} > {CLOSURE_TOL}"
                        )

        if "act_fpc" in veg.variables and "bare_fpc" in veg.variables:
            act = _plain(veg.variables["act_fpc"][:])
            bare = _plain(veg.variables["bare_fpc"][:])
            touched = to_glac | to_land | fpc_seeded_repaired
            if touched.any():
                err = float(np.max(np.abs(np.sum(act[:, touched], axis=0) + bare[touched] - 1.0)))
                if err > CLOSURE_TOL:
                    sys.exit(
                        f"jsbach_update_restarts.py: act_fpc + bare_fpc closure error {err:.3e}"
                    )

        if "lai" in js.variables and "laiMax_dyn" in veg.variables:
            lai_now = _plain(js.variables["lai"][:])
            laimax_now = _plain(veg.variables["laiMax_dyn"][:])
            excess = float(np.nanmax(lai_now - laimax_now))
            if excess > CLOSURE_TOL:
                sys.exit(
                    f"jsbach_update_restarts.py: LAI exceeds laiMax_dyn by {excess:.3e} after update"
                )

        if "rock_fract" in js.variables:
            rock_now = _plain(js.variables["rock_fract"][:])
            if reset_rock_and_desert.any() and np.any(rock_now[reset_rock_and_desert] >= 1.0):
                sys.exit("jsbach_update_restarts.py: deglaciated/repaired cell still has rock_fract >= 1")
            if to_glac.any() and np.any(np.abs(rock_now[to_glac] - 1.0) > CLOSURE_TOL):
                sys.exit("jsbach_update_restarts.py: new glacier cell does not have rock_fract == 1")

    stats = {
        "new_glacier": int(to_glac.sum()),
        "deglaciated": int(to_land.sum()),
        "soil_gained": int(soil_gained.sum()),
        "trapped_lai": int(trapped_lai.sum()),
        "trapped_rock": int(trapped_rock.sum()),
        "elev_updated": elev_updated,
        "yasso_vars_zeroed": yasso_vars_zeroed,
    }
    print(
        " * JSBACH/veg restarts updated:"
        f" {stats['new_glacier']} new glacier,"
        f" {stats['deglaciated']} deglaciated,"
        f" {stats['soil_gained']} soil-gained,"
        f" {stats['trapped_lai']} trapped-LAI,"
        f" {stats['trapped_rock']} trapped-rock,"
        f" {stats['elev_updated']} elevation-synced"
        + (f", {stats['yasso_vars_zeroed']} Yasso pool vars cleared" if stats["yasso_vars_zeroed"] else "")
    )
    return stats


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(
        description=__doc__,
        formatter_class=argparse.RawDescriptionHelpFormatter,
    )
    parser.add_argument("--jsbach-restart", required=True)
    parser.add_argument("--veg-restart", required=True)
    parser.add_argument("--yasso-restart", default=None)
    parser.add_argument("--old-init", required=True)
    parser.add_argument("--new-init", required=True)
    parser.add_argument("--lctlib", required=True)
    args = parser.parse_args(argv)
    update_restarts(
        jsbach_restart=args.jsbach_restart,
        veg_restart=args.veg_restart,
        old_init=args.old_init,
        new_init=args.new_init,
        lctlib_path=args.lctlib,
        yasso_restart=args.yasso_restart,
    )
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
