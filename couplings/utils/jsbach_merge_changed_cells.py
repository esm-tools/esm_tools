#!/usr/bin/env python3
"""Take a regenerated JSBACH init file only where the land surface changed.

ice2echam regenerates the JSBACH init file from the pool's present-day maps
(jsbach_init_file, cover types of one reference year) and the new glacier
mask. Used as a whole, that file also replaces the land surface everywhere
else, which in a paleo run means present-day cover types, soils and lakes
outside the ice sheets.

This script keeps the current init file and merges from REGENERATED:
  1. Every variable whose last two dimensions are (lat, lon) on cells whose
     glacier mask changed (all tiles, layers and months).
  2. Optionally (--orog-mask), ``elevation`` and ``orography_std_dev`` where
     the surface height changed even if the glacier mask did not flip.
  3. Static soil parameters on pre-existing non-glacier land cells that still
     carry ``soil_depth <= 0`` (e.g. from an earlier run or mismatched init)
     whenever REGENERATED supplies positive soil depth there.

Usage:
    jsbach_merge_changed_cells.py CURRENT REGENERATED OUT [--mask-var glac] [--orog-mask MASK]

OUT may not be one of the inputs.
"""

import argparse
import shutil
import sys

import numpy as np

try:
    from netCDF4 import Dataset
except ImportError:  # pragma: no cover
    sys.exit("jsbach_merge_changed_cells.py: needs netCDF4 (module load python3)")


SOIL_FIELDS = (
    "fao",
    "maxmoist",
    "init_moist",
    "soil_depth",
    "soil_porosity",
    "pore_size_index",
    "soil_field_cap",
    "heat_capacity",
    "heat_conductivity",
    "moisture_pot",
    "hyd_cond_sat",
    "wilting_point",
    "bclapp",
    "root_depth",
    "layer_moist",
)

OROG_FIELDS = ("elevation", "orography_std_dev")


def _same_lat_orientation(lat_a, lat_b, what):
    if lat_a is None or lat_b is None:
        return True
    if lat_a.shape == lat_b.shape and np.allclose(lat_a, lat_b, atol=1e-6):
        return True
    if lat_a.shape == lat_b.shape and np.allclose(lat_a, lat_b[::-1], atol=1e-6):
        return False
    sys.exit(f" !!! latitudes of {what} do not match the JSBACH init grid")


def _read_mask_2d(path, expected_shape, ref_lat):
    with Dataset(path) as ds:
        lat_m = np.asarray(ds.variables["lat"][:]) if "lat" in ds.variables else None
        for name, var in ds.variables.items():
            if var.ndim >= 2 and name not in ("lat", "lon", "lat_bnds", "lon_bnds"):
                field = np.nan_to_num(
                    np.squeeze(np.ma.filled(np.ma.asarray(var[:], dtype="f8"), 0.0)),
                    nan=0.0,
                )
                if field.shape != expected_shape:
                    sys.exit(
                        f" !!! {path}:{name} shape {field.shape} does not match {expected_shape}"
                    )
                if not _same_lat_orientation(ref_lat, lat_m, path):
                    field = field[::-1, :]
                return field > 0.5
    sys.exit(f" !!! no 2-D mask variable found in {path}")


def main(argv):
    parser = argparse.ArgumentParser(
        description=__doc__,
        formatter_class=argparse.RawDescriptionHelpFormatter,
    )
    parser.add_argument("current")
    parser.add_argument("regenerated")
    parser.add_argument("out")
    parser.add_argument("--mask-var", default="glac")
    parser.add_argument(
        "--orog-mask",
        default=None,
        help="Optional 2-D mask (>0.5) where elevation and orography_std_dev are also synced",
    )
    args = parser.parse_args(argv)

    shutil.copyfile(args.current, args.out)
    with Dataset(args.regenerated) as new, Dataset(args.out, "r+") as out:
        for ds, name in ((new, args.regenerated), (out, args.current)):
            if args.mask_var not in ds.variables:
                sys.exit(f" !!! no {args.mask_var} in {name}")
        ref_lat = np.asarray(out.variables["lat"][:]) if "lat" in out.variables else None
        new_lat = np.asarray(new.variables["lat"][:]) if "lat" in new.variables else None
        if not _same_lat_orientation(ref_lat, new_lat, args.regenerated):
            sys.exit(
                f" !!! {args.regenerated} has reversed latitudes relative to {args.current}"
            )

        old_glac = np.nan_to_num(np.ma.filled(out[args.mask_var][:], 0.0), nan=0.0) > 0.5
        new_glac = np.nan_to_num(np.ma.filled(new[args.mask_var][:], 0.0), nan=0.0) > 0.5
        if old_glac.shape != new_glac.shape:
            sys.exit(
                f" !!! {args.mask_var}: {old_glac.shape} in {args.current},"
                f" {new_glac.shape} in {args.regenerated} (different grids)"
            )
        changed = old_glac != new_glac
        spatial = out[args.mask_var].dimensions[-2:]

        orog_mask = np.zeros_like(changed)
        if args.orog_mask:
            orog_mask = _read_mask_2d(args.orog_mask, old_glac.shape, ref_lat) & ~changed

        missing_soil = np.zeros_like(changed)
        land_var = next((v for v in ("slm", "SLM", "landseamask") if v in out.variables), None)
        if land_var and "soil_depth" in out.variables and "soil_depth" in new.variables:
            land = np.nan_to_num(np.ma.filled(out[land_var][:], 0.0), nan=0.0) > 0.5
            old_depth = np.nan_to_num(np.ma.filled(out["soil_depth"][:], 0.0), nan=0.0)
            new_depth = np.nan_to_num(np.ma.filled(new["soil_depth"][:], 0.0), nan=0.0)
            missing_soil = (
                land & ~new_glac & ~changed & ~(old_depth > 0.0) & (new_depth > 0.0)
            )

        taken = []
        soil_taken = []
        orog_taken = []
        for name, var in out.variables.items():
            if var.dimensions[-2:] != spatial or name not in new.variables:
                continue
            if new[name].shape != var.shape:
                sys.exit(
                    f" !!! {name}: shape {var.shape} in {args.current},"
                    f" {new[name].shape} in {args.regenerated}"
                )
            cell_mask = changed.copy()
            if name in OROG_FIELDS and orog_mask.any():
                cell_mask |= orog_mask
                orog_taken.append(name)
            if name in SOIL_FIELDS and missing_soil.any():
                cell_mask |= missing_soil
                soil_taken.append(name)
            if not cell_mask.any():
                continue
            data = var[:]
            data[..., cell_mask] = new[name][:][..., cell_mask]
            var[:] = data
            if changed.any():
                taken.append(name)

        # Under glaciers the pool's albedo map holds a constant placeholder
        # (soil 0.14/0.24). Deglaciated cells take the background albedos of
        # the nearest land cell that is no glacier and did not change now.
        thaw = old_glac & ~new_glac
        src = ~old_glac & ~new_glac & (np.ma.filled(out["slm"][:], 0.0) > 0.5)
        if thaw.any() and src.any():
            lon, lat = np.meshgrid(np.radians(np.asarray(out["lon"][:])), np.radians(np.asarray(out["lat"][:])))
            xyz = np.stack([np.cos(lat) * np.cos(lon), np.cos(lat) * np.sin(lon), np.sin(lat)], -1)
            near = np.argmax(xyz[thaw] @ xyz[src].T, axis=1)
            for name in ("albedo_soil_vis", "albedo_soil_nir", "albedo_veg_vis", "albedo_veg_nir"):
                if name in out.variables:
                    data = out[name][:]
                    data[thaw] = data[src][near]
                    out[name][:] = data
            print(f" * background albedos of {int(thaw.sum())} deglaciated cells"
                  f" from the nearest non-glacier land")

        summary = (
            f"{int(changed.sum())} cells with a changed {args.mask_var} taken from "
            f"{args.regenerated}, the rest from {args.current}"
        )
        if orog_mask.any() and orog_taken:
            summary += f"; {int(orog_mask.sum())} orography-changed cells synced ({','.join(orog_taken)})"
        if missing_soil.any() and soil_taken:
            summary += f"; {int(missing_soil.sum())} ice-free zero-soil cells repaired"
        out.setncattr("glacier_update", summary)

    print(
        f" * {int(changed.sum())} cells changed {args.mask_var} "
        f"({int((~old_glac & new_glac).sum())} new glacier, "
        f"{int((old_glac & ~new_glac).sum())} deglaciated); "
        f"{len(taken)} variables updated there"
    )
    if orog_mask.any() and orog_taken:
        print(
            f" * {int(orog_mask.sum())} additional orography-changed cells updated "
            f"for {', '.join(orog_taken)}"
        )
    if missing_soil.any() and soil_taken:
        print(
            f" * {int(missing_soil.sum())} pre-existing ice-free cell(s) with soil_depth<=0 "
            f"repaired ({len(soil_taken)} soil fields)"
        )


if __name__ == "__main__":
    main(sys.argv[1:])
