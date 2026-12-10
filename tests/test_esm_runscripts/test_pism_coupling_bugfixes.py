"""Regression tests for PISM <-> ECHAM/JSBACH coupling bug fixes."""

import importlib.util
import shutil
import subprocess
from pathlib import Path

import pytest

REPO_ROOT = Path(__file__).resolve().parents[2]
COUPLINGS_DIR = REPO_ROOT / "couplings"


def _load_script_module(name: str, path: Path):
    spec = importlib.util.spec_from_file_location(name, path)
    module = importlib.util.module_from_spec(spec)
    assert spec.loader is not None
    spec.loader.exec_module(module)
    return module


def _write_lctlib(path: Path) -> None:
    path.write_text(
        "\n".join(
            [
                "LctNumber       1   2   3   4   5   6   7   8   9  10  11  12  13  14  15  16  17  18  19  20  21",
                "LandcoverClass  1   2   2   2   2   2   2   2   2   3   3   4   4   5   5   4   4   5   5   4   4",
                "C4flag          0   0   0   0   0   0   0   0   0   0   0   0   1   0   1   0   0   0   0   0   1",
                "DYNAMIC_PFT     0   1   1   1   1   1   1   0   0   1   1   1   1   0   0   0   0   0   0   0   0",
                "WOODY_PFT       0   1   1   1   1   1   1   1   1   1   1   0   0   0   0   0   0   0   0   0   0",
                "MaxLAI          0.0 7.0 7.0 5.0 5.0 1.7 5.0 5.0 5.0 2.0 2.0 3.0 3.0 4.0 4.0 3.0 2.0 5.0 5.0 3.0 3.0",
            ]
        )
        + "\n"
    )


def _create_init_nc(
    path: Path,
    glac_2d,
    cover_type_3d,
    *,
    elevation_2d,
    orostd_2d,
    soil_depth_2d,
    veg_ratio_max_2d=None,
    root_depth_2d=None,
    maxmoist_2d=None,
    layer_moist_3d=None,
    slm_2d=None,
    lats=None,
):
    np = pytest.importorskip("numpy")
    Dataset = pytest.importorskip("netCDF4").Dataset

    nlat, nlon = glac_2d.shape
    ntiles = cover_type_3d.shape[0]
    nsoil = 5
    if lats is None:
        lats = np.linspace(60.0, -60.0, nlat)
    lons = np.linspace(0.0, 300.0, nlon)
    if slm_2d is None:
        slm_2d = np.ones((nlat, nlon), dtype=np.float64)
    if veg_ratio_max_2d is None:
        veg_ratio_max_2d = np.where(glac_2d > 0.5, 0.0, 0.85)
    if root_depth_2d is None:
        root_depth_2d = np.where(soil_depth_2d > 0.0, np.minimum(soil_depth_2d, 1.5), 0.0)
    if maxmoist_2d is None:
        maxmoist_2d = np.where(soil_depth_2d > 0.0, 0.6, 0.0)
    if layer_moist_3d is None:
        base = np.array([0.02, 0.08, 0.15, 0.25, 0.10], dtype=np.float64)[:, None, None]
        layer_moist_3d = np.where(
            (glac_2d[None, :, :] > 0.5) | (soil_depth_2d[None, :, :] <= 0.0),
            0.0,
            np.broadcast_to(base, (nsoil, nlat, nlon)),
        )

    with Dataset(path, "w") as ds:
        ds.createDimension("lat", nlat)
        ds.createDimension("lon", nlon)
        ds.createDimension("ntiles", ntiles)
        ds.createDimension("soillev", nsoil)

        vlat = ds.createVariable("lat", "f8", ("lat",))
        vlat[:] = lats
        vlon = ds.createVariable("lon", "f8", ("lon",))
        vlon[:] = lons
        vsl = ds.createVariable("soil_layer_depth", "f8", ("soillev",))
        vsl[:] = np.array([0.065, 0.254, 0.913, 2.902, 5.700], dtype=np.float64)

        def add2d(name, arr, dtype="f8"):
            v = ds.createVariable(name, dtype, ("lat", "lon"))
            v[:] = arr

        add2d("slm", slm_2d)
        add2d("glac", glac_2d)
        add2d("elevation", elevation_2d)
        add2d("orography_std_dev", orostd_2d)
        add2d("veg_ratio_max", veg_ratio_max_2d)
        add2d("soil_depth", soil_depth_2d, "f4")
        add2d("root_depth", root_depth_2d)
        add2d("maxmoist", maxmoist_2d, "f4")
        add2d("init_moist", np.where(soil_depth_2d > 0.0, 0.3, 0.0))
        add2d("fao", np.where(soil_depth_2d > 0.0, 3.0, 0.0))
        add2d("soil_porosity", np.where(soil_depth_2d > 0.0, 0.45, 0.0), "f4")
        add2d("pore_size_index", np.where(soil_depth_2d > 0.0, 0.25, 0.0), "f4")
        add2d("soil_field_cap", np.where(soil_depth_2d > 0.0, 0.35, 0.0), "f4")
        add2d("heat_capacity", np.where(soil_depth_2d > 0.0, 2.0e6, 0.0), "f4")
        add2d("heat_conductivity", np.where(soil_depth_2d > 0.0, 5.0, 0.0), "f4")
        add2d("moisture_pot", np.where(soil_depth_2d > 0.0, 0.2, 0.0), "f4")
        add2d("hyd_cond_sat", np.where(soil_depth_2d > 0.0, 1.0e-5, 0.0), "f4")
        add2d("wilting_point", np.where(soil_depth_2d > 0.0, 0.12, 0.0), "f4")
        add2d("bclapp", np.where(soil_depth_2d > 0.0, 5.0, 0.0), "f4")

        vct = ds.createVariable("cover_type", "f8", ("ntiles", "lat", "lon"))
        vct[:] = cover_type_3d
        vlm = ds.createVariable("layer_moist", "f8", ("soillev", "lat", "lon"))
        vlm[:] = layer_moist_3d
        vcf = ds.createVariable("cover_fract", "f8", ("ntiles", "lat", "lon"))
        vcf[:] = np.full((ntiles, nlat, nlon), 1.0 / ntiles, dtype=np.float64)


def _create_restarts(
    js_path: Path,
    veg_path: Path,
    yasso_path: Path | None,
    *,
    nlat: int,
    nlon: int,
    ntiles: int,
    lats=None,
):
    np = pytest.importorskip("numpy")
    Dataset = pytest.importorskip("netCDF4").Dataset

    nland = nlat * nlon
    nsoil = 5
    if lats is None:
        lats = np.linspace(60.0, -60.0, nlat)
    lons = np.linspace(0.0, 300.0, nlon)
    lp = np.arange(1, nland + 1, dtype=np.float64)

    with Dataset(js_path, "w") as js:
        js.createDimension("lat", nlat)
        js.createDimension("lon", nlon)
        js.createDimension("landpoint", nland)
        js.createDimension("tiles", ntiles)
        js.createDimension("soil_layer", nsoil)
        js.createDimension("belowsurface", nsoil)
        js.createDimension("canopy_layer", 3)

        js.createVariable("lat", "f8", ("lat",))[:] = lats
        js.createVariable("lon", "f8", ("lon",))[:] = lons
        js.createVariable("landpoint", "f8", ("landpoint",))[:] = lp
        js.createVariable("landseamask", "f8", ("lat", "lon"))[:] = np.ones((nlat, nlon))

        js.createVariable("cover_fract", "f8", ("tiles", "landpoint"))[:] = 1.0 / ntiles
        js.createVariable("cover_fract_pot", "f8", ("tiles", "landpoint"))[:] = 1.0 / ntiles
        js.createVariable("rock_fract", "f8", ("landpoint",))[:] = 0.0
        js.createVariable("veg_ratio_max", "f8", ("landpoint",))[:] = 0.8
        js.createVariable("veg_ratio", "f8", ("tiles", "landpoint"))[:] = 0.5
        js.createVariable("lai", "f8", ("tiles", "landpoint"))[:] = 2.0
        js.createVariable("lai_max", "f8", ("tiles", "landpoint"))[:] = 4.0
        js.createVariable("lai_layer", "f8", ("tiles", "canopy_layer", "landpoint"))[:] = 0.6
        js.createVariable("elevation", "f8", ("landpoint",))[:] = 100.0
        js.createVariable("orography_std_dev", "f8", ("landpoint",))[:] = 10.0
        js.createVariable("layer_moisture", "f8", ("soil_layer", "landpoint"))[:] = 0.1
        js.createVariable("soil_moisture", "f8", ("tiles", "landpoint"))[:] = 0.25
        js.createVariable("rel_soil_moisture", "f8", ("tiles", "landpoint"))[:] = 0.4
        js.createVariable("soil_ice_content", "f8", ("tiles", "belowsurface", "landpoint"))[:] = 0.05

    with Dataset(veg_path, "w") as veg:
        veg.createDimension("lat", nlat)
        veg.createDimension("lon", nlon)
        veg.createDimension("landpoint", nland)
        veg.createDimension("tiles", ntiles)

        veg.createVariable("lat", "f8", ("lat",))[:] = lats
        veg.createVariable("lon", "f8", ("lon",))[:] = lons
        veg.createVariable("landpoint", "f8", ("landpoint",))[:] = lp

        act = np.zeros((ntiles, nland), dtype=np.float64)
        act[min(6, ntiles - 1), :] = 0.4
        veg.createVariable("act_fpc", "f8", ("tiles", "landpoint"))[:] = act
        veg.createVariable("pot_fpc", "f8", ("tiles", "landpoint"))[:] = act
        veg.createVariable("bare_fpc", "f8", ("landpoint",))[:] = 0.6
        veg.createVariable("desert_fpc", "f8", ("landpoint",))[:] = 0.2
        veg.createVariable("sum_green_bio_memory", "f8", ("landpoint",))[:] = 0.8
        veg.createVariable("laiMax_dyn", "f8", ("tiles", "landpoint"))[:] = 4.0
        veg.createVariable("LAI_previousDayMean", "f8", ("tiles", "landpoint"))[:] = 2.0
        veg.createVariable("LAI_yDayMean", "f8", ("tiles", "landpoint"))[:] = 2.0
        veg.createVariable("LAI_sum", "f8", ("tiles", "landpoint"))[:] = 100.0
        veg.createVariable("Cpool_green", "f8", ("tiles", "landpoint"))[:] = 12.0
        veg.createVariable("Cpool_woods", "f8", ("tiles", "landpoint"))[:] = 50.0
        veg.createVariable("boxC_green", "f8", ("tiles", "landpoint"))[:] = 8.0
        veg.createVariable("box_Cpools_total", "f8", ("landpoint",))[:] = 70.0
        veg.createVariable("max_green_bio", "f8", ("tiles", "landpoint"))[:] = 15.0
        veg.createVariable("fuel", "f8", ("landpoint",))[:] = 25.0

    if yasso_path is not None:
        with Dataset(yasso_path, "w") as yasso:
            yasso.createDimension("lat", nlat)
            yasso.createDimension("lon", nlon)
            yasso.createDimension("landpoint", nland)
            yasso.createDimension("tiles", ntiles)
            yasso.createVariable("lat", "f8", ("lat",))[:] = lats
            yasso.createVariable("lon", "f8", ("lon",))[:] = lons
            yasso.createVariable("landpoint", "f8", ("landpoint",))[:] = lp
            yasso.createVariable("YCpool_humus_1", "f8", ("tiles", "landpoint"))[:] = 120.0
            yasso.createVariable("boxYC_humus_1", "f8", ("tiles", "landpoint"))[:] = 60.0
            yasso.createVariable("pseudo_temp", "f8", ("landpoint",))[:] = 280.0


def test_jsbach_merge_changed_cells_orog_mask_and_zero_soil_repair(tmp_path):
    np = pytest.importorskip("numpy")
    Dataset = pytest.importorskip("netCDF4").Dataset
    mod = _load_script_module(
        "jsbach_merge_changed_cells",
        COUPLINGS_DIR / "utils" / "jsbach_merge_changed_cells.py",
    )

    # 2x2 grid:
    # (0,0): unchanged glacier with changed orography (--orog-mask)
    # (0,1): deglaciated cell (glac 1 -> 0)
    # (1,0): pre-existing ice-free cell with soil_depth == 0 (should be repaired)
    # (1,1): untouched paleo land cell (must preserve current values)
    ntiles = 11
    land_types = np.array([2, 3, 4, 5, 10, 11, 12, 13, 14, 15, 16])
    glac_types = np.ones(ntiles)

    old_glac = np.array([[1.0, 1.0], [0.0, 0.0]])
    new_glac = np.array([[1.0, 0.0], [0.0, 0.0]])

    old_ct = np.empty((ntiles, 2, 2))
    old_ct[:, 0, 0] = glac_types
    old_ct[:, 0, 1] = glac_types
    old_ct[:, 1, 0] = land_types
    old_ct[:, 1, 1] = land_types

    new_ct = old_ct.copy()
    new_ct[:, 0, 1] = land_types
    new_ct[:, 1, 1] = np.full(ntiles, 99.0)  # must NOT overwrite paleo (1,1)

    old_elev = np.array([[2000.0, 1500.0], [300.0, 400.0]])
    new_elev = np.array([[2350.0, 250.0], [310.0, 999.0]])
    old_std = np.array([[50.0, 40.0], [20.0, 30.0]])
    new_std = np.array([[85.0, 15.0], [22.0, 88.0]])
    old_sd = np.array([[0.0, 0.0], [0.0, 3.0]], dtype=np.float32)
    new_sd = np.array([[0.0, 2.5], [4.0, 9.0]], dtype=np.float32)

    cur_nc = tmp_path / "current.nc"
    reg_nc = tmp_path / "regenerated.nc"
    out_nc = tmp_path / "out.nc"
    orog_mask_nc = tmp_path / "orog_mask.nc"

    _create_init_nc(
        cur_nc,
        old_glac,
        old_ct,
        elevation_2d=old_elev,
        orostd_2d=old_std,
        soil_depth_2d=old_sd,
    )
    _create_init_nc(
        reg_nc,
        new_glac,
        new_ct,
        elevation_2d=new_elev,
        orostd_2d=new_std,
        soil_depth_2d=new_sd,
    )

    # Write --orog-mask with reversed latitudes to verify orientation handling.
    with Dataset(orog_mask_nc, "w") as ds:
        ds.createDimension("lat", 2)
        ds.createDimension("lon", 2)
        ds.createVariable("lat", "f8", ("lat",))[:] = np.array([-60.0, 60.0])
        ds.createVariable("lon", "f8", ("lon",))[:] = np.array([0.0, 300.0])
        # After reversal back to [60, -60], row 0 col 0 is 1.0
        ds.createVariable("mask", "f8", ("lat", "lon"))[:] = np.array(
            [[0.0, 0.0], [1.0, 0.0]]
        )

    mod.main([str(cur_nc), str(reg_nc), str(out_nc), "--orog-mask", str(orog_mask_nc)])

    with Dataset(out_nc) as ds:
        # (0,0) glacier unchanged, but orography synced via --orog-mask
        assert ds["glac"][0, 0] == pytest.approx(1.0)
        assert ds["elevation"][0, 0] == pytest.approx(2350.0)
        assert ds["orography_std_dev"][0, 0] == pytest.approx(85.0)
        # (0,1) deglaciated: took all regenerated variables
        assert ds["glac"][0, 1] == pytest.approx(0.0)
        assert ds["elevation"][0, 1] == pytest.approx(250.0)
        assert ds["soil_depth"][0, 1] == pytest.approx(2.5)
        assert np.allclose(ds["cover_type"][:, 0, 1], land_types)
        # (1,0) pre-existing zero-soil ice-free cell: repaired soil, kept elevation
        assert ds["soil_depth"][1, 0] == pytest.approx(4.0)
        assert ds["fao"][1, 0] == pytest.approx(3.0)
        assert ds["elevation"][1, 0] == pytest.approx(300.0)
        # (1,1) untouched paleo land
        assert ds["elevation"][1, 1] == pytest.approx(400.0)
        assert ds["soil_depth"][1, 1] == pytest.approx(3.0)
        assert np.allclose(ds["cover_type"][:, 1, 1], land_types)


def test_jsbach_update_restarts_11_tiles_advance_and_retreat(tmp_path):
    np = pytest.importorskip("numpy")
    Dataset = pytest.importorskip("netCDF4").Dataset
    mod = _load_script_module(
        "jsbach_update_restarts",
        COUPLINGS_DIR / "utils" / "jsbach_update_restarts.py",
    )

    lctlib = tmp_path / "lctlib.def"
    _write_lctlib(lctlib)

    # 2x2 grid -> 4 landpoints:
    # idx 0 (0,0): glacier -> land (deglaciated)
    # idx 1 (0,1): land -> glacier (new glacier)
    # idx 2 (1,0): unchanged land (elevation changed)
    # idx 3 (1,1): unchanged desert (rock_fract=0, desert_fpc=0.98, soil_depth>0)
    ntiles = 11
    land_types = np.array([2, 3, 4, 5, 10, 11, 12, 13, 14, 15, 16])
    glac_types = np.ones(ntiles)

    old_glac = np.array([[1.0, 0.0], [0.0, 0.0]])
    new_glac = np.array([[0.0, 1.0], [0.0, 0.0]])

    old_ct = np.empty((ntiles, 2, 2))
    old_ct[:, 0, 0] = glac_types
    old_ct[:, 0, 1] = land_types
    old_ct[:, 1, 0] = land_types
    old_ct[:, 1, 1] = land_types

    new_ct = np.empty((ntiles, 2, 2))
    new_ct[:, 0, 0] = land_types
    new_ct[:, 0, 1] = glac_types
    new_ct[:, 1, 0] = land_types
    new_ct[:, 1, 1] = land_types

    old_init = tmp_path / "old_init.nc"
    new_init = tmp_path / "new_init.nc"
    js_rst = tmp_path / "restart_jsbach.nc"
    veg_rst = tmp_path / "restart_veg.nc"
    yasso_rst = tmp_path / "restart_yasso.nc"

    _create_init_nc(
        old_init,
        old_glac,
        old_ct,
        elevation_2d=np.array([[1200.0, 200.0], [300.0, 400.0]]),
        orostd_2d=np.array([[50.0, 20.0], [15.0, 10.0]]),
        soil_depth_2d=np.array([[0.0, 3.0], [3.0, 2.0]], dtype=np.float32),
    )
    _create_init_nc(
        new_init,
        new_glac,
        new_ct,
        elevation_2d=np.array([[150.0, 1600.0], [345.0, 400.0]]),
        orostd_2d=np.array([[18.0, 75.0], [22.0, 10.0]]),
        soil_depth_2d=np.array([[2.0, 0.0], [3.0, 2.0]], dtype=np.float32),
        veg_ratio_max_2d=np.array([[0.82, 0.0], [0.85, 0.02]]),
    )
    _create_restarts(js_rst, veg_rst, yasso_rst, nlat=2, nlon=2, ntiles=ntiles)

    # Set idx 0 to realistic glacier restart state, idx 3 to realistic desert state.
    with Dataset(js_rst, "r+") as js, Dataset(veg_rst, "r+") as veg:
        js["cover_fract"][:, 0] = 0.0
        js["cover_fract"][0, 0] = 1.0
        js["cover_fract_pot"][:, 0] = js["cover_fract"][:, 0]
        js["rock_fract"][0] = 1.0
        js["veg_ratio_max"][0] = 0.0
        js["veg_ratio"][:, 0] = 0.0
        js["lai"][:, 0] = 0.0
        js["lai_max"][:, 0] = 0.0
        js["elevation"][:] = np.array([1200.0, 200.0, 300.0, 400.0])
        js["orography_std_dev"][:] = np.array([50.0, 20.0, 15.0, 10.0])

        veg["laiMax_dyn"][:, 0] = 1.0e-5
        veg["act_fpc"][:, 0] = 0.0
        veg["bare_fpc"][0] = 1.0
        veg["desert_fpc"][0] = 1.0
        veg["sum_green_bio_memory"][0] = 0.0

        # Desert at idx 3: rock_fract=0, desert_fpc=0.98, normal laiMax_dyn
        js["rock_fract"][3] = 0.0
        js["veg_ratio_max"][3] = 0.02
        veg["desert_fpc"][3] = 0.98
        veg["sum_green_bio_memory"][3] = 0.02
        veg["act_fpc"][:, 3] = 0.0
        veg["bare_fpc"][3] = 1.0

    stats = mod.update_restarts(
        jsbach_restart=js_rst,
        veg_restart=veg_rst,
        old_init=old_init,
        new_init=new_init,
        lctlib_path=lctlib,
        yasso_restart=yasso_rst,
    )
    assert stats["new_glacier"] == 1
    assert stats["deglaciated"] == 1
    assert stats["elev_updated"] == 3
    assert stats["yasso_vars_zeroed"] == 2

    with Dataset(js_rst) as js, Dataset(veg_rst) as veg, Dataset(yasso_rst) as yasso:
        # Deglaciated idx 0: pioneer is tile index 6 (LctNumber 12 = C3 grass)
        cf0 = js["cover_fract"][:, 0]
        assert cf0[6] == pytest.approx(1.0 - 10 * 1.0e-10, abs=1e-13)
        assert np.sum(cf0) == pytest.approx(1.0, abs=1e-13)
        assert js["rock_fract"][0] == pytest.approx(0.0)
        assert js["veg_ratio_max"][0] == pytest.approx(0.82)
        assert np.all(js["veg_ratio"][:, 0] == 0.0)
        assert np.all(js["lai"][:, 0] == 0.0)
        assert js["lai_max"][6, 0] == pytest.approx(3.0)
        assert veg["laiMax_dyn"][6, 0] == pytest.approx(3.0)
        assert veg["act_fpc"][6, 0] == pytest.approx(0.05)
        assert veg["bare_fpc"][0] == pytest.approx(0.95)
        assert veg["desert_fpc"][0] == pytest.approx(0.18)
        assert veg["sum_green_bio_memory"][0] == pytest.approx(0.82)
        assert np.all(js["soil_ice_content"][:, :, 0] == 0.0)
        # Root-zone soil_moisture > 0 and <= maxmoist (0.6)
        assert np.all(js["soil_moisture"][:, 0] > 0.0)
        assert np.all(js["soil_moisture"][:, 0] <= 0.6 + 1e-12)
        assert np.allclose(js["rel_soil_moisture"][:, 0], js["soil_moisture"][:, 0] / 0.6)

        # New glacier idx 1: cleanly zeroed LAI, carbon, Yasso, soil; rock_fract=1
        assert js["cover_fract"][0, 1] == pytest.approx(1.0)
        assert np.sum(js["cover_fract"][1:, 1]) == pytest.approx(0.0)
        assert js["rock_fract"][1] == pytest.approx(1.0)
        assert js["veg_ratio_max"][1] == pytest.approx(0.0)
        assert np.all(js["veg_ratio"][:, 1] == 0.0)
        assert np.all(js["lai"][:, 1] == 0.0)
        assert np.all(js["lai_max"][:, 1] == 0.0)
        assert np.all(js["lai_layer"][:, :, 1] == 0.0)
        assert np.all(js["layer_moisture"][:, 1] == 0.0)
        assert np.all(js["soil_moisture"][:, 1] == 0.0)
        assert np.all(js["rel_soil_moisture"][:, 1] == 0.0)
        assert np.all(js["soil_ice_content"][:, :, 1] == 0.0)
        assert np.all(veg["laiMax_dyn"][:, 1] == pytest.approx(1.0e-5))
        assert np.all(veg["LAI_previousDayMean"][:, 1] == 0.0)
        assert np.all(veg["act_fpc"][:, 1] == 0.0)
        assert np.all(veg["pot_fpc"][:, 1] == 0.0)
        assert veg["bare_fpc"][1] == pytest.approx(1.0)
        assert veg["sum_green_bio_memory"][1] == pytest.approx(0.0)
        assert np.all(veg["Cpool_green"][:, 1] == 0.0)
        assert np.all(veg["Cpool_woods"][:, 1] == 0.0)
        assert np.all(veg["boxC_green"][:, 1] == 0.0)
        assert veg["box_Cpools_total"][1] == pytest.approx(0.0)
        assert veg["fuel"][1] == pytest.approx(0.0)
        assert np.all(yasso["YCpool_humus_1"][:, 1] == 0.0)
        assert np.all(yasso["boxYC_humus_1"][:, 1] == 0.0)
        # Non-pool Yasso diagnostic preserved
        assert yasso["pseudo_temp"][1] == pytest.approx(280.0)
        # Unchanged cells keep Yasso carbon
        assert np.all(yasso["YCpool_humus_1"][:, 2] == pytest.approx(120.0))

        # Elevation synced on unchanged land idx 2
        assert js["elevation"][2] == pytest.approx(345.0)
        assert js["orography_std_dev"][2] == pytest.approx(22.0)

        # Desert idx 3 untouched
        assert veg["desert_fpc"][3] == pytest.approx(0.98)
        assert veg["bare_fpc"][3] == pytest.approx(1.0)
        assert js["rock_fract"][3] == pytest.approx(0.0)


def test_jsbach_update_restarts_12_tiles_keeps_glacier_tile_zero_on_land(tmp_path):
    np = pytest.importorskip("numpy")
    Dataset = pytest.importorskip("netCDF4").Dataset
    mod = _load_script_module(
        "jsbach_update_restarts_12",
        COUPLINGS_DIR / "utils" / "jsbach_update_restarts.py",
    )

    lctlib = tmp_path / "lctlib.def"
    _write_lctlib(lctlib)

    # 12-tile layout: tile 0 stays cover_type=1 (glacier), tile 7 is C3 grass (12).
    # For new glacier cell, put glacier LCT=1 at tile index 2 to verify non-tile-0 handling.
    ntiles = 12
    land_types_12 = np.array([1, 2, 3, 4, 5, 10, 11, 12, 13, 14, 15, 16])
    glac_types_12 = np.array([2, 3, 1, 4, 5, 10, 11, 12, 13, 14, 15, 16])

    old_glac = np.array([[1.0, 0.0]])
    new_glac = np.array([[0.0, 1.0]])
    old_ct = np.empty((ntiles, 1, 2))
    old_ct[:, 0, 0] = glac_types_12
    old_ct[:, 0, 1] = land_types_12
    new_ct = np.empty((ntiles, 1, 2))
    new_ct[:, 0, 0] = land_types_12
    new_ct[:, 0, 1] = glac_types_12

    old_init = tmp_path / "old.nc"
    new_init = tmp_path / "new.nc"
    js_rst = tmp_path / "jsbach.nc"
    veg_rst = tmp_path / "veg.nc"

    _create_init_nc(
        old_init,
        old_glac,
        old_ct,
        elevation_2d=np.array([[1000.0, 200.0]]),
        orostd_2d=np.array([[30.0, 10.0]]),
        soil_depth_2d=np.array([[0.0, 2.0]], dtype=np.float32),
    )
    _create_init_nc(
        new_init,
        new_glac,
        new_ct,
        elevation_2d=np.array([[200.0, 1100.0]]),
        orostd_2d=np.array([[10.0, 40.0]]),
        soil_depth_2d=np.array([[2.0, 0.0]], dtype=np.float32),
    )
    _create_restarts(js_rst, veg_rst, None, nlat=1, nlon=2, ntiles=ntiles)

    mod.update_restarts(js_rst, veg_rst, old_init, new_init, lctlib)

    with Dataset(js_rst) as js, Dataset(veg_rst) as veg:
        # Deglaciated cell (idx 0): glacier tile 0 MUST be 0.0 (not 1e-10!)
        cf0 = js["cover_fract"][:, 0]
        assert cf0[0] == 0.0
        assert cf0[7] == pytest.approx(1.0 - 10 * 1.0e-10, abs=1e-13)
        assert np.sum(cf0) == pytest.approx(1.0, abs=1e-13)
        assert veg["act_fpc"][7, 0] == pytest.approx(0.05)
        assert veg["bare_fpc"][0] == pytest.approx(0.95)
        # New glacier cell (idx 1): glacier tile is index 2
        cf1 = js["cover_fract"][:, 1]
        assert cf1[2] == pytest.approx(1.0)
        assert cf1[0] == 0.0


def test_jsbach_update_restarts_zero_flips_still_heals_trapped_and_syncs_elev(tmp_path):
    np = pytest.importorskip("numpy")
    Dataset = pytest.importorskip("netCDF4").Dataset
    mod = _load_script_module(
        "jsbach_update_restarts_heal",
        COUPLINGS_DIR / "utils" / "jsbach_update_restarts.py",
    )

    lctlib = tmp_path / "lctlib.def"
    _write_lctlib(lctlib)

    # Zero glacier flips, 4 ice-free landpoints:
    # idx 0: trapped_lai (laiMax_dyn=1e-5, lai_max=0)
    # idx 1: trapped_rock (rock_fract=1, veg_ratio_max=0, desert_fpc=1, act_fpc=0)
    # idx 2: soil_gained (old soil_depth=0 -> new soil_depth=2.5)
    # idx 3: healthy desert (must remain untouched)
    ntiles = 11
    land_types = np.array([2, 3, 4, 5, 10, 11, 12, 13, 14, 15, 16])
    glac = np.zeros((2, 2))
    ct = np.broadcast_to(land_types[:, None, None], (ntiles, 2, 2)).copy()

    old_init = tmp_path / "old.nc"
    new_init = tmp_path / "new.nc"
    js_rst = tmp_path / "jsbach.nc"
    veg_rst = tmp_path / "veg.nc"

    _create_init_nc(
        old_init,
        glac,
        ct,
        elevation_2d=np.array([[100.0, 200.0], [300.0, 400.0]]),
        orostd_2d=np.array([[10.0, 10.0], [10.0, 10.0]]),
        soil_depth_2d=np.array([[2.0, 2.0], [0.0, 2.0]], dtype=np.float32),
    )
    _create_init_nc(
        new_init,
        glac,
        ct,
        elevation_2d=np.array([[125.0, 200.0], [300.0, 400.0]]),
        orostd_2d=np.array([[15.0, 10.0], [10.0, 10.0]]),
        soil_depth_2d=np.array([[2.0, 2.0], [2.5, 2.0]], dtype=np.float32),
    )
    _create_restarts(js_rst, veg_rst, None, nlat=2, nlon=2, ntiles=ntiles)

    with Dataset(js_rst, "r+") as js, Dataset(veg_rst, "r+") as veg:
        js["elevation"][:] = np.array([100.0, 200.0, 300.0, 400.0])
        js["orography_std_dev"][:] = np.array([10.0, 10.0, 10.0, 10.0])

        # idx 0: trapped_lai
        js["lai"][:, 0] = 0.0
        js["lai_max"][:, 0] = 0.0
        veg["laiMax_dyn"][:, 0] = 1.0e-5

        # idx 1: trapped_rock
        js["rock_fract"][1] = 1.0
        js["veg_ratio_max"][1] = 0.0
        veg["desert_fpc"][1] = 1.0
        veg["sum_green_bio_memory"][1] = 0.0
        veg["act_fpc"][:, 1] = 0.0
        veg["bare_fpc"][1] = 1.0

        # idx 2: soil_gained (rock_fract < 1 so only soil_gained triggers here)
        js["layer_moisture"][:, 2] = 0.0
        js["soil_moisture"][:, 2] = 0.0
        js["rock_fract"][2] = 0.5
        veg["act_fpc"][:, 2] = 0.0
        veg["bare_fpc"][2] = 1.0

        # idx 3: normal desert
        js["rock_fract"][3] = 0.0
        veg["desert_fpc"][3] = 0.99
        veg["sum_green_bio_memory"][3] = 0.01
        veg["act_fpc"][:, 3] = 0.0
        veg["bare_fpc"][3] = 1.0

    stats = mod.update_restarts(js_rst, veg_rst, old_init, new_init, lctlib)
    assert stats["new_glacier"] == 0
    assert stats["deglaciated"] == 0
    assert stats["trapped_lai"] == 1
    assert stats["trapped_rock"] == 1
    assert stats["soil_gained"] == 1
    assert stats["elev_updated"] == 1

    with Dataset(js_rst) as js, Dataset(veg_rst) as veg:
        assert js["elevation"][0] == pytest.approx(125.0)
        assert js["lai_max"][6, 0] == pytest.approx(3.0)
        assert veg["laiMax_dyn"][6, 0] == pytest.approx(3.0)

        assert js["rock_fract"][1] == pytest.approx(0.0)
        assert js["veg_ratio_max"][1] == pytest.approx(0.85)
        assert veg["desert_fpc"][1] == pytest.approx(0.15)
        assert veg["act_fpc"][6, 1] == pytest.approx(0.05)
        assert veg["bare_fpc"][1] == pytest.approx(0.95)

        assert np.all(js["soil_moisture"][:, 2] > 0.0)
        assert js["rock_fract"][2] == pytest.approx(0.0)

        # Normal desert untouched
        assert veg["desert_fpc"][3] == pytest.approx(0.99)
        assert veg["bare_fpc"][3] == pytest.approx(1.0)


def test_calnoro_grid_writer_matches_calnoro_f90(tmp_path):
    grid_file = tmp_path / "calnoro_grid.txt"
    cmd = (
        f"FUNCTION_PATH={COUPLINGS_DIR}/echam; "
        f"COUPLE_DIR={tmp_path}; ICE_DOMAINS=.; "
        f"source {COUPLINGS_DIR}/echam/coupling_ice2echam.functions; "
        f"update_orography_write_calnoro_grid {grid_file}"
    )
    subprocess.run(["bash", "-euo", "pipefail", "-c", cmd], check=True)
    text = grid_file.read_text()
    assert "xsize    = 720" in text
    assert "ysize    = 360" in text
    assert "xfirst   = 0.25" in text
    assert "xinc     = 0.5" in text
    assert "yfirst   = 89.75" in text
    assert "yinc     = -0.5" in text


def test_atm2pism_write_elev_hi_usurf_and_physical_fallback(tmp_path):
    if shutil.which("cdo") is None:
        pytest.skip("cdo not available in test environment")
    np = pytest.importorskip("numpy")
    Dataset = pytest.importorskip("netCDF4").Dataset

    # Case 1: multi-step file WITH usurf at a nested absolute path
    with_usurf = tmp_path / "nested" / "pism_with_usurf.nc"
    with_usurf.parent.mkdir(parents=True)
    with Dataset(with_usurf, "w") as ds:
        ds.createDimension("time", 2)
        ds.createDimension("y", 2)
        ds.createDimension("x", 2)
        ds.createVariable("time", "f8", ("time",))[:] = [0.0, 1.0]
        ds.createVariable("y", "f8", ("y",))[:] = [0.0, 1000.0]
        ds.createVariable("x", "f8", ("x",))[:] = [0.0, 1000.0]
        u = ds.createVariable("usurf", "f8", ("time", "y", "x"))
        u[0] = [[10.0, 20.0], [30.0, 40.0]]
        u[1] = [[111.0, 222.0], [333.0, 444.0]]

    # Case 2: timeless bootstrap file WITHOUT usurf (grounded, floating shelf, ocean, land)
    no_usurf = tmp_path / "nested" / "pism_bootstrap.nc"
    with Dataset(no_usurf, "w") as ds:
        ds.createDimension("y", 2)
        ds.createDimension("x", 2)
        ds.createVariable("y", "f8", ("y",))[:] = [0.0, 1000.0]
        ds.createVariable("x", "f8", ("x",))[:] = [0.0, 1000.0]
        # (0,0) grounded ice: topg=200, thk=100 -> 300
        # (0,1) floating shelf: topg=-500, thk=300 -> freeboard = 300*(1-910/1028) ~= 34.4358
        # (1,0) open ocean: topg=-500, thk=0 -> 0
        # (1,1) bare land: topg=50, thk=0 -> 50
        ds.createVariable("topg", "f8", ("y", "x"))[:] = [[200.0, -500.0], [-500.0, 50.0]]
        ds.createVariable("thk", "f8", ("y", "x"))[:] = [[100.0, 300.0], [0.0, 0.0]]

    def run_elev(input_file: Path, mode: str) -> "np.ndarray":
        out_dir = tmp_path / f"out_{input_file.stem}_{mode}"
        out_dir.mkdir(exist_ok=True)
        script = (
            f"cdo=cdo; FUNCTION_PATH={COUPLINGS_DIR}/pism; "
            f"ICE_COUPLE_DIR={out_dir}; INPUT_FILE_pism={input_file}; "
            f"orog_surface_definition={mode}; "
            f"source {COUPLINGS_DIR}/general/pism_helpers.functions; "
            f"source {COUPLINGS_DIR}/pism/coupling_atmosphere2pism.functions; "
            f"ic_atm2pism_write_elev_hi"
        )
        subprocess.run(["bash", "-euo", "pipefail", "-c", script], check=True)
        with Dataset(out_dir / "elev_hi.nc") as ds:
            return np.squeeze(np.asarray(ds["usurf"][:], dtype=np.float64))

    got_usurf = run_elev(with_usurf, "physical")
    assert np.allclose(got_usurf, [[111.0, 222.0], [333.0, 444.0]])

    got_phys = run_elev(no_usurf, "physical")
    expected_fb = 300.0 * (1.0 - 910.0 / 1028.0)
    assert np.allclose(got_phys, [[300.0, expected_fb], [0.0, 50.0]], atol=1e-4)

    got_legacy = run_elev(no_usurf, "thk_plus_topg")
    assert np.allclose(got_legacy, [[300.0, 0.0], [0.0, 50.0]], atol=1e-4)
