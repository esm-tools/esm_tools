#!/usr/bin/env python3
"""Sea surface change from all coupled ice sheets with SELEN4 (sea_level_coupling: selen).

Stage 2 of the sea-level coupling (RUNNING.md section 4a). SELEN (Spada &
Melini 2019, GMD 12, 5055) solves the sea level equation on a rotating,
viscoelastic Earth. Here it gets only the load of the coupled run:

    dh(p, k) = sum over domains of [h_af(p, t_k) - h_af(p, t_0)] * rho_ice(PISM) / RHOI(SELEN)

h_af is PISM's ice thickness above flotation (the part of the column that is
not replaced by sea water when it melts, so the load is right for land and
marine ice alike), summed onto SELEN's equal-area pixels from PISM's cells
(dx*dy), so the mass equals PISM's exactly. t_0 is the start of the coupled
run (assumed in equilibrium), t_k = k * interval. SELEN sees
h(p, k) = H_present(p) + dh(p, k), with H_present its own present-day ice
(ICE-6G) and its present-day bedrock (ETOPO 2022) as the topography at step 0,
so its ocean function starts from a consistent state. Pixels where the coupled
ice changes are kept grounded (H_GROUNDED + dh), so SELEN loads exactly dh
there and its shorelines move only with the sea level, not with a mismatch
between PISM's ice and ICE-6G.

PISM gets the sea surface change, not the relative sea level S = N - U:
PISM's own bed deformation (Lingle-Clark) already moves topg, so S would count
the uplift twice. SELEN's N (geoid + uniform shift) is in the centre-of-mass
frame, and its U holds a degree-1 translation of the solid Earth (2-3 mm far
from Greenland for 6 mm of global rise) that PISM's bed, tied to the solid
Earth, never has. PISM therefore gets N - U(l=1), the sea surface seen from the
solid Earth's centre: far from the ice it equals S within 0.5 mm in the
Greenland test, near the ice it leaves the uplift to Lingle-Clark.

Subcommands
-----------
step       (AWI-ESM side) add the load of step k for every domain, run SELEN
           over steps 0..k, write N(k) on each domain's grid to
           <domain>/latest_sea_level_forcing_2d.nc, and a report line.
init-pism  (ice side, first couple_in) delta_SL = 0 on the PISM grid.

States (step --state)
---------------------
anomaly    (default) SELEN's present-day Earth (ICE-6G, ETOPO 2022) plus the
           coupled load change; pixels with a load change are kept grounded
           (H_GROUNDED + dh) at all steps. That set is the union over the
           history, so earlier steps depend on the length of the run.
pism       inside the ice domains SELEN gets PISM's own state: the pixel means
           of PISM's bed at the start of the coupled run (relative to its fixed
           sea level) as topo.pix, and of PISM's ice at every step as full
           columns in ice.pix; ETOPO and ICE-6G outside. SELEN decides
           grounding itself (topo + RHOI/RHOW h < 0 is ocean), so there is no
           forced set, results do not depend on the run length, and a glacial
           start has its own coasts. Each pixel's column is built so that
           SELEN's grounding rule gives exactly PISM's ice above flotation in
           it (pixel_columns): grounded where PISM has grounded ice, floating
           elsewhere, so the load is PISM's mass at every step.
check-sh   compare the Legendre functions and the longitude table here with
           SELEN's own (sha.exe) file.
fingerprint  offline test: a uniform ice change in a region, elastic response.
"""

import argparse
import glob
import hashlib
import json
import os
import shutil
import subprocess
import sys
import time as _time

import numpy as np
from netCDF4 import Dataset

RHOI_SELEN = 931.0       # SELEN parameters.inc
RHOW_SELEN = 1000.0
ERAD = 6.371e6
H_GROUNDED = 10000.0     # m of ice: grounded at any SELEN topography (> 6 km below sea level)


# ---------------------------------------------------------------------------
# SELEN conventions
# ---------------------------------------------------------------------------
def j_index(l, m):
    return l * (l + 1) // 2 + m          # 0-based (SELEN: +1)


def plm_selen(lmax, lat_deg):
    """4 pi normalised Legendre functions with the Condon-Shortley phase
    (SHTOOLS PlmBar, csphase=-1), shape (JMAX, nlat). selen_plm divides by
    sqrt(2) for m > 0 as SELEN does (plmbar_mod.f90)."""
    lat = np.atleast_1d(np.asarray(lat_deg, dtype="f8"))
    z = np.sin(np.radians(lat))           # cos(colatitude)
    s = np.cos(np.radians(lat))           # sin(colatitude)
    jmax = (lmax + 1) * (lmax + 2) // 2
    p = np.zeros((jmax, lat.size))
    pmm = np.ones_like(z)
    for m in range(0, lmax + 1):
        if m > 0:
            # P_mm = -sqrt((2m+1)/(2m)) s P_(m-1)(m-1); P_11 = -sqrt(3) s
            factor = np.sqrt(3.0) if m == 1 else np.sqrt((2.0 * m + 1.0) / (2.0 * m))
            pmm = -factor * s * pmm
        p[j_index(m, m)] = pmm
        if m < lmax:
            p1 = np.sqrt(2.0 * m + 3.0) * z * pmm
            p[j_index(m + 1, m)] = p1
            p2, p1prev = p1, pmm
            for l in range(m + 2, lmax + 1):
                a = np.sqrt((2.0 * l + 1.0) * (2.0 * l - 1.0) / ((l - m) * (l + m)))
                b = np.sqrt((2.0 * l + 1.0) * (l + m - 1.0) * (l - m - 1.0)
                            / ((l - m) * (l + m) * (2.0 * l - 3.0)))
                pl = a * z * p2 - b * p1prev
                p[j_index(l, m)] = pl
                p1prev, p2 = p2, pl
    return p


def m_of_j(lmax):
    return np.concatenate([np.arange(l + 1) for l in range(lmax + 1)])


def l_of_j(lmax):
    return np.concatenate([np.full(l + 1, l) for l in range(lmax + 1)])


def selen_plm(lmax, lat):
    """plm_selen with SELEN's 1/sqrt(2) for m > 0."""
    p = plm_selen(lmax, lat)
    p[m_of_j(lmax) > 0] /= np.sqrt(2.0)
    return p


def fortran_records(path):
    """Records of a gfortran sequential unformatted file (with subrecords)."""
    # gfortran: 4-byte length before and after each subrecord; a negative
    # leading length means more subrecords of the same record follow
    # (records > 2 GiB), a negative trailing one that it continues one.
    out = []
    with open(path, "rb") as handle:
        data = handle.read()
    pos = 0
    current = b""
    while pos < len(data):
        head = int(np.frombuffer(data[pos:pos + 4], dtype="<i4")[0])
        size = abs(head)
        current += data[pos + 4:pos + 4 + size]
        pos += 8 + size
        if head >= 0:
            out.append(current)
            current = b""
    return out


def read_sh_series(path, jmax, nsteps):
    """A SELEN SH output (JMAX, 0:NN+1), complex*16."""
    rec = fortran_records(path)[-1]
    arr = np.frombuffer(rec, dtype="<c16")
    # Fortran order, j fastest; S also carries the external iterations
    # (JMAX, 0:NN+1, 0:IEXT_MAX): the last one is the solution
    return arr.reshape((-1, nsteps, jmax))[-1].T


def synth_regular(coeff, lmax, lats, nlon):
    """Field on a regular lat/lon grid: sum_j PLM dm Re(c e^{i m lon})."""
    p = selen_plm(lmax, lats)                       # (JMAX, nlat)
    mj = m_of_j(lmax)
    g = np.zeros((lats.size, lmax + 1), dtype="c16")
    for m in range(lmax + 1):
        sel = mj == m
        g[:, m] = (p[sel] * coeff[sel][:, None]).sum(axis=0)
    # f(lon_k) = Re(g0) + 2 Re(sum_{m>=1} g_m e^{i m lon_k})
    y = np.zeros((lats.size, nlon // 2 + 1), dtype="c16")
    y[:, :lmax + 1] = g
    return nlon * np.fft.irfft(y, n=nlon, axis=1)


def synth_points(coeff, lmax, lat, lon, dlat=0.25):
    """N at arbitrary points: synthesise on a 0.25 degree band, interpolate
    bilinearly (the field holds nothing shorter than ~ 20000 km / LMAX)."""
    from scipy.interpolate import RegularGridInterpolator
    lat = np.asarray(lat, dtype="f8")
    lon = np.mod(np.asarray(lon, dtype="f8"), 360.0)
    lo = max(-90.0, np.floor(lat.min() / dlat) * dlat - 2 * dlat)
    hi = min(90.0, np.ceil(lat.max() / dlat) * dlat + 2 * dlat)
    lats = np.arange(lo, hi + dlat / 2, dlat)
    nlon = int(round(360.0 / dlat))
    field = synth_regular(coeff, lmax, lats, nlon)
    lons = np.arange(nlon + 1) * dlat
    field = np.concatenate([field, field[:, :1]], axis=1)
    interp = RegularGridInterpolator((lats, lons), field)
    return interp(np.stack([lat.ravel(), lon.ravel()], axis=-1)).reshape(lat.shape)


def pism_sea_surface(n_coeff, u_coeff, lmax):
    """N - U(l=1): SELEN's sea surface moved from the centre of mass to the
    centre of the solid Earth (the frame of PISM's bed)."""
    out = np.array(n_coeff, copy=True)
    deg1 = l_of_j(lmax) == 1
    out[deg1] -= u_coeff[deg1]
    return out


def analysis_pixels(values, lon, lat, lmax):
    """SELEN's analysis (sh_w): sum_p f PLM conj(e^{i m lon}) / NP."""
    p = selen_plm(lmax, lat)
    mj = m_of_j(lmax)
    e = np.exp(-1j * np.radians(lon)[None, :] * np.arange(lmax + 1)[:, None])
    return (p * e[mj] * values[None, :]).sum(axis=1) / lon.size


# ---------------------------------------------------------------------------
# pixels and PISM grids
# ---------------------------------------------------------------------------
def read_pixels(selen_data, res):
    data = np.loadtxt(os.path.join(selen_data, "px-R%d.dat" % res))
    return data[:, 0], data[:, 1]


def unit_vectors(lon, lat):
    lo, la = np.radians(lon), np.radians(lat)
    return np.stack([np.cos(la) * np.cos(lo), np.cos(la) * np.sin(lo), np.sin(la)], axis=-1)


def pism_grid(path):
    with Dataset(path) as nc:
        lat = np.asarray(nc.variables["lat"][:], dtype="f8")
        lon = np.asarray(nc.variables["lon"][:], dtype="f8")
        x = np.asarray(nc.variables["x"][:], dtype="f8")
        y = np.asarray(nc.variables["y"][:], dtype="f8")
    return x, y, lat, lon


def pixel_map(cache_dir, name, lat, lon, pix_lon, pix_lat):
    """Nearest SELEN pixel of every PISM cell, cached per grid."""
    from scipy.spatial import cKDTree
    key = hashlib.md5(lat.tobytes() + lon.tobytes() + pix_lon.tobytes()).hexdigest()[:16]
    path = os.path.join(cache_dir, "pixmap_%s_%s.npy" % (name, key))
    if os.path.exists(path):
        return np.load(path)
    tree = cKDTree(unit_vectors(pix_lon, pix_lat))
    _, index = tree.query(unit_vectors(lon.ravel(), lat.ravel()))
    index = index.astype("i4").reshape(lat.shape)
    np.save(path, index)
    return index


def h_af(path, sea_level_file=None):
    """Ice thickness above flotation (m), cell area dx*dy and rho_ice, PISM file.
    Same cells and the same fixed sea level (that of sea_level_file, the start
    of the coupled run) as sea_level_barystatic.volume_above_flotation."""
    sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
    import sea_level_barystatic as bary
    with Dataset(path) as nc:
        thk = bary.last_record(nc.variables["thk"])
        topg = bary.last_record(nc.variables["topg"])
        sl = bary.file_sea_level(nc, thk.shape)
        rho_i = bary.pism_constant(nc, ("constants.ice.density", "ice_density"), 910.0)
        rho_w = bary.pism_constant(nc, ("constants.sea_water.density", "sea_water_density"), 1028.0)
        thin = bary.ice_free_thickness(nc)
        x = np.asarray(nc.variables["x"][:], dtype="f8")
        y = np.asarray(nc.variables["y"][:], dtype="f8")
    fixed = bary.reference_sea_level(sea_level_file, thk.shape)
    if fixed is not None:
        sl = fixed
    depth = np.maximum(sl - topg, 0.0)
    grounded = (thk > thin) & (thk * rho_i / rho_w >= depth)
    haf = np.where(grounded, np.maximum(thk - depth * rho_w / rho_i, 0.0), 0.0)
    area = abs(float(np.mean(np.diff(x)))) * abs(float(np.mean(np.diff(y))))
    return haf, area, rho_i


def pixel_load(path, index, npix, sea_level_file=None):
    """h_af of a PISM file summed onto the pixels, as SELEN ice (RHOI) in m."""
    haf, area, rho_i = h_af(path, sea_level_file)
    pix_area = 4.0 * np.pi * ERAD ** 2 / npix
    load = np.bincount(index.ravel(), weights=(haf * area).ravel(), minlength=npix)
    return load / pix_area * rho_i / RHOI_SELEN, float((haf * area).sum() * rho_i)


# ---------------------------------------------------------------------------
# state "pism": PISM's own bed and ice inside the domains
# ---------------------------------------------------------------------------
STATE_MIN_COVER = 0.5    # a pixel takes PISM's state if PISM cells cover more than this


def pism_columns(path, sea_level_file=None):
    """Ice thickness (0 where PISM counts no ice), bed relative to the fixed
    sea level, cell area and rho_ice of a PISM file (last record)."""
    sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
    import sea_level_barystatic as bary
    with Dataset(path) as nc:
        thk = bary.last_record(nc.variables["thk"])
        topg = bary.last_record(nc.variables["topg"])
        sl = bary.file_sea_level(nc, thk.shape)
        rho_i = bary.pism_constant(nc, ("constants.ice.density", "ice_density"), 910.0)
        thin = bary.ice_free_thickness(nc)
        x = np.asarray(nc.variables["x"][:], dtype="f8")
        y = np.asarray(nc.variables["y"][:], dtype="f8")
    fixed = bary.reference_sea_level(sea_level_file, thk.shape)
    if fixed is not None:
        sl = fixed
    area = abs(float(np.mean(np.diff(x)))) * abs(float(np.mean(np.diff(y))))
    return np.where(thk > thin, thk, 0.0), topg - sl, area, rho_i


def pixel_sums(path, index, npix, sea_level_file=None):
    """Per pixel: area covered by the PISM grid, ice volume and ice volume
    above flotation as SELEN ice (RHOI_SELEN), and the area integral of the
    bed relative to the sea level."""
    thk, bed, area, rho_i = pism_columns(path, sea_level_file)
    haf, _, _ = h_af(path, sea_level_file)
    flat = index.ravel()
    cover = np.bincount(flat, minlength=npix) * area
    ice = np.bincount(flat, weights=(thk * area).ravel(), minlength=npix) * rho_i / RHOI_SELEN
    topo = np.bincount(flat, weights=(bed * area).ravel(), minlength=npix)
    above = np.bincount(flat, weights=(haf * area).ravel(), minlength=npix) * rho_i / RHOI_SELEN
    return cover, ice, topo, above


def pixel_columns(sums, inside, bed=None):
    """SELEN ice columns and bed on the pixels inside the domains from
    pixel_sums: the bed is PISM's mean; the column is built so that SELEN's
    grounding rule (topo + RHOI/RHOW h >= 0) gives exactly PISM's ice above
    flotation in the pixel: h = h_af + max(-topo, 0) RHOW/RHOI where PISM has
    grounded ice above flotation, floating (no load) elsewhere. Grounding on a
    pixel mean would otherwise drop or add load near grounding lines (up to
    5 % of the change in H133).

    bed: the start topography SELEN is given (topo.pix); SELEN moves its own
    bed from there, so every step's column is built on it, not on PISM's bed
    of that step (Lingle-Clark). None: the bed of these sums (the start).
    Ice above flotation is spread over the whole pixel (its share of the
    pixel's area), so the pixel mass equals PISM's also where PISM's grid
    covers only part of the pixel."""
    cover, ice, topo, above = sums
    npix = cover.size
    pix_area = 4.0 * np.pi * ERAD ** 2 / npix
    cov = np.where(inside & (cover > 0), cover, 1.0)
    if bed is None:
        bed = np.where(inside, topo / cov, 0.0)
    haf = np.where(inside, above / pix_area, 0.0)
    thk = np.where(inside, ice / cov, 0.0)
    depth = np.maximum(-bed, 0.0) * RHOW_SELEN / RHOI_SELEN
    floating = np.minimum(thk, 0.999 * depth)
    h = np.where(haf > 0.0, haf + depth, np.where(bed < 0.0, floating, 0.0))
    return h, bed


def state_pixels(covers, npix):
    """Which domain gives a pixel its state: the one covering it most, if it
    covers more than STATE_MIN_COVER of the pixel; -1 elsewhere."""
    pix_area = 4.0 * np.pi * ERAD ** 2 / npix
    frac = np.vstack([c / pix_area for c in covers]) if covers else np.zeros((0, npix))
    owner = np.full(npix, -1, dtype="i4")
    if frac.shape[0]:
        best = np.argmax(frac, axis=0)
        ok = frac[best, np.arange(npix)] > STATE_MIN_COVER
        owner[ok] = best[ok]
    return owner


def selen_haf_mass(h, topo, npix):
    """Mass (kg) of the ice above flotation that SELEN's rule gives on pixels
    with ice h (SELEN density) and bed topo: grounded where topo + RHOI/RHOW h
    >= 0, and only the part above flotation counts (the rest displaces water)."""
    pix_area = 4.0 * np.pi * ERAD ** 2 / npix
    grounded = topo + RHOI_SELEN / RHOW_SELEN * h >= 0.0
    haf = np.where(grounded, np.maximum(h - np.maximum(-topo, 0.0) * RHOW_SELEN / RHOI_SELEN, 0.0), 0.0)
    return float((haf * pix_area).sum() * RHOI_SELEN)


def write_topo_pix(path, selen_data, res, topo_inside, inside):
    """SELEN's topography file with PISM's bed on the pixels in 'inside'."""
    base = np.loadtxt(os.path.join(selen_data, "topo-R%d-ETOPO2022.pix" % res))
    topo = np.where(inside, topo_inside, base[:, 2])
    np.savetxt(path, np.column_stack([base[:, 0], base[:, 1], topo]), fmt="%.6f %.6f %.3f")
    return base[:, 2]


# ---------------------------------------------------------------------------
# load history
# ---------------------------------------------------------------------------
class History:
    """couple/sealevel/selen_load.nc: dh(step, pixel), elapsed years, per domain mass."""

    def __init__(self, path):
        self.path = path

    def read(self):
        if not os.path.exists(self.path):
            return None, None, {}
        with Dataset(self.path) as nc:
            dh = np.asarray(nc.variables["dh"][:], dtype="f8")
            years = np.asarray(nc.variables["elapsed_years"][:], dtype="f8")
            meta = json.loads(getattr(nc, "steps_json", "{}"))
        return dh, years, meta

    def write(self, dh, years, meta, attrs):
        tmp = self.path + ".tmp"
        with Dataset(tmp, "w") as nc:
            nc.createDimension("step", None)
            nc.createDimension("pixel", dh.shape[1])
            var = nc.createVariable("dh", "f8", ("step", "pixel"), zlib=True)
            var.units = "m"
            if attrs.get("state") == "pism":
                var.long_name = ("ice thickness on the pixels that take PISM's state (0 elsewhere), "
                                 "SELEN ice density; step 0 = the start of the coupled run")
            else:
                var.long_name = "change of ice above flotation since step 0, SELEN ice density"
            var[:] = dh
            var = nc.createVariable("elapsed_years", "f8", ("step",))
            var[:] = years
            nc.steps_json = json.dumps(meta)
            for key, value in attrs.items():
                setattr(nc, key, value)
        os.replace(tmp, self.path)


# ---------------------------------------------------------------------------
# SELEN run
# ---------------------------------------------------------------------------
CONFIG = """! SELEN4 configuration written by sea_level_selen.py (coupled sea level)
 {res}       ! Tegmark resolution
 {lmax}      ! LMAX
 {nn}        ! Number of time-steps in the ice history
 {nv}        ! Number of v/e layers
 {delta}     ! Ice history time step (kyr)
 {irot}      ! 0 is no rot, 1 classical, 2 revised
 0           ! Time step for reference topo: the start of the coupled run
 {iext}      ! Number of external iterations
 {iint}      ! Number of internal iterations
 ./          ! Directory for input files
 px.dat
 sh.bin
 ebu.dat
 ebg.dat
 ebv.dat
 gamma-REV.dat
 ice.pix
 topo.pix
 ofp.pix
 tg.txt
 geo.txt
 rsl.dat
 pmtf.dat
top.bin
ofu.bin
shs.bin
shu.bin
shg.bin
shn.bin
shv.bin
psi.dat
sav.dat
"""


def gf_steps(gf_dir):
    with open(os.path.join(gf_dir, "ebu.dat")) as handle:
        head = [next(handle) for _ in range(8)]
    info = {}
    for line in head:
        if ":" in line:
            key, _, value = line.partition(":")
            info[key.strip()] = value.strip()
    return int(info.get("NN", "0")), int(info.get("L_MAX", "0"))


def gf_config(gf_dir):
    """Step length (kyr) and number of mantle layers from the TABOO
    configuration next to the Green's functions (taboo.cfg or *.cfg)."""
    paths = [os.path.join(gf_dir, "taboo.cfg")] + sorted(glob.glob(os.path.join(gf_dir, "*.cfg")))
    for path in paths:
        if not os.path.exists(path):
            continue
        values = []
        with open(path) as handle:
            for line in handle:
                line = line.split("!")[0].strip()
                if line:
                    values.append(line)
        if len(values) >= 5:
            return float(values[3]), int(values[4])
    return None, None


def ensure_sh_table(selen_dir, cache_dir, res, lmax, threads):
    path = os.path.join(cache_dir, "sh-R%dL%d.bin" % (res, lmax))
    if os.path.exists(path):
        return path
    # SELEN keeps file names in CHARACTER*100: run in the directory with
    # short names
    data = os.path.join(selen_dir, "DATA")
    work = os.path.join(cache_dir, "sha_work")
    if os.path.isdir(work):
        shutil.rmtree(work)
    os.makedirs(work)
    os.symlink(os.path.join(data, "px-R%d.dat" % res), os.path.join(work, "px.dat"))
    os.symlink(os.path.join(data, "px-lat-R%d.dat" % res), os.path.join(work, "pxlat.dat"))
    env = dict(os.environ, OMP_NUM_THREADS=str(threads))
    subprocess.run([os.path.join(selen_dir, "sha.exe"), str(res), str(lmax),
                    "px.dat", "pxlat.dat", "sh.bin"], cwd=work, check=True, env=env,
                   stdout=subprocess.DEVNULL)
    os.replace(os.path.join(work, "sh.bin"), path)
    shutil.rmtree(work)
    return path


def present_ice(selen_data, res, npix):
    """SELEN's present-day ice thickness (last column of its ICE-6G pixel file)."""
    for pattern in ("i6g-R%dr-i.pix" % res, "i6g-R%dr-i.pix.gz" % res):
        path = os.path.join(selen_data, pattern)
        if os.path.exists(path):
            last = np.loadtxt(path, usecols=None)
            return last[:, -1], last[:, 1], last[:, 2]
    return np.zeros(npix), None, None


def run_selen(args, dh, delta_kyr, state=None):
    """SELEN over the steps 0..K of dh; returns N (JMAX, K+1), s_ave and the run time.

    state = (h, topo, inside): full ice columns (steps, pixels, SELEN density)
    and the start topography on the pixels 'inside' the domains (state pism);
    dh is then ignored."""
    data = os.path.join(args.selen_dir, "DATA")
    run = args.run_dir
    if os.path.isdir(run):
        shutil.rmtree(run)
    os.makedirs(run)
    steps_by_pixel = state[0] if state is not None else dh
    nsteps = steps_by_pixel.shape[0]       # K + 1 columns
    nn = nsteps - 1 - 1                    # SELEN reads NN+2 columns: NN = K - 1
    npix = steps_by_pixel.shape[1]
    sh = os.path.abspath(ensure_sh_table(args.selen_dir, args.cache_dir, args.res, args.lmax, args.threads))
    links = {
        "px.dat": os.path.join(data, "px-R%d.dat" % args.res),
        "sh.bin": sh,
        "ebu.dat": os.path.join(args.gf_dir, "ebu.dat"),
        "ebg.dat": os.path.join(args.gf_dir, "ebg.dat"),
        "ebv.dat": os.path.join(args.gf_dir, "ebv.dat"),
        "gamma-REV.dat": os.path.join(args.gf_dir, "gamma-REV.dat"),
        "topo.pix": os.path.join(data, "topo-R%d-ETOPO2022.pix" % args.res),
    }
    if state is not None:
        del links["topo.pix"]
        write_topo_pix(os.path.join(run, "topo.pix"), data, args.res, state[1], state[2])
    for name, target in links.items():
        if not os.path.exists(target):
            raise FileNotFoundError(target)
        os.symlink(target, os.path.join(run, name))
    h_present, lon, lat = present_ice(data, args.res, npix)
    if lon is None:
        lon, lat = read_pixels(data, args.res)
    # SELEN loads h(n) - h(0) only where its ocean function says land, and
    # takes the ocean function from its own topography and h. Pixels where the
    # coupled ice changes get a column deep enough to stay grounded at every
    # step (H_GROUNDED + dh): the load is exactly dh, none of it is lost on a
    # pixel SELEN thinks is ocean, and no pixel flips to ocean because PISM
    # lost more ice there than ICE-6G holds today. All other pixels keep
    # SELEN's present-day ice, so its ocean function is its own.
    if state is not None:
        # PISM's ice inside the domains, SELEN's present-day ice outside
        h = np.where(state[2][:, None], state[0].T, h_present[:, None] + 0.0 * state[0].T)
    else:
        changed = np.any(dh != 0.0, axis=0)
        h = np.where(changed[:, None], H_GROUNDED + dh.T, h_present[:, None] + 0.0 * dh.T)
    negative = int((h < 0).sum())
    area = np.full(npix, 0.0)
    with open(os.path.join(run, "ice.pix"), "w") as handle:
        fmt = "%d %.8f %.8f %.4f " + " ".join(["%.4f"] * nsteps) + "\n"
        for p in range(npix):
            handle.write(fmt % ((p + 1, lon[p], lat[p], area[p]) + tuple(h[p])))
    with open(os.path.join(run, "config.sle"), "w") as handle:
        handle.write(CONFIG.format(res=args.res, lmax=args.lmax, nn=nn, nv=args.nv,
                                   delta=delta_kyr, irot=args.irot,
                                   iext=args.iterations[0], iint=args.iterations[1]))
    env = dict(os.environ, OMP_NUM_THREADS=str(args.threads))
    start = _time.time()
    with open(os.path.join(run, "sle.log"), "w") as log:
        subprocess.run([os.path.join(args.selen_dir, "sle.exe"), "config.sle"], cwd=run,
                       env=env, stdout=log, stderr=subprocess.STDOUT, check=True)
    seconds = _time.time() - start
    jmax = (args.lmax + 1) * (args.lmax + 2) // 2
    shn = read_sh_series(os.path.join(run, "shn.bin"), jmax, nn + 2)
    shu = read_sh_series(os.path.join(run, "shu.bin"), jmax, nn + 2)
    sav = np.atleast_2d(np.loadtxt(os.path.join(run, "sav.dat")))
    # keep the SH outputs, drop the big ones
    for name in ("top.bin", "ofu.bin", "shv.bin", "ice.pix"):
        try:
            os.remove(os.path.join(run, name))
        except FileNotFoundError:
            pass
    return shn, shu, sav, seconds, negative


# ---------------------------------------------------------------------------
# PISM file
# ---------------------------------------------------------------------------
def write_pism_2d(path, grid_file, field, time, units, calendar, attrs):
    with Dataset(grid_file) as src:
        x = np.asarray(src.variables["x"][:], dtype="f8")
        y = np.asarray(src.variables["y"][:], dtype="f8")
        xattrs = {k: src.variables["x"].getncattr(k) for k in src.variables["x"].ncattrs()}
        yattrs = {k: src.variables["y"].getncattr(k) for k in src.variables["y"].ncattrs()}
    tmp = path + ".tmp"
    with Dataset(tmp, "w") as nc:
        nc.createDimension("time", None)
        nc.createDimension("y", y.size)
        nc.createDimension("x", x.size)
        for name, values, at in (("x", x, xattrs), ("y", y, yattrs)):
            var = nc.createVariable(name, "f8", (name,))
            for key, value in at.items():
                if key != "_FillValue":
                    var.setncattr(key, value)
            var[:] = values
        tv = nc.createVariable("time", "f8", ("time",))
        tv.units = units
        tv.calendar = calendar
        tv.axis = "T"
        tv[:] = [time]
        var = nc.createVariable("delta_SL", "f8", ("time", "y", "x"), zlib=True)
        var.units = "m"
        var.long_name = "sea surface change from all coupled ice sheets (SELEN)"
        var[0] = field
        for key, value in attrs.items():
            setattr(nc, key, value)
    os.replace(tmp, path)


def cmd_init_pism(args):
    import sea_level_barystatic as bary
    with Dataset(args.input) as nc:
        time, units, calendar = bary.file_time(nc)
        shape = (nc.dimensions["y"].size, nc.dimensions["x"].size)
    write_pism_2d(args.out, args.input, np.zeros(shape), time, units, calendar,
                  {"comment": "start of the coupled run: no change"})
    print("2-D sea level started: delta_SL = 0 at time %.0f" % time)
    return 0


# ---------------------------------------------------------------------------
# the coupled step
# ---------------------------------------------------------------------------
def year_length(calendar):
    calendar = (calendar or "").lower()
    if calendar in ("365_day", "noleap"):
        return 365 * 86400.0
    if calendar == "360_day":
        return 360 * 86400.0
    return 365.2425 * 86400.0


def first_chunk_years(ref):
    """Length in years of the first chunk, from 'coupling_chunk Y-M-D... - Y-M-D...'."""
    import re
    dates = re.findall(r"(-?\d+)-(\d\d)-(\d\d)", str(ref.get("coupling_chunk", "")))
    if len(dates) != 2:
        raise ValueError("no coupling_chunk dates in sea_level_reference.dat")
    (y0, m0, d0), (y1, m1, d1) = [tuple(int(v) for v in d) for d in dates]
    # chunks are whole years, the end date is the last day of the chunk
    return float(y1 - y0 + 1) + ((m1 - 12) * 31 + (d1 - 31) - (m0 - 1) * 31 - (d0 - 1)) / 372.0


def gf_mismatch(args):
    """5 (with a message) if the Green's functions do not fit the options."""
    nmax, gf_lmax = gf_steps(args.gf_dir)
    gf_dt, gf_nv = gf_config(args.gf_dir)
    if gf_dt is not None and abs(gf_dt * 1000.0 - args.interval) > 1e-6:
        print("the Green's functions in %s are for %g-year steps, the SELEN interval is %g years"
              % (args.gf_dir, gf_dt * 1000.0, args.interval))
        return 5
    if gf_nv is not None and gf_nv != args.nv:
        print("the Green's functions in %s have %d mantle layers, not %d" % (args.gf_dir, gf_nv, args.nv))
        return 5
    if gf_lmax < args.lmax:
        print("Green's functions in %s go to degree %d < LMAX %d" % (args.gf_dir, gf_lmax, args.lmax))
        return 5
    return 0


def cmd_check_gf(args):
    """At the start of every coupling: the Green's functions fit the options,
    so a mismatch stops the run now and not at the first SELEN step."""
    rc = gf_mismatch(args)
    if rc == 0:
        nmax, _ = gf_steps(args.gf_dir)
        print("Green's functions %s: %g-year steps, %d steps (%g years)"
              % (args.gf_dir, args.interval, nmax, nmax * args.interval))
    return rc


def cmd_step(args):
    sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
    import sea_level_barystatic as bary
    os.makedirs(args.cache_dir, exist_ok=True)
    data = os.path.join(args.selen_dir, "DATA")
    pix_lon, pix_lat = read_pixels(data, args.res)
    npix = pix_lon.size

    # elapsed time per domain, must agree
    domains = []
    for directory in args.domain_dirs:
        name = os.path.basename(os.path.normpath(directory))
        now = bary.read_dat(os.path.join(directory, "ice_sea_level.dat"))
        ref = bary.read_dat(os.path.join(directory, "sea_level_reference.dat"))
        # The start file's time need not be the first chunk's start (PISM
        # -ys overrides it, e.g. Antarctica's spinup file at year 60013 run
        # from 61850). Count from the end of the first chunk and add that
        # chunk's length from its dates.
        years = (now["time_end"] - ref["time_end"]) / year_length(now["calendar"]) \
            + first_chunk_years(ref)
        domains.append((name, directory, now, ref, years))
    elapsed = [d[4] for d in domains]
    if max(elapsed) - min(elapsed) > 0.5:
        print("the domains are at different times since the start: %s"
              % ", ".join("%s %.2f yr" % (d[0], d[4]) for d in domains))
        return 4
    elapsed = float(np.mean(elapsed))
    k = int(round(elapsed / args.interval))
    if k < 1 or abs(elapsed - k * args.interval) > 0.5:
        print("%.2f years since the start: no SELEN step (every %g years)" % (elapsed, args.interval))
        return 0

    rc = gf_mismatch(args)
    if rc:
        return rc
    nmax, _ = gf_steps(args.gf_dir)
    if k > nmax:
        print("step %d is beyond the %d steps of the Green's functions in %s" % (k, nmax, args.gf_dir))
        return 5

    state = getattr(args, "state", "anomaly")
    load_file = os.path.join(args.cache_dir, "selen_load.nc")
    state_file = os.path.join(args.cache_dir, "selen_state.nc")
    other = state_file if state == "anomaly" else load_file
    if os.path.exists(other):
        print("sea_level_selen_state is %s, but this run's history is %s (the state of a run "
              "cannot change; start the sea-level history again)" % (state, os.path.basename(other)))
        return 7
    history = History(load_file if state == "anomaly" else state_file)
    dh, years, meta = history.read()
    if dh is None:
        dh = np.zeros((1, npix))
        years = np.zeros(1)
        meta = {"0": {}}
    if k > dh.shape[0]:
        print("SELEN step %d, but the load history ends at step %d (a step was skipped)"
              % (k, dh.shape[0] - 1))
        return 6
    dh = dh[:k]
    years = years[:k]

    # load of step k: h_af now minus h_af at the start, all domains (both
    # states: the mass PISM's ice changes by)
    step = np.zeros(npix)
    info = {}
    covers, now_sums, ref_sums = [], [], []
    for name, directory, now, ref, _ in domains:
        lat_lon_file = now["restart"]
        _, _, lat, lon = pism_grid(lat_lon_file)
        index = pixel_map(args.cache_dir, name, lat, lon, pix_lon, pix_lat)
        # reference load at the start, cached under the reference's identity
        # (a rerun of the first coupling or another code version gets its own)
        level_file = now.get("sea_level_of", ref["input"])
        tag = hashlib.sha1(("%s|%s|%s|%s" % (ref["input"], ref.get("coupling_chunk"), level_file,
                                             now.get("ice_free_thickness", ""))).encode()).hexdigest()[:12]
        ref_path = os.path.join(args.cache_dir, "selen_ref_%s_%s.npy" % (name, tag))
        if os.path.exists(ref_path):
            ref_load = np.load(ref_path)
        else:
            ref_load, _ = pixel_load(ref["input"], index, npix, level_file)
            np.save(ref_path, ref_load)
        load, mass = pixel_load(now["restart"], index, npix, level_file)
        step += load - ref_load
        info[name] = {"restart": now["restart"], "time_end": now["time_end"]}
        if state == "pism":
            sref_path = os.path.join(args.cache_dir, "selen_state_ref_%s_%s.npy" % (name, tag))
            if os.path.exists(sref_path):
                ref_s = np.load(sref_path)
            else:
                ref_s = np.vstack(pixel_sums(ref["input"], index, npix, level_file))
                np.save(sref_path, ref_s)
            covers.append(ref_s[0])
            ref_sums.append(ref_s)
            now_sums.append(np.vstack(pixel_sums(now["restart"], index, npix, level_file)))

    mass_pism = float(step.sum() * 4.0 * np.pi * ERAD ** 2 / npix * RHOI_SELEN)
    selen_state = None
    mass_line = ""
    if state == "pism":
        owner = state_pixels(covers, npix)
        inside = owner >= 0
        h_ref = np.zeros(npix)
        h_now = np.zeros(npix)
        topo0 = np.zeros(npix)
        for i in range(len(covers)):
            sel = owner == i
            hr, bed = pixel_columns(ref_sums[i], sel)
            hn, _ = pixel_columns(now_sums[i], sel, bed)
            h_ref = np.where(sel, hr, h_ref)
            h_now = np.where(sel, hn, h_now)
            topo0 = np.where(sel, bed, topo0)
        if dh.shape[0] == 1 and not np.any(dh):
            dh = h_ref[None, :]           # row 0: the state at the start
        elif not np.allclose(dh[0], h_ref):
            print("the start state in %s differs from this run's reference input" % history.path)
            return 8
        # check: SELEN's ice above flotation on the pixels against PISM's
        mass_selen = selen_haf_mass(h_now, topo0, npix) - selen_haf_mass(h_ref, topo0, npix)
        ratio = mass_selen / mass_pism if abs(mass_pism) > 0 else float("nan")
        mass_line = ("  state pism: %d pixels from PISM; ice above flotation changes by %+.4e kg in "
                     "PISM, %+.4e kg on SELEN's pixels (ratio %.5f)"
                     % (int(inside.sum()), mass_pism, mass_selen, ratio))
        if abs(mass_pism) > 1e12 and abs(ratio - 1.0) > 0.001:
            mass_line += "\n  WARNING: SELEN's load differs from PISM's by more than 0.1 %"
        dh = np.vstack([dh, h_now[None, :]])
        selen_state = (dh, topo0, inside)
        rows = dh
    else:
        dh = np.vstack([dh, step[None, :]])
        rows = dh
    years = np.append(years, k * args.interval)
    meta[str(k)] = info
    history.write(rows, years, meta, {"interval_years": args.interval, "res": args.res, "state": state})

    shn, shu, sav, seconds, negative = run_selen(args, dh, args.interval / 1000.0, state=selen_state)
    n_k = pism_sea_surface(shn[:, -1], shu[:, -1], args.lmax)
    mass_pix = mass_pism

    lines = []
    for name, directory, now, ref, _ in domains:
        _, _, lat, lon = pism_grid(now["restart"])
        field = synth_points(n_k, args.lmax, lat, lon)
        write_pism_2d(os.path.join(directory, args.forcing_name), now["restart"], field,
                      now["time_end"], now["time_units"], now["calendar"],
                      {"comment": "SELEN step %d (%g years since the start of the coupled run): sea "
                                  "surface N - U(l=1), i.e. seen from the solid Earth's centre; PISM moves "
                                  "its own bed" % (k, k * args.interval),
                       "selen_step": k})
        lines.append("%s %+.4f..%+.4f m (mean %+.4f)" % (name, field.min(), field.max(), field.mean()))
    print("SELEN step %d (%g yr), NN=%d, %.0f s on %d threads, load %+.4e kg, %d pixels with h<0"
          % (k, k * args.interval, k - 1, seconds, args.threads, mass_pix, negative))
    print("  ocean-average sea level change S_ave(k) %+.5f m (eustatic %+.5f, shorelines %+.5f)"
          % (sav[-1, 3], sav[-1, 1], sav[-1, 2]))
    if mass_line:
        print(mass_line)
    for line in lines:
        print("  N on " + line)
    if args.report:
        kept = []
        if os.path.exists(args.report):
            with open(args.report) as handle:
                # a rerun of a step replaces its line
                kept = [line for line in handle
                        if not line.startswith("#") and line.split()[:1] != [str(k)]]
        with open(args.report + ".tmp", "w") as handle:
            handle.write("# step years S_ave_m S_equ_m N_degree0_m seconds  per domain: min max mean of N\n")
            handle.writelines(kept)
            handle.write("%d %g %+.6f %+.6f %+.6f %.0f  %s\n" % (
                k, k * args.interval, sav[-1, 3], sav[-1, 1], float(n_k[0].real), seconds, "  ".join(lines)))
        os.replace(args.report + ".tmp", args.report)
    return 0


# ---------------------------------------------------------------------------
# tests
# ---------------------------------------------------------------------------
def cmd_check_sh(args):
    data = os.path.join(args.selen_dir, "DATA")
    path = ensure_sh_table(args.selen_dir, args.cache_dir, args.res, args.lmax, args.threads)
    recs = fortran_records(path)
    jmax = (args.lmax + 1) * (args.lmax + 2) // 2
    lat_main = np.loadtxt(os.path.join(data, "px-lat-R%d.dat" % args.res))[:, 1]
    alf = np.frombuffer(recs[0], dtype="<f8").reshape((lat_main.size, jmax)).T
    mine = selen_plm(args.lmax, lat_main)
    print("Legendre functions: max |difference| %.3e (max value %.3e)" % (np.abs(alf - mine).max(), np.abs(alf).max()))
    lon, _ = read_pixels(data, args.res)
    tab = np.frombuffer(recs[1], dtype="<c16").reshape((lon.size, args.lmax + 1)).T
    e = np.exp(1j * np.radians(lon)[None, :] * np.arange(args.lmax + 1)[:, None])
    print("longitude table: max |difference| %.3e" % np.abs(tab - e).max())
    return 0


def main(argv=None):
    parser = argparse.ArgumentParser(description=__doc__.split("\n")[0])
    sub = parser.add_subparsers(dest="command", required=True)

    def selen_options(p):
        p.add_argument("--selen-dir", required=True, help="SELEN build: sle.exe, sha.exe, DATA/")
        p.add_argument("--gf-dir", help="Green's functions (ebu, ebg, ebv, gamma-REV) for the interval")
        p.add_argument("--cache-dir", required=True, help="couple/sealevel")
        p.add_argument("--run-dir", help="SELEN's work directory")
        p.add_argument("--res", type=int, default=44)
        p.add_argument("--lmax", type=int, default=128)
        p.add_argument("--nv", type=int, default=5)
        p.add_argument("--irot", type=int, default=2)
        p.add_argument("--iterations", type=int, nargs=2, default=(2, 2))
        p.add_argument("--threads", type=int, default=8)

    p = sub.add_parser("step")
    p.add_argument("domain_dirs", nargs="+")
    selen_options(p)
    p.add_argument("--interval", type=float, default=100.0, help="years per SELEN step")
    p.add_argument("--forcing-name", default="latest_sea_level_forcing_2d.nc")
    p.add_argument("--state", choices=("anomaly", "pism"), default="anomaly",
                   help="SELEN's state: present-day Earth + the coupled load (anomaly) or "
                        "PISM's own bed and ice inside the domains (pism)")
    p.add_argument("--report")
    p.set_defaults(func=cmd_step)

    p = sub.add_parser("check-gf")
    selen_options(p)
    p.add_argument("--interval", type=float, default=100.0, help="years per SELEN step")
    p.set_defaults(func=cmd_check_gf)

    p = sub.add_parser("init-pism")
    p.add_argument("input")
    p.add_argument("out")
    p.set_defaults(func=cmd_init_pism)

    p = sub.add_parser("check-sh")
    selen_options(p)
    p.set_defaults(func=cmd_check_sh)

    args = parser.parse_args(argv)
    for key in ("cache_dir", "run_dir", "selen_dir", "gf_dir"):
        if getattr(args, key, None):
            setattr(args, key, os.path.abspath(getattr(args, key)))
    if getattr(args, "run_dir", None) is None and hasattr(args, "cache_dir"):
        args.run_dir = os.path.join(args.cache_dir, "selen_run")
    return args.func(args)


if __name__ == "__main__":
    sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
    sys.exit(main())
