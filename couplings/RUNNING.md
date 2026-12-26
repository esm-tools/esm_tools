# Running an experiment

How the runscripts have to look and which switches matter. The *why* is in
**README.md**; migrating the two reference experiments is in **MIGRATION.md**.

---

Two complete, ready-to-submit experiments are in `examples/ready_to_run/`:
`greenland_only/` (one ice sheet, flat layout) and `dual_hemisphere/`
(Greenland + Antarctica, one couple sub-directory each). Every path in them is
checked to exist; `cd` into either and submit its `awiesm_pism.yaml`.

## 1. What you need

```
awiesm_pism.yaml     the coupling runscript -- model1 = ESM, model2..N = one ice sheet each
awiesm.yaml          the ESM side (ECHAM/JSBACH + FESOM)
<domain>.yaml        one runscript per ice sheet, e.g. pism_nh.yaml, pism_sh.yaml
```

plus, for every ice domain, a component config
`configs/components/<domain>/` whose `atmo_forcing` / `ocean_forcing` point at

```yaml
atmo_forcing:  "${general.experiment_couple_dir}/<domain>/latest_atmo_forcing_file.nc"
ocean_forcing: "${general.experiment_couple_dir}/<domain>/latest_ocean_forcing_file.nc"
```

`pism_nh` and `pism_sh` already do. Plain `pism` points at the couple directory
without a subdirectory — that is the flat layout, see §2. A new domain needs a
new component config; copying `configs/components/pism_nh/` and replacing the
name throughout is enough.

Start it as usual, from the coupling runscript:

```sh
esm_runscripts awiesm_pism.yaml -e <expid>
```

Working set of all of these: `examples/`.

**Running from a venv** (an editable install of this checkout): also export
`VIRTUAL_ENV`, not only `PATH` and `PYTHONNOUSERSITE`, in every component
runscript:

```yaml
computer:
    add_export_vars:
        VIRTUAL_ENV: "<venv>"
        PYTHONNOUSERSITE: 1
        PATH: "<venv>/bin:$PATH"
```

ESM-Tools finds its `configs/` and `namelists/` through the `esm-tools.egg-link`
of the user site (`~/.local/lib/python3.*/site-packages`), which
`PYTHONNOUSERSITE` does not hide (`esm_tools._get_real_dir_from_pth_file` calls
`site.getusersitepackages()` itself). Only `VIRTUAL_ENV` restricts it to the
venv. Without it, a link left there by an older install wins: the jobs then
take that install's configs (seen as `KeyError: 'computer'` in
`esm_parser`). Jobs submitted from a shell with the venv activated inherit
`VIRTUAL_ENV`; resubmitted jobs should not depend on that.

---

## 2. The coupling runscript

An ice sheet is an ice **domain** when its `modelN` block says so:

```yaml
general:
    iterative_coupling: True
    base_dir: "/work/ba0989/a270124/PalModII/experiments/"
    account: ba0989

model1:
    setup_name: awiesm
    runscript: awiesm.yaml
    chunk_size: 2
    chunk_unit: "years"

model2:
    setup_name: pism_nh              # == general.setup_name of pism_nh.yaml
    runscript: pism_nh.yaml
    chunk_size: 20
    chunk_unit: "years"
    ice_domain: True                 # <-- this is what builds ICE_DOMAINS
    ice_domain_box: "0,360,0,90"     # optional
    ice_domain_weight: 1             # optional

model3:
    setup_name: pism_sh
    runscript: pism_sh.yaml
    chunk_size: 20
    chunk_unit: "years"
    ice_domain: True
    ice_domain_box: "0,360,-90,0"
```

Adding an ice sheet = one more `modelN` block + its runscript + its component
config. Nothing in the coupling scripts changes.

| switch | where | effect |
|---|---|---|
| `ice_domain: True` | `modelN` | this model is an ice domain; its exchange files go to `${couple_dir}/<setup_name>/` |
| `ice_domain_box` | `modelN` or the domain's own section | `lon1,lon2,lat1,lat2`; clips this domain's contribution before the domains are combined. Needed when two domain grids overlap on the ECHAM grid (an NH grid and a Greenland grid, or the remapping halos of two neighbours) |
| `ice_domain_weight` | `modelN` or the domain's own section | scales this domain's contribution |
| `general.ice_domains` | coupling runscript | explicit list, overrides the `ice_domain: True` markers: `ice_domains: [pism_nh, pism_sh]` |
| (no key) | | every coupling, each domain's `ice_file_for_atmosphere.nc` must be new: `pism2atmosphere` stamps it with the run's chunk number, and `ice2echam`/`ice2fesom` stop with exit 78 if a later chunk finds a stamp that was already used (the domain's PISM run did not deliver; its orography change would be added twice). A rerun of the same chunk is fine |
| (no key) | | with `update_glacial_mask`, `ice2echam` edits the ECHAM, JSBACH, veg, and (when active) Yasso restarts of the previous chunk in place. Next to each it keeps `<restart>_pre_ice2echam.nc` (the restart as the model wrote it) and `<restart>_pre_ice2echam.state`, and a rerun of the same coupling first puts the saved copy back, so resubmitting a chunk needs no manual restore of these restarts. A restart the model wrote anew (chunk rerun) is saved again. Missing ECHAM/JSBACH/veg restart: exit 80. The `latest_*` links in `couple/` are not reset: when the model chunk itself is rerun, remove the links the failed attempt wrote. The saved copies (3–4 per chunk) are not cleaned up |
| `general.ice_domains_allow_overlap` | coupling runscript | default `False`. The domains' orography changes and freshwater are **added** up, so overlapping domain grids would count them twice there. `ice2echam` remaps every domain's footprint (where it may hold ice, `ice_domain_active.nc`; before the first coupling the whole grid), clipped to its `ice_domain_box`, to the ECHAM grid and stops with exit 77 if two overlap, naming the pairs and the number of cells. Note that `ice_domain_box` is a plain lon/lat box over the whole domain: clipping an NH grid to 0–58°N to make room for a Greenland domain also removes Svalbard and Arctic Canada from it. `True` turns the stop into a warning. Checked again whenever domains, boxes or active areas change (`couple/ice_domains_overlap.checked`) |

**Three layouts**, decided in this order:

1. `general.ice_domains` set → that list;
2. otherwise the `modelN` blocks with `ice_domain: True` → that list (recommended);
3. otherwise → `ICE_DOMAINS="."`, the **flat layout**: everything lands directly
   in `${couple_dir}`, every loop runs once, every reduction is a pass-through.
   This is what an existing single-ice-sheet experiment (`setup_name: pism`)
   wants — do *not* add `ice_domain: True` to it, or its component config will
   look for the forcing in the wrong place.

Single domain with `ice_domain: True` is fine too; the files then live in
`${couple_dir}/pism/` and the component config has to say so.

---

## 3. The ESM runscript (`awiesm.yaml`)

Nothing here knows how many ice sheets there are. Two things are coupling
specific — the four subjobs and the list of global files to wait for:

```yaml
general:
    setup_name: "awiesm"
    script_dir: "${general.esm_couplings_dir}"   # couplings/ of the esm_tools install
    files_to_wait_for:                # global products of ice2echam, no domain prefix
        - "latest_jsbach_init_file.nc"
        - "latest_gfw_atmo.nc"
        - "latest_jsbach_restart_file.nc"
        - "latest_veg_restart_file.nc"
        - "latest_target_orography.nc"
        - "latest_hdpara.nc"            # only with echam.river_routing (section 3b)
        - "landice_yearly_mass_loss.out"  # after the latest_* files (section 6)

echam:
    workflow:
        next_run_triggered_by: couple_out
        subjobs:
            couple_in:
                nproc: 1
                run_before: prepcompute
                script: coupling_ice2echam.functions
                script_dir: ${general.script_dir}/echam
                call_function: ice2echam
                env_preparation: ${general.script_dir}/envs/env_awiesm.py
                run_only: first_run_in_chunk
                skip_chunk_number: 1
            couple_out:
                nproc: 1
                run_after: tidy
                script: coupling_echam2ice.functions
                script_dir: ${general.script_dir}/echam
                call_function: echam2ice
                env_preparation: ${general.script_dir}/envs/env_awiesm.py
                run_only: last_run_in_chunk

fesom:
    workflow:                         # same shape, with
        ...                           #   coupling_ice2fesom.functions / ice2fesom
        ...                           #   coupling_fesom2ice.functions / fesom2ice
        ...                           #   and env_awiesm.py as well
```

Both components use **`env_awiesm.py`** (there is no separate `env_echam.py` /
`env_fesom.py` any more).

### Switches read from `echam:`

| key | default | effect |
|---|---|---|
| `update_ice_orography` | `True` | feed the ice sheet orography back into ECHAM |
| `update_glacial_mask` | `True` | feed the glacier mask back into ECHAM/JSBACH |
| `update_land_runoff` | `True` | feed the ice discharge into the runoff field |
| `oro_update_mod` | `1` | `0` = legacy (`OROMEA`/`GEOSP` from the low-res input), `1` = masked (`OROXXX` from T511, `OROMEA` from `${RES_echam}`). Modes 2–7 of the old tree no longer exist (see MIGRATION.md §4) |
| `oro_update_var` | `GEOSP` | ECHAM surface height that `echam2ice` hands to the ice sheet (`orog` in `atmosphere_file_for_ice.nc`), which the lapse-rate downscaling of temperature (PDD, dEBM) is taken against: `GEOSP` = surface geopotential / g from the monthly ECHAM output (default), `OROMEA` = mean orography from the ECHAM restart. `OROMEA` inherits any error of the low-resolution reference (`oro_lo_res_reference_file`, see the paleo note below: 9 K too warm over the Laurentide in 140k_eq_smallLIS), `GEOSP` comes from the high-resolution orography. Must be **exactly** `OROMEA` or `GEOSP` — the comparison is case sensitive and anything else aborts `echam2ice` with "You have to choose either GEOSP or OROMEA" (the old tree only tested for lowercase `geosp` and silently took the OROMEA branch for everything else, so old runscripts may carry `oromea` or a typo) |
| `oro_hi_res_parent_file` | `""` | T511 file (variable `oromea`) to start the accumulated high-res orography from on the first orography update, when `${COUPLE_DIR}/echam6_new_orography_before_calnoro_high_res.nc` does not exist yet. For a branch: the parent's file **from the branch year**. Empty = PI T511. Prefer this over copying the file into `couple/` by hand: only a file given here goes through the start check |
| `oro_hi_res_tolerance` | `100` | metres. That start file is accepted only if its anomaly against PI T511 matches the restart's `oromea` anomaly against the ECHAM-grid reference (`oro_lo_res_reference_file`, default `unit.24`; mean over the changed cells). Typical: consistent branch ~35 m, parent file of the wrong year ~480 m, PI start of a branched run ~700 m |
| `oro_hi_res_on_mismatch` | `abort` | above the tolerance: `abort` (exit 48), `reconstruct` (PI T511 + bilinear T511 remap of the restart anomaly, everywhere, so glacial ice on today's shelves is kept), `ignore` (use the start file anyway; leaves `GEOSP` ≠ `OROMEA`) |
| `oro_regrid_method` | `remapcon` | how the ice sheet's orography reaches the ECHAM grids. `remapcon` = area mean of all ice-grid cells per ECHAM cell (needs cell corners in `ice.griddes`; falls back to `remapbil` with a message if they are missing). `remapbil` = legacy, samples only the 4 ice cells around each cell centre and puts single fjords or nunataks (±1000 m) into `OROMEA` |
| `oro_ice_check` | `warn` | after each orography update, compares the new `OROMEA` with each ice domain's surface (`ice_surface.nc`, written by `pism2atmosphere`, remapped like the orography) on cells with more than `oro_ice_check_min_thk` (default `500`) m of ice, inside the domain's glacier mask and on land in `unit.24`. Prints the mean, mean \|·\| and 95th percentile \|·\| and writes `${couple_dir}/oro_ice_check_<domain>.txt`. Above `oro_ice_check_mean_tolerance` (default `50` m) or `oro_ice_check_p95_tolerance` (default `200` m): `warn` (go on), `abort` (exit 51); `off` = no check. With `oro_lo_res_source: high_res` (default) it compares `OROMEA − (REF_lo − remapcon(REF_hi))`, i.e. the area mean of the high-resolution orography, so the constant difference of the present-day reference pair (T63 `unit.24` vs T511: mean \|·\| ~60 m, up to 600 m at Greenland's margins) is not counted; that difference is printed separately. Only the surface change reaches ECHAM, so an offset present when the coupling starts stays for good; `orog_reference_pism: 1` removes it at the first coupling |
| `oro_lo_res_source` | `high_res` | where `OROMEA` comes from when the high-res (T511) orography is updated. `high_res` = ECHAM-grid reference (`oro_lo_res_reference_file`, default `unit.24`) + area mean of the high-res change, wherever the surface changed, so `OROMEA`, `GEOSP` and the CALNORO parameters describe the same surface (needs `unit.24` and the T511 reference; stops with exit 49 otherwise). `restart` = legacy, restart `OROMEA` + its own regridded anomaly |
| `oro_lo_res_reference_file` | `${INIT_DIR_echam}/unit.24` | ECHAM-grid orography that belongs to the T511 reference (`hi_res_init_oro`, PI T511 unless `paleo_time` says otherwise). Used for `OROMEA` with `oro_lo_res_source: high_res` and for the `A_lo` anomaly of the high-res start check. **Must be a present-day surface.** In paleo setups `unit.24` comes from a glacial tarfile (`LGM_glac1d`, …) and already holds the glacial ice sheets; then set it to the present-day `jan_surf` of the same resolution, e.g. T63: `/pool/data/ECHAM6/input/r0007/T63/T63GR15_jan_surf.nc`. See §3a |
| `oro_lo_res_reference_check` | `abort` | checks that reference against the T511 reference on its glacier cells (`GLAC` > 0.5): more than `oro_lo_res_reference_max_frac` (default `0.05`) of them > 500 m apart → `abort` (exit 49), `warn` (go on), `off` (no check). Cached in `${couple_dir}/oro_lo_res_reference.checked` |
| `albedo_on_glaciers` | `0.7` | albedo prescribed on new glacier points |
| `glacial_threshold` | `0.5` | glacier fraction above which a cell counts as glaciated |
| `paleo_time` | `pi` | background state used for the orography/land surface |
| `oro_high_res_reference_file` | see effect | T511 reference orography (`OROMEA`) the high-resolution orography path adds the ice sheet changes to (`hi_res_init_oro`). A file (exit 48 if missing), or `none` for the low-resolution path. Unset: on levante `/pool/data/ECHAM5/T511/T511_jan_surf.nc`, for `paleo_time: eot` the EOT file, for `omt` none; on any other machine none (low-resolution path), so set it there to use T511 |
| `calnoro_ld_library_path` | machine default | netcdf-fortran library directory CALNORO was linked against; defaults exist for levante and albedo |

**Glaciers, sub-grid orography and albedo inside a domain.** Inside each ice
domain's footprint the ice sheet decides; outside, the prescribed `unit.24`
state stays. The footprint is where the domain may hold ice:
`pism2atmosphere` writes `ice_domain_active.nc` (the PISM grid minus the cells
the prescribed front retreat keeps ice-free, `utils/ice_active_area.py`), and
an ECHAM cell is inside when at least half of it is covered. Inside, cells
with a `unit.24` glacier where the ice sheet has none get the albedo (`ALB`) of
the nearest land cell that is no glacier in `unit.24`, instead of keeping the
glacier albedo. This `ALB` only reaches the model as the JSBACH init file's
`albedo`, which JSBACH reads only with `use_albedo = .false.` (ECHAM does not
read `ALB` from `unit.24`). With `use_albedo = .true.`, as in the AWI-ESM 2.6
setups, land albedo comes from `albedo_soil_vis/nir` and `albedo_veg_vis/nir`
of the init file instead.

### 3a. Paleo setups: the orography reference (glacial `unit.24`)

`OROMEA` is built as

```
OROMEA = REF_lo + remapcon( HIGH - REF_hi )
```

where `HIGH` is the accumulated high-resolution orography (an absolute
surface: `REF_hi` plus every ice-sheet change), `REF_hi` the T511 reference
`hi_res_init_oro` (PI T511) and `REF_lo` its ECHAM-grid partner. That is only
right if `REF_lo` and `REF_hi` are **the same surface**. `REF_lo` used to be
hard-wired to `unit.24`. With a glacial tarfile `unit.24` already contains
the paleo ice sheets, so they were counted twice:

| 140k_eq_smallLIS, after 4 legs | PISM surface | `GEOSP`/g | `OROMEA` with glacial `unit.24` | `OROMEA` with PI T63 reference |
|---|---|---|---|---|
| Laurentide (ice > 500 m) | 2016 m | 1960 m | **3794 m** | 1953 m |
| Eurasia | 1676 m | — | 1971 m | 1609 m |
| Greenland | 2280 m | — | 2443 m | 2201 m |
| N. American ice-free land | 454 m | 405 m | 958 m | 414 m |

`echam2ice` hands `OROMEA` to the ice sheet as the ECHAM height
(`oro_update_var: OROMEA`), so the downscaled air temperature for dEBM was
0.005 K/m × 1780 m ≈ **9 K too warm** over the Laurentide: JJA −14.8 → +0.3 °C
in three couplings, dEBM SMB on the North American ice +3700 → −10300 Gt/yr.
`GEOSP` and the sub-grid parameters come from `HIGH` and were right.

The same pair is used by the high-res start check (§ `oro_hi_res_*`,
`A_lo = restart OROMEA − REF_lo`). With a glacial `unit.24` that anomaly is
"restart − glacial ice" and the check meaningless; it is what stopped
140k_eq_v3 with a "925 m mismatch". With a present-day `REF_lo`, on
140k_eq_v2's 3300 restart: PI T511 as start 317 m (rejected, correctly), the
run's own high-res file 127 m (old: 753 m and 388 m). The 127 m are legacy
`OROMEA` regridding errors of runs made with the old tree; branches from such
runs may need `oro_hi_res_tolerance` above 100 m.

A **fresh** paleo experiment stops at that check on its first orography
update if it starts from PI T511 (the restart has the glacial ice, PI T511
not; exit 48, 317 m above). Give it the parent's high-res file
(`oro_hi_res_parent_file`; a copy put into `couple/` by hand skips the
check) or use `oro_hi_res_on_mismatch: reconstruct`. `reconstruct` rebuilds
the restart anomaly everywhere, so glacial ice on today's shelves survives.
140k_eq_smallLIS, restart 3301, against the restart `OROMEA`: glacier cells
−2 m on average (mean |difference| 41 m); the 853 T63 cells with > 100 m of
glacial ice on today's ocean 851 m against 883 m; paleo ocean 4 m. Rebuilding
on land only lost that shelf ice (Hudson Bay without ice in `GEOSP`), and a
land mask that included the glacial shelves still lost 117 m there.
The price: the bilinear remap spreads coastal anomalies onto ocean points of
the T511 field, by hundreds of metres next to ice-covered coasts (up to
~1100 m; numbers in CHANGES-vs-REFERENCE.md). Those points only enter the
sub-grid parameters of coastal cells; `GEOSP`, `OROMEA` and the land-sea
mask are not affected by it.

**What to set** in a paleo runscript (T63 example):

```yaml
echam:
    oro_lo_res_reference_file: "/pool/data/ECHAM6/input/r0007/T63/T63GR15_jan_surf.nc"
```

Its present-day coastline is intended: `HIGH − REF_hi` is the full change
since present day, exposed shelves included. Without the setting the check
stops the coupling (exit 49) instead of silently doubling the ice. Present-day
setups need nothing: `unit.24` passes (greenland_only: 10 of 2031 glacier cells
> 500 m off, 0.5 %; LGM_glac1d: 1305 of 3292, 40 %) and `OROMEA` is
bit-identical to before (checked).

### 3b. River routes that follow the ice sheets (`river_routing`)

The HD model routes runoff and the ice sheets' meltwater (`gfw_atmo`) along the
flow directions of one `hdpara.nc`. With `river_routing` other than `none`,
`ice2echam` recomputes them at every coupling with DynamicHD (T. Riddick, run
from a container) from the surface ECHAM gets, and the HD model reads
`${couple_dir}/latest_hdpara.nc` from the second chunk on (from chunk 1 when
continuing another experiment, section 6b)
(`hdmodel.yaml`, `choose_echam.river_routing`).

| key (under `echam:`) | default | effect |
|---|---|---|
| `river_routing` | `none` | `none`: the start file all the time. `changed_catchments`: the start file, with every catchment whose routing changed taken from DynamicHD. `full`: DynamicHD's file everywhere, only for start files DynamicHD made (paleo setups) |
| `river_routing_start_file` | `hdmodel.hdpara_file`, else `<hdmodel input_dir>/hdpara.nc` | the routes the experiment starts with; copied once to `${couple_dir}/hd/hdpara_start.nc`, which stays the reference |
| `river_routing_min_change` | `50` | recompute only if the surface moved by more than this (m) in a 10' cell, or the glacier mask changed, since the last recomputation; otherwise the last file is kept |
| `river_routing_sif` | `/work/ab0246/a270077/containers/dynamichd_latest.sif` | the DynamicHD container |
| `river_routing_singularity_module` | `singularity/3.8.5-gcc-11.2.0` | module that provides `singularity` |
| `river_routing_tmpdir` | `$TMPDIR`, else `/tmp` | where singularity unpacks the image (~11 GB per call, removed afterwards) |
| `river_routing_base_orography` | ICE-5G 0k from the container | 10' file with `orog` and `sftgif` (%), the tool's present-day reference |

Needs `update_ice_orography: true` and the high-resolution orography path
(`oro_lo_res_source: high_res`): the tool gets base orography + the T511 surface
change, remapped conservatively to its 10' grid, so it sees the same ice sheets
as ECHAM. Land-sea mask: the start file's `FLAG`, which therefore never
changes. Glacier mask: PISM's ice (thk > 1 m) inside the domain footprints,
ICE-5G outside.

`changed_catchments` compares the tool with itself: a reference run on the base
orography (once per experiment) against the run on the current one. Changed
cells are those whose direction differs; the replaced region is the union of
whole catchments of the new routing that contain them, so no loop can form.
`utils/hd_merge_changed_catchments.py` merges and checks the file (HD's own
`hydrology_slm_invariants`, plus: every land cell drains to the ocean or a
sink); a failed check stops the coupling (exit 54).

After each switch, water in reservoir slots the new routes no longer use is
moved into the active slots of the same cell (`utils/hd_fold_restart.py`), in
the HD restart the next run starts from. HD never drains a slot above
`NINT(ARF_N)`. That restart is saved and restored around a rerun like the
ECHAM/JSBACH restarts.

Not with water isotopes (`with_wiso`): the isotope HD restart is not adapted,
so the coupling stops (exit 52). Only the last recomputation's inputs are kept
in `${couple_dir}/hd/` (~36 MB); the `hdpara_<date>.nc` files stay.

Cost: two container calls at the first coupling (reference and current),
then one per recomputation, about 20 s each with 0.6 GB of memory.
Exit codes: 52 options or inputs, 53 DynamicHD failed, 54 a check failed, 80 HD
restart missing. Files: `${couple_dir}/hd/` (static inputs, the tool runs per
chunk, `hd_update_report.txt`), `${couple_dir}/hdpara_<YYYYMMDD>.nc`.

Offline on `flextest_20261123`, year 3146, PI start file: 11 995 cells with a
changed direction, 811 catchments, 14.7 million km² replaced (Antarctica and
Greenland, 2 cells outside the domains), outlets moved for 7 % of the land
area; checks passed. The tool's present day differs from the PI file on 62 % of
the land directions (other routing method), which is why `full` is not for the
PI file.

Coupled test `rivertest_20261129` (copy of `flextest_20261123`, 3140–3142,
PISM Greenland and Antarctica, `changed_catchments`): routes recomputed before
3141 and 3142, HD ran on them, the parent's stranded 4.7 million m³ released
once; river discharge to the ocean (JSBACH stream `*_jsbach`, code 218
`disch`) within the reference run's interannual range, changed only at the
moved outlets; a rerun of a coupling gives bit-identical routes and restart.
The fold's log is `${couple_dir}/hd/hd_fold_restart.log`.

Mass: the merge keeps the start file's `FLAG`, the fold moves water only
between slots of the same cell, sinks are spread over the ocean inflow points
by HD as before, and every outlet has a T63 ocean cell within HD's search
radius. The update conserves water.

**Open questions (left as they are, 2026-11-30)**

1. *Outlets that move because of the method, not the ice.* Inside a replaced
   catchment every cell takes DynamicHD's direction, and DynamicHD routes
   differently from the hand-edited PI file. In `rivertest_20261129`, 3142,
   outlets moved for 7.34 % of the land: 5.54 % because of the ice, 1.80 %
   (2.7 million km², mostly Antarctica) only because of the method. Replacing
   fewer cells does not help: the downstream closure of the changed cells
   (offline variant v2) still leaves 1.58 % and starts taking 0.40 % of land
   outside the replaced region; the changed cells alone (v3) form loops (1690
   cells). The kept rule (whole catchments, v1) changes nothing outside.
   The residual would go only with a start file that DynamicHD made inside the
   domains, e.g. at the first coupling replace the PI routes of the catchments
   that drain the domains by the tool's base routing. That changes the routes
   once at the start, which is a choice for the experiment, not for the
   coupling.
2. *The container is not pinned.* The default `river_routing_sif` is
   `dynamichd_latest.sif` in another user's directory (3.5 GB, 2026-04-29). A
   new image under that name changes the routes without a trace. Keep a copy
   with its md5 and point `river_routing_sif` to it for production runs.
3. *Other dependencies:* module `singularity/3.8.5-gcc-11.2.0` with ~11 GB in
   `river_routing_tmpdir` per call; `cdo`, `ncdump`, `python3` with `numpy`
   and `netCDF4`; `update_ice_orography: true` with `oro_lo_res_source:
   high_res`; `latest_hdpara.nc` in `files_to_wait_for`. Not with water
   isotopes.

### Switches read from `jsbach:`

| key | default | effect |
|---|---|---|
| `jsbach_init_update` | `changed_cells` | how the JSBACH init file follows the new glacier mask. It is regenerated each coupling from the pool's maps (`jsbach_init_file`). `changed_cells`: the regenerated values are taken on cells whose glacier mask changed, `elevation`/`orography_std_dev` are also synced on orography-changed cells, and pre-existing ice-free cells with `soil_depth <= 0` receive regenerated soil fields, while the current `jsbach.nc` stays everywhere else (`utils/jsbach_merge_changed_cells.py`). `full`: the regenerated file replaces `jsbach.nc` everywhere (legacy). In both cases `utils/jsbach_update_restarts.py` updates the packed JSBACH, veg, and optional Yasso restarts directly (deglaciation pioneer state + `MaxLAI(cover_type)` from `lctlib.def`, clean glacier-advance LAI/carbon/soil resets, root-zone soil moisture, elevation sync, and trapped-cell self-healing; exit 79 without `lctlib.def`) |
| `jsbach_init_year` | `1850` | year of the pool's cover types and fractions in the regenerated file |
| `jsbach_init_dynveg` | `True` | regenerated file for dynamic vegetation |

### Switches read from `fesom:`

| key | default | effect |
|---|---|---|
| `use_icebergs` (or `fesom_use_iceberg`, or `general.with_icb`) | `False` | gates building the iceberg discharge in `ice2fesom` |
| `ice_discharge_target_grid` | `${echam.resolution}grid` | common grid used **only** when several domains have to be summed into one discharge file |
| `ice_discharge_remap` | `remapcon2` | cdo operator for that remapping |
| `iter_coup_regrid_method_ice2oce` | `INTERPOLATE` | `INTERPOLATE` / `REMAP` / `EXTRAPOLATE` |
| `iter_coup_interact_method_oce2ice` | `OCEANTEMPSALT` | what the ocean hands to the ice sheet (see §4) |
| `cell_area_fesom_file` | `fesom.mesh.diag.nc` | used by the hosing correction (was `fesom_cell_area_file`) |
| `constant_landice_hosing` | — | constant freshwater flux into one region of FESOM nodes (FESOM hosing region 2), on top of the ice sheet hosing. `0` = off. Stops (exit 46) if the node list is missing |
| `constant_landice_hosing_unit` | `Sv` | `Sv` (spread evenly over the region's node area) or `m/s` |
| `constant_landice_hosing_nodes` | `${couple_dir}/landice_nodes_in_region_2.out` | the region: FESOM node list, first line the number of nodes, then 1-based node numbers |
| `constant_landice_hosing_file` | — | old spelling: a file whose first line is the constant flux in m/s; the nodes as above. Without the node list it is skipped, as before. Ignored when `constant_landice_hosing` is set |
| `pyfesom_path` | `/pf/a/a270124/pyfesom2/` | pyfesom2 checkout |

### Freshwater from the ice sheets

Each ice domain's `pism2atmosphere` writes `total_ice_mass_loss_flux`
[kg m⁻² s⁻¹, mass gain positive]: ρ_ice · Δthk over the chunk (ρ_ice as PISM
ran with, from the restart's `pism_config`), its total set to PISM's own mass
budget for the chunk (`mass_loss_total`, see §4), minus the calving
(with `iceberg_coupling`, it goes to FESOM as icebergs) and minus the sub-shelf
melt (with `cavity_coupling`, FESOM melts the shelves in its cavities). This
one field goes to the ocean by two routes, both on by design, because they do
different things:

* **rivers**: `ice2echam` remaps it to the ECHAM grid, `gfw_atmo` → JSBACH HD
  (`lgfw`) → river mouths;
* **hosing**: `ice2fesom` integrates it over all domains and spreads it evenly
  over the FESOM ocean (`landice_yearly_mass_loss.out`, `use_landice_water`).

FESOM balances the `gfw_atmo` input internally, so the river route puts the
water where the ice sheet loses it but does not change the ocean's net
salinity. The net change comes from the hosing alone. The freshwater is
therefore not counted twice.

**Amounts are conserved.** The integral is taken on each ice grid with PISM's
own cell area dx·dy (`utils/ice_cell_area.py`), the area PISM books its mass
on. The copy on the ECHAM grid is corrected to exactly that integral after the
remapping (`utils/conserve_remapped_flux.py`; the log shows native and
remapped integral). Without that, `remapbil` (used when `ice.griddes` has no
cell corners) flipped the sign of the Antarctic 8 km integral in
`dual_hemisphere_t02`, and even `remapcon2` is 1–7 % off (NH 5 km −0.8 %,
Antarctica −6.6 %), because it conserves true spherical areas and not the
projected cells.

**The pattern is not.** Δthk includes the ice flow: where ice moves in, the
thickness grows without any mass being gained. Locally the field is therefore
not a runoff: interior thinning shows up as loss, thickening shelves and
margins as gain, so some ECHAM cells get negative `gfw_atmo` (HD then takes
water out there). Only the integral over a domain is the ice sheet's mass
change. Known limitation; a fix would take the pattern from PISM's local
terms (surface runoff, basal melt) and scale it to the integral.

**Constant hosing.** `constant_landice_hosing` adds a constant flux in one
region of FESOM nodes (keys above). FESOM gives each node the flux of the last
region that lists it, and region 1 is the whole ocean, so the value written
for region 2 is the ice sheet hosing plus the constant.

### Iceberg discharge: one file per domain, or one combined file

Per-domain files are **always** written to `${couple_dir}/<domain>/latest_discharge.nc`.

* **several domains** → `ICE_DISCHARGE_MERGE` defaults to `0`: list the
  per-domain files in the FESOM runscript (each with its own `basin_file`,
  `domain`, `scaling_factor`), every domain keeping its native ice grid:

  ```yaml
  disch_merged: false   # keep this list from the 2nd chunk on
  disch_file:
      - "${general.experiment_couple_dir}/pism_sh/latest_discharge.nc"
      - "${general.experiment_couple_dir}/pism_nh/latest_discharge.nc"
  ```

  `disch_merged: false` is needed: by default (`true`) `fesom-2.6.yaml` sets
  `disch_file` to the single `${couple_dir}/latest_discharge.nc` from the second
  chunk on, replacing the list, and the iceberg plugin then stops ("disch_file
  and basin_file must both be lists or both be single paths").

* **one domain** → `ICE_DISCHARGE_MERGE` defaults to `1`: a single
  `${couple_dir}/latest_discharge.nc` on the native grid, as before.

* To force a combined file for several domains, export
  `ICE_DISCHARGE_MERGE=1` **and** set `ice_discharge_target_grid` — otherwise
  the run stops with exit 73, because the native grids differ.

---

## 4. An ice domain runscript (`pism_nh.yaml`)

```yaml
general:
    setup_name: pism_nh              # must match model2.setup_name exactly
    script_dir: "${general.esm_couplings_dir}"
    nyear: 10
    files_to_wait_for:               # relative to ${couple_dir} -> domain prefix
        - "pism_nh/latest_atmo_forcing_file.nc"
        - "pism_nh/latest_ocean_forcing_file.nc"

pism_nh:
    version: "github1.2.1"
    resolution: "5km"
    domain: "greenland"              # PISM's own domain name, unrelated to the ice domain
    pool_dir: "..."
    spinup_file: "..."
    ex_interval: "monthly"

    ablation_method: "DEBM"
    debm_path: "..."
    lapse_rate: -0.005
    iceberg_coupling: 1

    workflow:
        next_run_triggered_by: couple_out
        subjobs:
            couple_in:
                nproc: 1
                run_before: prepcompute
                script: coupling_awiesm2pism.functions
                script_dir: ${general.script_dir}/pism
                call_function: awiesm2pism
                env_preparation: ${general.script_dir}/envs/env_ice.py
                run_only: first_run_in_chunk
            couple_out:
                nproc: 1
                run_after: tidy
                script: coupling_pism2awiesm.functions
                script_dir: ${general.script_dir}/pism
                call_function: pism2awiesm
                env_preparation: ${general.script_dir}/envs/env_ice2awiesm.py
                run_only: last_run_in_chunk
```

`env_ice.py` / `env_ice2awiesm.py` replace the old `env_pism.py` /
`env_pism2awiesm.py`. They export the same `*_pism` variables, plus
`ICE_DOMAIN` (this domain) and `ICE_DOMAINS` (all of them).

### Switches read from the domain's own section

| key | default | effect |
|---|---|---|
| `regrid_method` | `DOWNSCALE` | atmosphere→ice: `DOWNSCALE` / `DYN_DOWNSCALE` / `INTERPOLATE` / `REMAP` |
| `ablation_method` | `PDD` | `PDD` / `DEBM` / `EBM` |
| `debm_path`, `debm_beta`, `debm_obl` | —, `999`, `23.441` | dEBM executable and parameters |
| `downscale_temp`, `downscale_precip` | `1`, `1` | downscale temperature / precipitation to the ice grid |
| `lapse_rate` | `-0.005` | lapse rate used by the downscaling |
| `reduce_temp`, `reduce_temp_by` | `0`, `1` | uniform temperature offset |
| `temp2_bias_file` | — | temperature bias correction field |
| `multi_year_mean_smb` | `1` | average the SMB over the chunk instead of using the last year |
| `use_ymonmean` | `0` | use a monthly climatology of the chunk |
| `iter_coup_interact_method_oce2ice` (or `ocean_ablation_method`) | `OCEANTEMPSALT` | `DIRECT` / `OCEANTEMP` / `OCEANTEMPSALT` / `PICO_OCEAN` / `TEMP2FLUX` / `TEMPSALT2FLUX` / `MIXED` |
| `PICO_basins_only_file` (or `basin_file`) | — | file holding the PICO `basins` field, required by `PICO_OCEAN`. Must be on the same grid as the domain's ocean forcing. Both spellings are accepted: the dual-hemisphere tree used the first, the single ice sheet tree the second |
| `iceberg_coupling` | `False` | this domain delivers ice→ocean forcing / iceberg discharge. The calving (PISM's discharge, chunk mean) then goes to FESOM as icebergs and is taken out of the mass loss sent to the rivers and the hosing; must match FESOM's `use_icebergs` (else exit 74). With `geometry.front_retreat.prescribed.file` in `kv_pairs` the discharge is 0 wherever that file allows no ice (e.g. Tibet), since PISM books cleared ice there as discharge |
| `mass_loss_total` | `pism_budget` | total of the mass-loss flux. Δthk (restart at the end minus the chunk's input) also holds whatever happens to the input when PISM starts from it (regridding, bootstrapping): −518 instead of −662 Gt/yr for Antarctica in `dual_hemisphere_t02`. `pism_budget`: the total is set to the chunk mean of PISM's scalar budget (the `*_ts_*.nc` of all runs of the chunk, joined: surface + basal mass flux + discharge, + conservation error if written), the pattern stays that of Δthk; both totals are logged. If a run's ts file or the variables are missing: a warning, Δthk kept. `thk_difference`: Δthk's own total (legacy) |
| `cavity_coupling` | `False` | FESOM resolves the melt under this domain's ice shelves in its cavities (`use_cavity`). PISM's sub-shelf melt (`basal_mass_flux_floating`, chunk mean) is then taken out of the mass loss sent to the rivers and the hosing, so that it reaches the ocean once. Needs `basal_mass_flux_floating` in PISM's extra output (else exit 42). Set it only for domains whose shelves lie in FESOM's cavity mask (Antarctica). Checked in `ice2fesom` against FESOM's `use_cavity` (as the runscript sets it; only if it does not, from the `namelist.config` in the run's config folder, which can be left over from an interrupted prepare): `cavity_coupling: 1` without FESOM cavities stops with exit 75 (the melt would reach the ocean nowhere); Then the geometry: each domain's floating ice at the end of its chunk (`ice_floating.nc`, written by `pism2atmosphere` from PISM's own `mask` = 3 of the last extra output step, so PISM's sea level is respected; without `mask` from thk/topg at sea level 0, with a note) is put on the FESOM nodes and compared with FESOM's cavity nodes (`cavity_depth@node.out` in the mesh). A domain without `cavity_coupling` that has ≥ 10 % of its floating nodes in cavities stops with exit 75 (that melt would reach the ocean twice; below 10 % a warning). A domain with `cavity_coupling` but no floating ice in the cavities at all stops too. The share of a domain's floating ice outside FESOM's cavities is logged; that melt reaches the ocean nowhere (warning from 10 %; `dual_hemisphere_t02`: 20 % for Antarctica). Without `ocean.griddes` or `cavity_depth@node.out` only the flag check above is done |
| `thk_threshold` | `5.0` | ice thickness above which a cell counts as glaciated |
| `select_min_glacial_depth` | `1` | glacial mask criterion |
| `glacial_mask_from_pos_smb` | `1` | ECHAM glacier mask: `1` = ice thicker than `thk_threshold` **or** positive SMB, `0` = ice thickness only (ice-free land with positive SMB does not become glacier) |
| `orog_reference_pism` | `1` | reference the orography anomaly is taken against. **Only `0` or `1`**, checked like `oro_update_var`: anything else stops `pism2atmosphere` with exit 43. `0` = legacy (anomaly against this chunk's PISM input every chunk); `1` = at the first coupling of each ice domain hand ECHAM the absolute ice sheet surface (ECHAM's orography becomes the ice model's there), afterwards only the change over each chunk. "First" = no earlier `ice_file_for_atmosphere.nc` in the domain's couple dir (repeat-safe via `ice_orog_absolute.chunk`); not tied to a chunk number |
| `orog_surface_definition` | `physical` | surface height handed to the atmosphere. `physical` = what is actually there above sea level: `topg+thk` on grounded ice and land, the freeboard on floating ice, 0 over open ocean. `thk_plus_topg` = legacy, `topg+thk` everywhere (the bed depth over open ocean, so a retreat onto a marine bed pulled ECHAM's orography below sea level). Anything else: exit 49 |
| `sea_level_coupling` | `none` | the sea level PISM runs with (section 4a): `none` PISM's constant 0; `global_mean` the barystatic change of all ice domains; `selen` the sea surface change from SELEN on the PISM grid. Read by the component config, which stages the file and adds the PISM options. The AWI-ESM runscript must set `general.sea_level_coupling` to the same or more (exit 56); with `selen` there, a domain that does not read SELEN's field gets a notice in the `ice2echam` log |
| `sea_level_forcing` | `0` | **not used any more** (only a warning): its file counted only the domain's own ice, was written only with monthly extra output and reached PISM nowhere. Use `sea_level_coupling` |
| `ocean_depth_mean` | `wet`, or `legacy` with `ANOMALY_OCEAN_*` | how the ocean temperature/salinity handed to PICO or `th` is reduced to one layer; points below the sea floor (FESOM writes T = S = 0 there) are never used. `wet` = mean over the water between `ocean_depth_top` and `ocean_depth_bottom`, each level weighted by the metres of water it stands for (layer between the midpoints to its neighbours, cut to the range); where the sea floor is shallower than `ocean_depth_top`, the deepest water above it. `bottom` = the deepest wet level not deeper than `ocean_depth_bottom`: the water at the sea floor on the shelf, the water at `ocean_depth_bottom` in deeper ocean (PICO is calibrated with shelf bottom water); `ocean_depth_top` is not used. `legacy` = the old plain mean over FESOM levels 1–20 after the regridding, the zeros below the sea floor included (shelf salinity far too low); the depth range is ignored. Unset, it is `legacy` when ocean anomaly forcing is on, because `BASE_STATE_OCEAN_FNAME` was made with the old mean and only the same mean cancels its errors: set `wet` or `bottom` once the base state is made with it. Anything else: exit 17 |
| `ocean_depth_top`, `ocean_depth_bottom` | `0`, `410` | depth range in m below sea level, both ends included, for `ocean_depth_mean: wet` (`bottom` uses only `ocean_depth_bottom`). `0`–`410` m = FESOM levels 1–20, the range used before. Stops with exit 16 if no ocean level lies in the range |
| `ANOMALY_AIR_TEMPERATURE`, `ANOMALY_PRECIPITATION` | `0` | atmospheric anomaly coupling; need `REFERENCE_ATMOS_FNAME` and `BASE_STATE_ATMOS_FNAME` |
| `ANOMALY_OCEAN_TEMPERATURE`, `ANOMALY_OCEAN_SALINITY` | `0` | ocean anomaly forcing per ice domain: `theta_ocean` / `salinity_ocean` = reference + (ocean model − base state), salinity clipped at 0. Needs `REFERENCE_OCEAN_FNAME` and `BASE_STATE_OCEAN_FNAME` in the domain's section (PISM names, domain grid); stops with exit 2 if either is missing |
| `chunk_size` (in the `modelN` block) | — | the domain's own chunk size; each domain may have its own |

---

### 4a. Sea level from all ice sheets (`sea_level_coupling`)

Without it PISM runs at sea level 0 and each ice sheet only knows about
itself. With it the sea level each PISM domain sees follows the ice of every
coupled domain. Set it in both runscripts:

```yaml
# awiesm.yaml (AWI-ESM side: computes it)      # pism_nh.yaml / pism_sh.yaml (reads it)
general:                                        pism_sh:
    sea_level_coupling: global_mean                 sea_level_coupling: global_mean
```

Do not also put a `sea_level:` block under the domain's `couplers:` (PISM
would get `-sea_level` twice).

**`global_mean` (stage 1).** One number for the whole ocean, the barystatic
change since the start of the coupled run:

    delta_SL = − Σ_domains ΔV_af · ρ_ice / ρ_fresh water / A_ocean

V_af is the grounded ice volume that does not displace sea water. This is
PISM's own `sea_level_rise_potential`, summed over every domain: same formula,
densities and ocean area (3.625e14 m²), and the same cells. PISM counts only
ice thicker than `output.ice_free_thickness_standard` (10 m, read from the
file's `pism_config`). Without that cut, thin margin ice added about 1 mm on
Greenland, varying by up to 0.26 mm between couplings. So Antarctica sees
Greenland's loss and the other way round.

V_af is taken at the fixed sea level of the start of the coupled run (that of
the reference input), not at the coupled sea level PISM runs with. A sea
level change alone moves no ice, so it must not count. PISM's
`sea_level_rise_potential` uses the current sea level, and that would feed
back: a uniform rise δ over Antarctica's 5.9e12 m² of marine-based ice books
another 1.7 % of δ. With SELEN's local fall near Antarctica it booked
−0.55 mm by year 30 of `sltest_20261130` (1.2 % of the signal). While the
coupled sea level is 0, V_af equals PISM's time series to 1e-14 m.
SELEN's load uses the same cells and the same fixed sea level.

How it runs:
- Every domain's `pism2atmosphere` writes V_af of the chunk's input and
  restart to `<domain>/ice_sea_level.dat`. The first one is kept as
  `sea_level_reference.dat`, the start of the coupled run.
- `ice2echam` adds them up after all domains have delivered, so the coupling
  needs `ice_to_echam` (otherwise the next couple_in stops with exit 58). It adds one record
  at each domain's own end-of-chunk time to `<domain>/sea_level_history.dat`.
  A rerun replaces its record.
- `ice2echam` also writes `<domain>/latest_sea_level_forcing.nc` (`delta_SL(time)`,
  in m, on PISM's time axis) and a line in `${couple_dir}/sealevel/sea_level_report.txt`.
- PISM reads that file through `-sea_level constant,delta_sl`. It interpolates
  linearly between the records and keeps the last value beyond them (tested
  with pismr 1.2.1). So during a chunk PISM runs with the value from the end
  of the previous chunk: constant within the chunk, one chunk late.
- Before the first coupling the domain's couple_in starts the history with 0
  at the time of the PISM input. Afterwards couple_in stops with exit 58 if
  the history does not reach the input's time, i.e. the AWI-ESM side did not
  add the last coupling. To start again from 0, remove `sea_level_history.dat`
  and `sea_level_reference.dat` in the domain's couple directory.

Stage 1 is right far from the ice and wrong near it. Near a shrinking ice
sheet the sea actually falls: the sheet pulls less water towards it and the
land rises. That matters for grounding lines. Stage 2 handles it.

**`selen` (stage 2).** The sea surface change on each PISM grid from SELEN4
(Spada & Melini 2019, GMD 12, 5055). SELEN includes self-gravitation, a
viscoelastic Earth (VM5a) and rotation. It runs every
`sea_level_selen_interval` years of the coupled run, in `ice2echam` after
stage 1. Stage 1 still runs every coupling, so the scalar history and its
checks stay.

What SELEN gets:
- The load is the change since the start of the coupled run of PISM's ice
  thickness above flotation, from all domains.
- It is summed from PISM's cells onto SELEN's equal-area pixels (R44: 75 692
  pixels, about 46 km), so the mass is exactly PISM's.
- The load sits on SELEN's present-day state (ICE-6G ice, ETOPO 2022
  bedrock), which is assumed to be in equilibrium at the start.
- Pixels with a load change are kept grounded in SELEN, so SELEN cannot drop
  load or move shorelines because PISM's ice differs from ICE-6G.
- Above-flotation thickness is the right load for marine ice too: the part
  below flotation is replaced by sea water of the same mass.

SELEN cannot continue a run. Every step solves the whole history again; the
history is kept in `${couple_dir}/sealevel/selen_load.nc`.

**SELEN's state (`sea_level_selen_state`).** Two ways to give SELEN the ice:

- `anomaly` (default, as above): SELEN's present-day Earth plus the coupled
  load change. The set of pixels kept grounded is the union over all steps
  SELEN is handed, so an earlier step's result depends on how long the run
  is: each coupling re-solves the history with the set known then, and a run
  over the whole history later gives slightly different values (0.08 mm in
  the alltest replay, 4–9 mm at steps 1–3 for the LIG run H133, where ice
  comes and goes over today's ocean). The start is today's Earth: right for
  present-day Greenland and Antarctica, wrong for a glacial start (today's
  coasts, today's ice).
- `pism`: inside the ice domains SELEN gets PISM's own state, with ETOPO and
  ICE-6G outside. The pixels whose area PISM's grid covers by more than half
  take the area mean of PISM's bed at the start of the coupled run (relative
  to its fixed sea level) as `topo.pix`, and an ice column at every step built
  so that SELEN's grounding rule (ocean where `topo + 0.931 h < 0`) gives
  exactly PISM's ice above flotation in the pixel: `h = h_af + depth·1000/931`
  where PISM has grounded ice, floating (no load) elsewhere. SELEN then
  decides grounding and moves shorelines itself: no forced set, results do not
  depend on the run length (bit-identical in the tests), a deglaciating marine
  basin floods, and a glacial start has its own coasts. The load equals
  PISM's mass at every step (the step prints the check). Not covered: glacial
  rebound still under way at the start (background GIA). History in
  `selen_state.nc`; a run cannot switch states (the step stops).

What PISM gets: `<domain>/latest_sea_level_forcing_2d.nc`, read through
`-sea_level constant,delta_sl_2d`. PISM regrids it and keeps it until the
next SELEN step. The field is the sea surface change, not the relative sea
level S = N − U:
- PISM's Lingle–Clark already moves `topg`, so S would count the uplift twice.
- SELEN's N is in the centre-of-mass frame, and its uplift U carries a
  degree-1 translation of the solid Earth (2–3 mm far from Greenland for 6 mm
  of global rise) that PISM's bed never has.
- So PISM gets N − U(l=1), the sea surface seen from the centre of the solid
  Earth. Far from the ice this equals S within 0.5 mm (Greenland test); near
  the ice the uplift is left to Lingle–Clark.

| key (under `general:` of the AWI-ESM runscript) | default | effect |
|---|---|---|
| `sea_level_coupling` | `none` | `none` / `global_mean` / `selen` |
| `sea_level_selen_dir` | `/work/ab0246/a270124/software/selen` | SELEN build: `sle.exe`, `sha.exe`, `DATA/` (unpacked) |
| `sea_level_selen_gf_dir` | `<selen_dir>/gf/VM5a_dt0.1kyr_n100` | Green's functions (`ebu`, `ebg`, `ebv`, `gamma-REV`) made by `LOVE-NUMBERS/TABOO.sh` for **this interval**. Their step length (from the `.cfg` next to them) must equal the interval, and their number of steps limits the run (100 steps × 100 yr = 10 kyr) |
| `sea_level_selen_interval` | `100` | years between SELEN steps; a multiple of the coupling length |
| `sea_level_selen_resolution` | `44` | Tegmark resolution of the pixels |
| `sea_level_selen_lmax` | `128` | maximum harmonic degree (about 160 km) |
| `sea_level_selen_layers` | `5` | mantle layers of the Earth model (VM5a: 5) |
| `sea_level_selen_rotation` | `2` | 0 none, 1 classical, 2 revised rotation theory |
| `sea_level_selen_iterations` | `2,2` | external, internal iterations |
| `sea_level_selen_threads` | `16` | OpenMP threads (the couple-in runs inside the compute job) |
| `sea_level_selen_state` | `anomaly` | `anomaly`: SELEN's present-day Earth plus the coupled load, pixels with a change kept grounded; `pism`: PISM's own bed and ice inside the domains, grounding decided by SELEN (glacial starts, ice on today's ocean). See above |

Build (once): clone github.com/geodynamics/selen, then:
1. `gunzip -k DATA/*.gz`;
2. `make` in `src/` and `LOVE-NUMBERS/src/` with `gcc/11.2.0-gcc-11.2.0`;
3. run `sh TABOO.sh <cfg>` with `NN` steps of `interval/1000` kyr.

The SH tables (`sha.exe`, about 1 GB for R44/L128) are made at the first step
in `${couple_dir}/sealevel/`.

Cost per SELEN call, R44/L128 on 16 threads (login node), with the coupling's
own steps:

| steps | time |
|---|---|
| up to 3 | 67 s |
| 50 | 271 s |
| 100 | 476 s |
| 100, LMAX 64 | 120 s |

Every 100 years over 10 kyr that is about 100 calls and 7 hours in all, spent
in the couple-in of the compute job.

Checked offline:
- the Legendre functions and longitude table against SELEN's own (2e-5);
- Greenland losing 1 m of ice: the sea falls near Greenland, and far away S
  is 1.08–1.18 times the ocean mean;
- three couplings on `flextest_20261123` (10-year steps): SELEN's
  ocean-average sea level equals stage 1 within 0.6 %, the difference being
  SELEN's ocean area against PISM's;
- a rerun gives the same field;
- pismr 1.2.1 reads the file.

Coupled test `sltest_20261130` (3140–3142, SELEN every 10 years): the PISM
side starts the history and reads the field, stage 1 equals the sum of both
domains, and SELEN steps 1 and 2 (85 s each) give 0.6 % above stage 1. It
found one bug, fixed since: SELEN took the elapsed time from the start
file's time. Antarctica's start file is at year 60013 and its first chunk
at 61850, which gave 1847 years against Greenland's 10 (exit 57). The
elapsed time now counts from the end of the first chunk plus that chunk's
length from its dates. Replayed offline with the current code (fixed sea
level, 10 m cut) on the run's restarts: stage 1 equals an independent
recomputation to 1e-6 m in each domain, and SELEN is 0.54–0.57 % above stage
1 at steps 1–3.

What stays (P8 of the plan):
- Sea level reaches PISM up to one interval late.
- No background GIA from the last glacial cycle (optional for
  present-day-like starts, not implemented).
- Ocean thermal expansion, mountain glaciers and ice outside the domains are
  not in the load.
- Coastline migration caused by the coupled change itself is ignored, beyond
  SELEN's own topography.

With a sea level other than 0:
- The surface height for ECHAM (`orog_surface_definition: physical`) is
  taken above PISM's own sea level (`effective_sea_level_elevation` in the
  file): `max(topg + thk − sl, freeboard)`.
- The floating-ice fallback without PISM's mask uses that sea level too.
- ECHAM's and FESOM's coastlines stay fixed.
- The ocean depths for PICO and the three-equation melt are taken below sea
  level 0. That is off by the sea level change (centimetres to metres), which
  is left as it is.

Exit codes:
- 56: options, a missing SELEN build, or Green's functions missing or for
  another step length, layer count or a lower degree (checked at every
  coupling, not only at a SELEN step), or a domain that reads more than the
  AWI-ESM side computes;
- 57: a computation failed. For SELEN this includes Green's functions with
  fewer steps than the run needs, and the domains being at different times
  since the start. On the ice side: the start file of the coupled run (named in
  `sea_level_reference.dat`) is gone, so V_af cannot be taken at the start's
  sea level;
- 58: PISM would start on an old sea level.

Files: `sealevel/coupling_sealevel.functions`, `utils/sea_level_barystatic.py`,
`utils/sea_level_selen.py`. In `${couple_dir}/sealevel/`:
- `sea_level_report.txt`, `selen_report.txt`;
- `selen_load.nc`;
- `selen_run/` (the last run, with `sle.log`);
- the SH table and the pixel maps.

## 5. Shell-only switches

Not in the yaml — export them in the environment if you need them:

| variable | default | effect |
|---|---|---|
| `ISM_TO_ECHAM_reset_glac_in_ice_domain` | `1` | clear the prescribed `unit.24` glacier fraction wherever any ice domain is active. `0` keeps the prescribed field |
| `ICE_DISCHARGE_MERGE` | `1` for one domain, `0` for several | write a single combined `latest_discharge.nc` |
| `WETDRY_ICE_DOMAIN` | first domain that has the file | which domain shapes the FESOM wet/dry mesh (that step handles only one; see README §6) |
| `ADD_UNCHANGED_ICE` | `0` | VILMA: add the unchanged ice outside the domains |
| `PDD_ICE_SURFACE_TEMP` | `1` | PDD path: also write `ice_surface_temp` = min(time-mean `air_temp`, 273.15) into `atmo_given_file.nc`. `0` writes the plain temp+precip file |
| `OCEAN_TEMP_LOWER_THRESHOLD` | `-260.` | floor for the ocean temperature anomaly |
| `OCEAN_SALT_LOWER_THRESHOLD` | `0.0` | floor for the ocean salinity anomaly |

---

## 6. Before you submit

* `script_dir:` and `env_preparation:` must be **absolute** (or via
  `${general.script_dir}`). A path starting with `.` is resolved against the
  runscript directory, not against `script_dir`, and would silently miss.
* `general.setup_name` of each ice runscript == `setup_name` in its `modelN`
  block == the directory name under `configs/components/`.
* `general.ice_domains`, if you use it, is comma separated — ESM-Tools writes
  the coupling environment as unquoted `export KEY=VALUE`, so no exported value
  may contain a space.
* `files_to_wait_for` on the ice side carries the domain prefix; on the ESM side
  it does not (those files are global).
* `files_to_wait_for` is what keeps `prepcompute` from copying restarts that the
  couple-in is still editing. `ice2echam` removes its `latest_*` products when it
  starts and writes them again after its restart edits; `prepcompute` waits for
  every listed file before it copies anything. A file still missing after
  `general.files_to_wait_for_timeout` seconds (default 900, per file) stops the
  job with an error naming it; nothing is copied. Raise the timeout on a slow
  file system. (Before 2026-12-21 the wait gave up silently after 15 minutes and
  copied whatever was there.)
  List only files your settings produce, or every coupling stops:

  | file | written only with |
  |---|---|
  | `latest_target_orography.nc` | `echam.update_ice_orography` (default on) |
  | `latest_gfw_atmo.nc` | `echam.update_land_runoff` (default on) |
  | `latest_hdpara.nc` | `echam.river_routing` (section 3b) |

  The other files of the list above are written with every setting:
  `latest_jsbach_restart_file.nc` and `latest_veg_restart_file.nc` point at the
  unedited restarts when `update_glacial_mask` is off, and
  `landice_yearly_mass_loss.out` is written with an ice sheet hosing of 0 when
  no ice domain delivers a discharge field.
  `landice_yearly_mass_loss.out` is the one listed file that keeps its name
  from year to year: `ice2fesom` removes last year's when it starts. It runs in
  parallel with `prepcompute`, so keep the file after the `latest_*` files in
  the list. `prepcompute` checks the files in list order, and the `latest_*`
  files appear only after the ECHAM restart edits, minutes after `ice2fesom`
  has started. Listed first, the wait could take last year's file.
* If an ice domain does not deliver, `ice2echam` now names the missing files and
  stops with exit 72 instead of failing later inside `cdo`.
* Set `PYTHONDONTWRITEBYTECODE` so the resubmission cannot fall over while
  caching the bytecode of an `env_*.py` module (seen as
  `ValueError: unmarshallable object` after a finished run):

  ```yaml
  computer:
      add_export_vars:
          PYTHONDONTWRITEBYTECODE: 1
  ```

  It belongs in every component runscript, not in the coupling runscript --
  each component writes its own `.run` script. All `examples/` runscripts
  carry it.
* If a domain's ice grid description has no cell corners (check with
  `grep -c '^xbounds' ${couple_dir}/<domain>/ice.griddes`), the masks and the
  discharge are regridded with `remapbil` instead of `remapcon2` and a warning
  is printed. That is not conservative; stage an `ice.griddes` with
  `xbounds`/`ybounds` for that domain if the discharge has to conserve mass.
* Syntax check of the shell layer:
  `bash -n general/*.functions echam/*.functions fesom/*.functions pism/*.functions vilma/*.functions`

### 6b. Continuing in a new experiment (`iterative_coupling_continues`)

An experiment cannot change its PISM chunk length, so a change of
acceleration (e.g. 1:20 → 1:5) means a new experiment that starts where the
old one stopped. Normally chunk 1 of an experiment is the start of the
coupling:

- the couple-in subjobs are skipped (`skip_chunk_number: 1`);
- `prepcompute` does not wait for `files_to_wait_for`;
- ECHAM runs without `lgfw` and `lupdate_orography`;
- JSBACH starts from the scenario file, not `latest_jsbach_init_file.nc`;
- HD keeps its own `hdpara.nc`;
- FESOM has no ice-sheet water (`use_landice_water`) and reads `ini_disch_file`.

The new experiment would lose one coupling. With

```yaml
general:                          # coupling runscript (awiesm_pism.yaml)
    iterative_coupling_continues: true
```

its chunk 1 couples like any later chunk: all of the above take the "later
chunk" branch (ESM-Tools sets `general.first_coupling_chunk: false`, which the
component configs, `workflow.skip_cluster`, `prepcompute` and `env_awiesm.py`
read). Leave the runscripts' `skip_chunk_number: 1` as it is. Leave
`files_to_wait_for` as it is too: chunk 1 now waits for those files.

Recipe:

1. Let the old experiment end after a PISM chunk, so its last PISM output
   (`<domain>/ice_file_for_atmosphere.nc`, `latest_*` forcing) is in its
   couple directory and no AWI-ESM chunk has used it yet. It must have
   coupled at least once (an AWI-ESM couple-in after a PISM chunk): only then
   do the sea-level history, the river routes and the accumulated orography
   exist. Otherwise the new
   chunk 1 stops with exit 78: the copied stamp record
   `ice_file_for_atmosphere.used` shows that output as used. (The script
   below warns about it.) AWI-ESM must be the first model of the coupling,
   as in all `examples/`.
2. Run the new experiment's check mode once (`esm_runscripts … -c`). This
   creates its directory. Use the old experiment's runscripts, with the
   changes below.
3. Stage the coupling state:

   ```
   couplings/utils/continue_experiment.sh <old experiment dir> <new experiment dir>
   ```

   It copies the old `couple/` into the new one, except
   `sealevel/{sea_level_report,selen_report}.txt` (they count the old
   experiment's chunks). Links into the old `couple/` (the `latest_*`
   products) are pointed at the copy. It also copies the last ECHAM, JSBACH and HD
   restarts into the new `restart/<component>/`, renamed to the new expid. They
   are copies because `ice2echam` edits them in place in chunk 1. It changes
   nothing in the old experiment. It refuses to write over a new `couple/`
   that holds files (the empty folders from the check mode are fine). At the
   end it prints the runscript keys.

   With `--slim` (`continue_experiment.sh --slim <old> <new>`) it leaves out
   the dated files of earlier couplings (`gfw_atmo_<dates>.nc`,
   `target_orography_echam6_<dates>.nc`, per-chunk PISM forcing, …). No
   coupling reads them again. It keeps the newest of each kind, every link
   target and the HD routes in use (`utils/continue_experiment_slim.py`). The
   list of what was left out is written to
   `<new>/continue_experiment_slim_excluded.txt`. Example:
   `140k_trans_v2_from_136ka`, 40 couplings: 41 of 48 GB left out. Without
   `--slim` everything is copied.
4. Runscript changes for the new experiment:
   - `general.iterative_coupling_continues: true`.
   - `echam`: `lresume: true`, `ini_parent_exp_id: <new expid>`,
     `ini_parent_date: <date of the last restart>`,
     `ini_parent_dir: <new experiment>/restart/echam/`. JSBACH and HD follow
     ECHAM (`<ini_parent_dir>/../jsbach`, `../hdmodel`, own expid), so they
     need no keys; remove `ini_parent_*` overrides for them.
   - `fesom`, `oasis3mct`: `lresume: true`, parent = the old experiment
     (`ini_parent_dir: <old>/restart/<component>/`). The coupling does not edit
     these restarts.
   - Each PISM domain: start from the old experiment's last PISM restart.
     PISM time runs on.
   - AWI-ESM dates run on (the year after the last restart). The new PISM
     chunk length goes into `pism_*.yaml` and the coupling runscript as usual.
5. Keep the old experiment's PISM input of the coupling start on disk.
   `sea_level_reference.dat` names it (`sea_level_of`). Every coupling
   takes V_af at that file's sea level.
6. With `sea_level_coupling: selen`: a SELEN step runs only when a coupling
   ends exactly on a multiple of `sea_level_selen_interval` years after the
   coupling start (PISM time); a step that is missed stops the next one with
   exit 6. So start each new experiment at a multiple of the interval after
   the coupling start (with a 100-year interval: 2000, 6000, … PISM years). In
   general, the elapsed time at the split must be a multiple of the new PISM
   chunk length, and the interval a multiple of every chunk length used.

What `ice2echam` checks in the new chunk 1 (exit 81 names everything missing):

- each domain's `ice_file_for_atmosphere.nc`;
- with sea level coupling: `sea_level_reference.dat`, `sea_level_history.dat`
  and the file named by `sea_level_of`;
- with the orography update and a T511 reference:
  `echam6_new_orography_before_calnoro_high_res.nc`;
- the undated ECHAM restart link (and the JSBACH/veg links with the glacier
  mask update);
- with `river_routing`: `hd/last_update` and an HD restart before the chunk;
- the model inputs `ice2echam` reads: `input/echam/unit.24`, `unit.90`,
  `unit.91`, `input/jsbach/jsbach.nc`, `lctlib.def`. In the new chunk 1 the
  couple_in runs before `prepcompute` has staged them, so `ice2echam` first
  copies each missing one from the source `prepcompute` uses next
  (`jsbach.nc` from the copied `latest_jsbach_init_file.nc`, as a copy: the
  coupling regenerates it). Exit 81 only if a source is missing.
  (smallLIS_core2_splittest2_136ka stopped with exit 49, then 42, before this.)

Without them the coupling would not fail but quietly start over: orography
from PI T511, sea level from 0, rivers from the start routes. SELEN's load
history is not in this list: the step for the coupling that ended the old
experiment runs only now, so after a split at the first interval there is none
yet. If it is missing later, SELEN stops with exit 6. The stamp record now
names the experiment (`<stamp> <chunk> <expid>`). A record from the old
experiment never counts as a rerun of the same chunk.

The sea level carries on: the history, the reference and the SELEN load
history are the old experiment's, `elapsed` is PISM time since the reference,
and the reference is not rewritten (its `coupling_chunk` dates are not the new
experiment's).
