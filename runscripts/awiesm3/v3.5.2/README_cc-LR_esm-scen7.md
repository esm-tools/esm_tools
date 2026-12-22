# Emission-driven CMIP7 scenarios (v3.5.2-cc LR)

## HL, M, ML, L and LN on ALBEDO

Each `*_esm-scen7-<s>.yaml` selects its scenario via `general.cmip_experiment`.
Keep `esm-scen7-LR-albedo-common.yaml` beside these five files. It contains the
layout and the end-2021 esm-hist checkpoint (owner `cdanek`). Change
`branch_parent_user` to use another compatible parent.
The parent must include the final config, all component restarts and the iceberg
ledger. Runs go to the project's **work** filesystem, not scratch.

The five scenarios read their forcing from the shared ALBEDO pool. No local
download or remapping is needed to run them.

- LPJ-GUESS: LUH3 **3-1** (not 3-1-1), nitrogen deposition and fire population
  under `/albedo/pool/lpj-guess/{land_use,ndep,fire}/TCO95/`.
- OpenIFS and the emissions reader: ozone, MACv2-SP plumes and CO₂ emissions
  under `/albedo/pool/oifs-48r1/cmip7-data/`.
- FESOM: the matching `*_scen7-<s>.txt` table in
  `/albedo/pool/FESOM2/forcing/transit_tracers/` for CFC-12 and SF₆.

These runs use the local checkout (`use_venv: false`). The released H/VL tag
does **not** implement these selectors. Verify that `esm_runscripts` uses this
checkout and that OpenIFS has the scenario MACv2-SP reference-year fix before
submitting. Do not select the original H/VL tag with `--contained-run`.

### Optional: rebuild the staging files (not required for submission)

From the repository root, with Python 3.10+, netCDF4, NumPy, curl, CDO and NCO:

```bash
module load cdo/2.0.5 nco/5.0.1
python3 utils/prepare_scen7_inputs.py hl --fetch --prepare
python3 utils/prepare_scen7_inputs.py hl
```

Replace `hl` by `m`, `ml`, `l`, or `ln` as appropriate. The first command downloads
and prepares about 8 GB of source data per scenario, plus remapped files.
The second only checks the staged inputs; a nonzero exit means inputs are missing
or incomplete. Neither command submits a job. Do not run a second downloader
against the same files. No data are written to the shared pool or tracked in Git.

The helper uses the [input4MIPs archive](https://esgf-node.ornl.gov/thredds/catalog/user_pub_work/input4MIPs/CMIP7/ScenarioMIP/catalog.html)
and [SPv2.1 plumes](https://zenodo.org/records/19845296). It uses LUH3 3-1 for
HL/M/ML/L/LN, joins the 2021 transition by variable name and remaps via nearest
neighbour on TCO95. For L, the helper fetches the three land-use files from
NERSC ([UofMD-landState-l-3-1](https://input4mips-cvs.readthedocs.io/en/latest/source-id-landing-pages/UofMD-landState-l-3-1/),
v20261217). The other L inputs use the same archives as the other scenarios.

## Original H and VL runscripts

These are the CMIP7 ScenarioMIP experiments H (high) and VL (very low), run emission-driven from 2022 to 2100. Both branch from your esm-hist at the end of 2021 (leg 2020-2021). `general.cmip_experiment` sets the forcing:

| component        | from 2022                                                                                  |
|------------------|--------------------------------------------------------------------------------------------|
| emissions reader | CEDS, then IIASA-IAMC-`h`/`vl` CO2 emissions, surface and aircraft                          |
| OpenIFS          | `SCENARIONAME` `h`/`vl`: non-CO2 GHG, ozone, MACv2-SP and solar of the scenario; radiation sees the CO2 tracer |
| LPJ-GUESS        | LUH3 land use, FZJ N deposition and PIK population density (fire) of the scenario (TCO95, TCO319) |
| FESOM            | CFC-12 and SF6 from the transient tracer table continued with the scenario (see below)     |

## Before the first submission

1. The FESOM tracer tables. Table v25.08.1 ends in 2022, and FESOM stops when the model year leaves the table. The configuration reads
   `/albedo/pool/FESOM2/forcing/transit_tracers/Table_CO2_isoC_CFCs1112_SF6_v25.08.1_scen7-{h,vl}.txt`.
   Only a member of `p_pool_fesom2` can write there. Build the tables with `utils/fesom_extend_transit_table.py` from the CMIP7 yearly hemispheric concentrations (CR-`<s>`-1-1-0, grid gr1z, version v20260327, ESGF):

       B=https://esgf-node.ornl.gov/thredds/fileServer/user_pub_work/input4MIPs/CMIP7/ScenarioMIP/CR
       for s in h vl; do
         for v in cfc12 sf6; do
           f=${v}_input4MIPs_GHGConcentrations_ScenarioMIP_CR-$s-1-1-0_gr1z_2022-2100.nc
           curl -fLO $B/CR-$s-1-1-0/atmos/yr/$v/gr1z/v20260327/$f
         done
         python3 utils/fesom_extend_transit_table.py \
           --table /albedo/pool/FESOM2/forcing/transit_tracers/Table_CO2_isoC_CFCs1112_SF6_v25.08.1.txt \
           --cfc12 cfc12_input4MIPs_GHGConcentrations_ScenarioMIP_CR-$s-1-1-0_gr1z_2022-2100.nc \
           --sf6 sf6_input4MIPs_GHGConcentrations_ScenarioMIP_CR-$s-1-1-0_gr1z_2022-2100.nc \
           --co2 /albedo/pool/oifs-48r1/cmip7-data/ghg/ScenarioMIP/co2_input4MIPs_GHGConcentrations_ScenarioMIP_CR-$s-1-1-0_gm_2022-2100.nc \
           --label scen7-$s --out Table_CO2_isoC_CFCs1112_SF6_v25.08.1_scen7-$s.txt
       done

   The table rows run from 1850 to 2100: 251 rows, with 2022 at row 173. In 2022 the scenario values match the table to within 0.1 % for CFC-12 and 1 % for SF6, and the script scales them to match exactly.

2. The LUH3 transition files. LPJ-GUESS applies the transition of year Y-1 in year Y, but the scenario transition files start in 2022. The configuration therefore reads 2021-2099 files in `/albedo/pool/lpj-guess/land_use/<resolution>/`:
   `multiple-transitions_input4MIPs_landState_ScenarioMIP_UofMD-landState-{h,vl}-3-1-1_gn_2021-2099_{TCO95,TCO319}.nc`.
   Their first time step is the 2021 transition (2021→2022) of CMIP UofMD-landState-3-1-2, the rest is the scenario file. They are joined with `ncrcat`, which matches the variables by name. `cdo mergetime` matches them by position, and the variable order differs between the historical and the scenario files. Only a member of `p_pool_lpjg` can write to the pool.

3. The first leg seeds icebergs at the rate of esm-hist's last budget (2020-2021). It reads it directly from `<esm-hist>/couple/icb_ledger.json` (`fesom.icb_init_rate_file`), so no file has to be prepared.

4. The fire population density for the scenario, `annual_population_density_{h,vl}.nc` (1850-2021 as historical, then PIK-`<s>`-1-0-0 to 2100), has to be in `<pool>/lpj-guess/fire/TCO95/`. It was built on Levante; copy it to albedo:

       scp levante:/work/ab0246/a270092/input/lpj-guess/fire/TCO95/annual_population_density_{h,vl}.nc /albedo/pool/lpj-guess/fire/TCO95/

   The historical `annual_population_density.nc` ends in 2025, and LPJ-GUESS aborts past the end of the file.

5. The runscripts install the esm_tools tag `AWI-ESM3-v3.5.2-CC-LR-CMIP7-esm-scen7`.

Then submit:

    export ESM_ACCOUNT=<account>
    esm_runscripts awiesm3-v3.5.2-cc-albedo-TCO95L91-CORE3_esm-scen7-h.yaml -e AWI-ESM3-CC-LR-CMIP7-esm-scen7-h
    esm_runscripts awiesm3-v3.5.2-cc-albedo-TCO95L91-CORE3_esm-scen7-vl.yaml -e AWI-ESM3-CC-LR-CMIP7-esm-scen7-vl

There are 16 legs: 15 of 5 years, then 2097-2100.

## Known steps at the branch point

- **N deposition.** esm-hist reads `<var>_TCO95_hist_d1.nc`, which comes from FZJ-CMIP-nitrogen 1-2 remapped through TL255. The scenarios read the FZJ ScenarioMIP files, which are consistent with FZJ-CMIP-nitrogen 2-0. In 2022, compared with hist_d1, the global means are about ×1.6 for drynhx, ×1.4 for wetnhx, ×0.9 for drynoy and ×1.0 for wetnoy. The jump comes from the historical file, not from the scenarios. It is the same for H and VL.
