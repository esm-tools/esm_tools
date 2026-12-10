# esm-scen7-h and esm-scen7-vl (v3.5.2-cc LR)

These are the CMIP7 ScenarioMIP experiments H (high) and VL (very low), run emission-driven from 2022 to 2100. Both branch from your esm-hist at the end of 2021 (leg 2020-2021). `general.cmip_experiment` sets the forcing:

| component        | from 2022                                                                                  |
|------------------|--------------------------------------------------------------------------------------------|
| emissions reader | CEDS, then IIASA-IAMC-`h`/`vl` CO2 emissions, surface and aircraft                          |
| OpenIFS          | `SCENARIONAME` `h`/`vl`: non-CO2 GHG, ozone, MACv2-SP and solar of the scenario; radiation sees the CO2 tracer |
| LPJ-GUESS        | LUH3 land use and FZJ N deposition of the scenario (TCO95, TCO319)                         |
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

2. Write the iceberg start rate from the esm-hist leg 2020-2021:

       python3 -c "
       import json, os
       exp = '/albedo/work/projects/p_awiesm3_cmip7/$USER/runtime/awiesm3-v3.5.2-cc/AWI-ESM3-CC-LR-CMIP7-esm-hist'
       leg = [e for e in json.load(open(exp + '/couple/icb_ledger.json'))['legs']
              if e['step'] == 'budget' and e['start'] == '2020-01-01' and e['end'] == '2021-12-31']
       out = '/albedo/work/projects/p_awiesm3_cmip7/branch_inputs/esm-hist_20211231'
       os.makedirs(out, exist_ok=True)
       json.dump({'rate_gt_yr': leg[0]['target_gt_yr']}, open(out + '/iceberg_rate_init.json', 'w'))"

3. The runscripts install the esm_tools branch `feat/awiesm3-v3.5.2-cc-esm-scen7-h-vl`, so push it first, or set `install_esm_tools_branch` to a tag of it.

Then submit:

    export ESM_ACCOUNT=<account>
    esm_runscripts awiesm3-v3.5.2-cc-albedo-TCO95L91-CORE3_esm-scen7-h.yaml -e AWI-ESM3-CC-LR-CMIP7-esm-scen7-h
    esm_runscripts awiesm3-v3.5.2-cc-albedo-TCO95L91-CORE3_esm-scen7-vl.yaml -e AWI-ESM3-CC-LR-CMIP7-esm-scen7-vl

There are 16 legs: 15 of 5 years, then 2097-2100.

## Known steps at the branch point

- **N deposition.** esm-hist reads `<var>_TCO95_hist_d1.nc`, which comes from FZJ-CMIP-nitrogen 1-2 remapped through TL255. The scenarios read the FZJ ScenarioMIP files, which are consistent with FZJ-CMIP-nitrogen 2-0. In 2022, compared with hist_d1, the global means are about ×1.6 for drynhx, ×1.4 for wetnhx, ×0.9 for drynoy and ×1.0 for wetnoy. The jump comes from the historical file, not from the scenarios. It is the same for H and VL.
- **Land-use transition 2021→2022.** The scenario transition files start in 2022, so LPJ-GUESS applies no transition in the first year. From 2023 on, it applies the scenario's transitions.
