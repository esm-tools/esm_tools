# esm-hist, esm-flat10, esm-flat10-zec, esm-flat10-cdr (v3.5.2-cc LR)

The runscripts install the esm_tools tag `AWI-ESM3-v3.5.2-CC-LR-CMIP7-esm-hist-flat10` into the experiment venv. `general.cmip_experiment` sets the forcing.

You need an awiesm3-v3.5.2-cc install with OpenIFS 48r1v9 (48r1v8 aborts on the first leg). Set `awiesm3.model_dir` if yours is not `/albedo/work/user/<user>/model_codes/awiesm3-v3.5.2-cc/`.

## esm-hist and esm-flat10

Both branch from esm-piControl at the end of 3249, 100 years after its start. esm-hist runs 1850-2021, esm-flat10 1850-1999. All inputs are in place.

    export ESM_ACCOUNT=<account>
    esm_runscripts awiesm3-v3.5.2-cc-albedo-TCO95L91-CORE3_esm-hist.yaml -e AWI-ESM3-CC-LR-CMIP7-esm-hist
    esm_runscripts awiesm3-v3.5.2-cc-albedo-TCO95L91-CORE3_esm-flat10.yaml -e AWI-ESM3-CC-LR-CMIP7-esm-flat10

The first leg starts about 7 min slower (new OASIS weights for the emissions).

## esm-flat10-zec and esm-flat10-cdr

Both branch from your esm-flat10 at the end of 1949 (after leg 20). First write the iceberg start rate from its leg 1945-1949:

    python3 -c "
    import json, os
    exp = '/albedo/work/projects/p_awiesm3_cmip7/$USER/runtime/awiesm3-v3.5.2-cc/AWI-ESM3-CC-LR-CMIP7-esm-flat10'
    leg = [e for e in json.load(open(exp + '/couple/icb_ledger.json'))['legs']
           if e['step'] == 'budget' and e['start'] == '1945-01-01' and e['end'] == '1949-12-31']
    out = '/albedo/work/projects/p_awiesm3_cmip7/branch_inputs/esm-flat10_19491231'
    os.makedirs(out, exist_ok=True)
    json.dump({'rate_gt_yr': leg[0]['target_gt_yr']}, open(out + '/iceberg_rate_init.json', 'w'))"

then submit with `-e AWI-ESM3-CC-LR-CMIP7-esm-flat10-zec` and `-e AWI-ESM3-CC-LR-CMIP7-esm-flat10-cdr`.

zec and cdr run to flat10 year 320, i.e. 20 years past the end of a 400-year esm-piControl (3550). Extend the control to 3570 if you need it parallel for drift.
