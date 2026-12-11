#!/bin/bash
# Catalog job: scans the experiment into <experiment_dir>/catalog.
# Usage: catalog.sh <esm-catalog program> <experiment_dir>

if ! "$1" workflow scan --exp-root "$2"; then
    echo "Catalog scan failed. esm-catalog needs ESM-Tools installed with the [catalog] extra;" \
         "to use esm-catalog from another environment, set general.catalog_command." >&2
    exit 1
fi
