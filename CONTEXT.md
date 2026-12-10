# CLAUDE.md

This file provides guidance to coding agents when working with code in this repository.

## Context files

Add these files to memory:

- CONTEXT.md: This file, with the context for coding agents abour the tool. Expand it with relevante information about ESM-Tools is discovered during a claude-code session. Make sure it is still brief and useful for general purpose context of the tools.
- CHANGES.md: summary of the changes carried out in the currend development. To be updated while changes are applied. Changes will be removed at the end of the development, so there might not be a CHANGES.md file. In that case create it.
- Other md files in the root directory might describe a feature or contain a plan. Do a fast search for those files and read them for context.

## Project Overview

ESM-Tools is a Python toolkit for Earth System Modeling. It provides integrated tools for downloading, configuring, compiling, and running Earth System Model simulations on HPC systems, including model coupling via OASIS3-MCT.

**Documentation**: https://esm-tools.readthedocs.io/

## Common Commands

```bash
# Install in development mode
pip install -e .

# Run tests
pytest tests/
pytest tests/test_esm_parser/ -v  # specific module

# Lint code
flake8 src/

# Build docs locally
cd docs && sphinx-build -b html . _build/html

# Version bump (maintainers)
bumpversion patch  # or minor/major
git push && git push --tags
```

## Architecture

### Package Structure

All Python packages live in `src/` with CLI entry points defined in `setup.py`:

| Package | CLI Command | Purpose |
|---------|-------------|---------|
| esm_parser | - | YAML configuration parsing with variables, choose statements, includes |
| esm_runscripts | esm_runscripts | Generates HPC job scripts (largest module, 41 files) |
| esm_master | esm_master | Model compilation and installation |
| esm_tools | esm_tools | Core package, config loading, installation detection |
| esm_environment | - | HPC environment detection and setup |
| esm_archiving | esm_archive | Data archiving |
| esm_database | esm_database | Simulation tracking |

### Configuration System

YAML-based configs with custom parsing features (similar to Ansible):
- `configs/components/` - Model-specific configs (echam, fesom, oifs, icon, nemo)
- `configs/setups/` - Coupled model setups (awicm, awiesm)
- `configs/machines/` - HPC machine configs (levante, ollie, blogin)
- `namelists/` - Fortran namelist templates

### Key Patterns

**Error Handling** (`src/esm_tools/error_handling.py`):
```python
from esm_tools.error_handling import user_error, user_note
user_error("ErrorType", "message", exit_code=1, hints=["hint1"])
```

**Logging**: Uses `loguru`. Debug with `DEBUG_ESM_TOOLS=1` environment variable.

**Installation Detection**: Code handles both standard and editable (`pip -e`) installs differently. See `src/esm_tools/__init__.py` for config path resolution.

**Config Resolution**: Use `SimulationSetup` from `esm_runscripts.sim_objects` to build a fully resolved config.

### ESM-Tests (`src/esm_tests/`)

Testing framework for compilation scripts and simulation runs. Reference data lives in a git submodule (`src/esm_tests/resources/` → `esm_tests_info` repo) with `runscripts/` and `last_tested/` directories. Machine/user-specific paths are replaced with placeholders (`<TEST_DIR>`, `<NAMELIST_PATH>`, `<RUNSCRIPT_PATH>`, `<HOME_DIR>`, `<USER_ACCOUNT>`) via `rm_user_info` in `cli.py`; order matters — specific paths before `HOME_DIR`.

**IMPORTANT**: `src/esm_tests/resources/` is a separate git submodule with its own `.git`. Always exclude it from repo-wide `find`/`grep`/`sed` with `-not -path "*/esm_tests/resources/*"`. Truth files in `last_tested/` are regenerated on HPC with the `-s` flag, never edited manually.

### esm_master architecture
- `ESM_MASTER_DIR` is set at module import time via `os.getenv("PWD")` in `general_stuff.py`
- Imported by value into `compile_info.py` and `esm_master.py` — must patch all three modules in tests
- `main_flow()` calls `validate()` which uses `sys.exit(0)` for flow control — catch `SystemExit` in tests
- `generate_task_script()` runs BEFORE the check-mode guard, so scripts are generated even with `--check`
- Mock `socket.gethostname`/`socket.getfqdn` to simulate HPC hostnames in tests: levante→`"levante0"`, albedo→`"albedo0"`, ollie→`"ollie0"`, blogin→`"blogin0"`

### esm_tests path substitution (`cli.py` → `rm_user_info`)
- `clean_user_specific_info()` replaces actual paths with `<KEY>` placeholders in insertion order
- Order: `TEST_DIR` → `NAMELIST_PATH` → `RUNSCRIPT_PATH` → `HOME_DIR` → `USER_ACCOUNT`
- `NAMELIST_PATH` = `esm_tools.get_namelist_filepath()` (no trailing `/`); `RUNSCRIPT_PATH` = `esm_tools.get_runscript_filepath()`
- `esm_namelist_dir` / `esm_runscript_dir` set in `esm_parser/esm_parser.py` via `NAMELIST_DIR` / `RUNSCRIPT_DIR` constants
- Truth files must be regenerated (with `-s` flag on HPC) after adding new placeholders

### yaml section validation
- `validate_config_sections(config)` in `esm_parser.py` checks top-level keys against `valid_setup_names | valid_model_names | system_components | internal_keys`
- Source file per key tracked via `general.sections` — injected by `yaml_file_to_dict` for every root-level key
- `yaml_file_to_dict(filepath, register_sections=True)` — pass `False` in tests comparing raw output
- `system_components` defined at TOP LEVEL of `configs/defaults/general.yaml` → lands at `config["general"]["system_components"]`
- `internal_keys = {"_blackdict"}` hardcoded — must NOT be in `system_components` (would break `filelists.py`)

### YAML math and list loops
- `$(( expr ))` is Python-`eval`ed in `do_math_in_entry` after `${...}` variables are resolved; list results are kept as lists. The block ends at the FIRST `))`, so write nested parentheses with spaces (`) ) ))`).
- `"key_[[list-->X]]": "...X..."` expands to one entry per list element (`list_to_multikey`, runs last in `run_recursive_functions`). The list may be local or dotted (`general.foo`).
- Only `prepare.finalize_config` runs these, after `_initialize_calendar`, so `start_date` / `end_date` (last day of the run) / `next_date` are available.
- Filelist wildcard renames (`get_target_name_from_wildcard`) replace literal pieces between `*`; source and target need the same number of `*`.
- `avoid_overwriting` date-stamps a target that already exists and symlinks the plain name to the newest one.

### Setup vs component config loading
- Setup model sections are `dict_merge`d onto the component YAMLs. Nested dicts merge key by key; scalars and lists are replaced.
- Only components in `include_models` (→ `general.models`) get their YAML loaded and their section-level `further_reading` attached. A `further_reading` inside a non-included component's setup section is ignored.
- esm_master: the component scan (`compile_info.py`) keeps only `relevant_entries` (e.g. `comp_command`). `main_flow` then builds a full `SimulationSetup` (`execution_mode: compile`) and overrides those entries from it (`update_relevant_entries_with_config`). Compile env vars come from `computer.add_export_vars` gated by `choose_general.execution_mode: compile`.
- Multiple `add_` prefixes (`add_add_..._namelist_changes`) are equivalent to a single `add_`, because the parser strips all of them.

### Workflow subjobs and observe
- A workflow subjob without `submit_to_batch_system` is a `shell` job (`workflow.py:231-234`). It runs as a background process of the generated `.run` file on the host of the previous workflow step. That is usually the first node of the previous compute job's allocation (observe_compute → tidy → … → prepcompute run there), or the login node when the experiment is started or restarted by hand.
- `observe.wait_and_observe` waits for batch jobs and for live local PIDs (`--pid`, `type=int`). `check_coupling_failure` stops the workflow on a `.coupling_failed` sentinel written by the coupling shell functions.
- Files with code to revisit for the new workflow manager carry one line: `# TODO(after-workflow-manager): git diff <first>~1 <last> -- <file>`. Running that command shows the combined original diff, the same as the PR's "Files changed". Only use a range if no unrelated commit touched the file in it; check with `git log <first>~1..<last> -- <file>`. Find all of them with `git grep -n "TODO(after-workflow-manager)"`.

### Config directory parameter
- `esm_configs_dir` in `general` section points at `esm_tools.get_config_filepath()` (set in `esm_parser/esm_parser.py:3155`)
- Used in YAML configs as `${general.esm_configs_dir}/...` to reference scripts/files under the configs tree

## Docstring Conventions

Use **numpy-style** docstrings throughout the codebase.

- Multi-line docstrings: opening `"""` on its own line, closing `"""` on its own line.
- One-line docstrings (for trivial functions): `"""Single line description."""` on one line.
- Include `Parameters`, `Returns`, and `Raises` sections when the function signature is non-trivial.
- Use `Note` / `Notes` sections for important caveats.
- Reference config keys with double backticks: `` ``key_name`` ``.

Example:

```python
def my_function(config, name):
    """
    Short summary of what the function does.

    Longer description if needed, explaining behavior, side effects,
    or important details.

    Parameters
    ----------
    config : dict
        The simulation configuration dictionary.
    name : str
        Name of the component.

    Returns
    -------
    result : bool
        Whether the operation succeeded.
    """
```

## Documentation of New Parameters

Every new configuration parameter that has a direct effect on the backend (i.e., is read by Python code to control behavior) **must** have an entry in the variable reference at `docs/esm_variables.rst`. Place the entry in the appropriate section (Runtime, Dask, Calendar, etc.) following the existing csv-table format.

## Message of the Day (MOTD)

Major new features should include an entry in `motd/motd.yaml` so that users on older versions are notified of the new functionality. Follow the existing format: target a version range (`versions: "<X.Y.Z"`), write a short message with ANSI color codes for emphasis, set `action: DELAY(1)`, and add `announcement: true`. See existing entries in `motd/motd.yaml` for examples.

## Git Workflow

- **release** branch: stable releases
- **develop** branch: latest development
- Feature branches: `feat/your-feature-name`

PRs should pass `flake8 src/` before submission.

## Supported Models

ECHAM, FESOM 2.x, OpenIFS, ICON, NEMO, JSBACH, LPJG, RECOM with OASIS3-MCT coupling.
