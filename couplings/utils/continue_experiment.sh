#!/bin/bash
# continue_experiment.sh -- stage a new experiment that continues an
# iteratively coupled one (general.iterative_coupling_continues, RUNNING.md 6b)
#
#   continue_experiment.sh [--slim] OLD_EXPERIMENT_DIR NEW_EXPERIMENT_DIR
#
#   --slim  leave out the dated files of earlier couplings (gfw_atmo_<dates>.nc,
#           jsbach_init_file_<dates>.nc, PISM forcing per chunk, ...), which no
#           coupling reads again; keeps the newest of each kind and every link
#           target (continue_experiment_slim.py). The list of what was left
#           out goes to NEW_EXPERIMENT_DIR/continue_experiment_slim_excluded.txt.
#           A long run's couple dir is tens of GB, mostly such files.
#
# Use: an experiment cannot change its PISM chunk length (e.g. a change of
# acceleration), so the next segment is a new experiment that starts from the
# old one's restarts. Run this after the old experiment has coupled at least
# once and has ended after a PISM chunk, and before the first submission of
# the new one (after its check mode, which creates NEW_EXPERIMENT_DIR).
#
# What it does (nothing in the old experiment is changed or removed):
#   1. copies OLD/couple into NEW/couple: the coupling state (accumulated
#      orography, river routes, sea-level history and reference, SELEN load
#      history, each ice domain's last output and its stamp record
#      ice_file_for_atmosphere.used, which stops the new chunk 1 with exit 78
#      if the old experiment had already used that output). Not copied:
#        sealevel/sea_level_report.txt, sealevel/selen_report.txt
#                                               (keyed by the old chunk numbers)
#   2. copies the old experiment's last ECHAM, JSBACH (jsbach, veg, yasso,
#      surf) and HD restarts into NEW/restart/<component>/, renamed to the new
#      expid, with the undated links ice2echam edits through. Copies, not
#      links: ice2echam edits these in place in the new experiment's chunk 1.
#   3. prints the runscript keys to set.
# It stops without changing anything if NEW/couple already holds files (empty
# folders from the check mode are fine) or a staged restart exists.

set -eu

SLIM=0
if [ "${1:-}" == "--slim" ]; then
        SLIM=1
        shift
fi
if [ $# -ne 2 ]; then
        sed -n '2,33p' "$0" | sed 's/^# \{0,1\}//'
        exit 1
fi
OLD=$(cd "$1" && pwd -P)
NEW=$(cd "$2" && pwd -P)
OLD_ID=$(basename "${OLD}")
NEW_ID=$(basename "${NEW}")
[ "${OLD}" != "${NEW}" ] || { echo "old and new experiment are the same: ${OLD}"; exit 1; }

# the date of the old experiment's last ECHAM restart
LINK=${OLD}/restart/echam/restart_${OLD_ID}_echam.nc
if [ ! -e "${LINK}" ]; then
        echo "no ${LINK}: has the old experiment written an ECHAM restart?"
        exit 1
fi
DATE=$(basename "$(readlink -f "${LINK}")" | sed -n "s/^restart_${OLD_ID}_echam_\([0-9]*\)\.nc$/\1/p")
[ -n "${DATE}" ] || { echo "cannot read the date from $(readlink -f "${LINK}")"; exit 1; }
echo "old experiment ${OLD_ID}, last ECHAM restart ${DATE}; new experiment ${NEW_ID}"

# refuse to mix with an existing state
# (check mode leaves empty component folders there: only files count)
if [ -d "${NEW}/couple" ] && [ -n "$(find "${NEW}/couple" ! -type d -print -quit 2>/dev/null)" ]; then
        echo "${NEW}/couple already holds files; not copying over them"
        exit 1
fi
for _c in echam jsbach hdmodel; do
        if ls "${NEW}/restart/${_c}"/restart_${NEW_ID}_* >/dev/null 2>&1; then
                echo "${NEW}/restart/${_c} already holds restart_${NEW_ID}_* files; not staging over them"
                exit 1
        fi
done

# 1. couple directory
mkdir -p "${NEW}/couple"
_slim_args=()
if [ ${SLIM} -eq 1 ]; then
        _slim_list=${NEW}/continue_experiment_slim_excluded.txt
        python3 -I "$(dirname "$(readlink -f "$0")")/continue_experiment_slim.py" "${OLD}/couple" > "${_slim_list}"
        echo "--slim: leaving out $(wc -l < "${_slim_list}") dated file(s) of earlier couplings (${_slim_list})"
        _slim_args=(--exclude-from="${_slim_list}")
fi
rsync -a \
        --exclude='/sealevel/sea_level_report.txt' \
        --exclude='/sealevel/selen_report.txt' \
        "${_slim_args[@]}" \
        "${OLD}/couple/" "${NEW}/couple/"
echo "copied ${OLD}/couple -> ${NEW}/couple ($(du -sh "${NEW}/couple" | cut -f1))"
# links into the old couple dir (latest_* products) -> the same files in the copy,
# so the new experiment does not depend on the old couple dir. The coupling
# writes link targets with the configured base_dir, which may reach OLD
# through a symlink (/work/ab0246/.../LIG -> /work/ba1587/.../LIG): compare
# the target's folder resolved like OLD (pwd -P), keeping the file name, so
# a link to a link stays one.
_nl=0
while IFS= read -r -d '' _l; do
        _t=$(readlink "${_l}")
        case "${_t}" in /*) ;; *) continue ;; esac    # relative links stay valid in the copy
        _td=$(readlink -m "$(dirname "${_t}")")
        case "${_td}/" in
                "${OLD}"/couple/*)
                        _rel=${_td#"${OLD}"/couple}
                        ln -sfn "${NEW}/couple${_rel}/$(basename "${_t}")" "${_l}"
                        _nl=$((_nl + 1)) ;;
        esac
done < <(find "${NEW}/couple" -type l -print0)
echo "re-pointed ${_nl} link(s) from the old couple dir to the copy"

# 2. restarts, renamed to the new expid
for _c in echam jsbach hdmodel; do
        _src=${OLD}/restart/${_c}
        [ -d "${_src}" ] || continue
        mkdir -p "${NEW}/restart/${_c}"
        _n=0
        for _f in "${_src}"/restart_${OLD_ID}_*${DATE}*.nc; do
                [ -f "${_f}" ] || continue
                case "${_f}" in *_pre_ice2echam*) continue ;; esac
                _b=$(basename "${_f}")
                cp -p "$(readlink -f "${_f}")" "${NEW}/restart/${_c}/restart_${NEW_ID}_${_b#restart_${OLD_ID}_}"
                _n=$((_n + 1))
        done
        echo "staged ${_n} ${_c} restart file(s) of ${DATE} in ${NEW}/restart/${_c}"
done
# the undated links ice2echam goes through
_e=${NEW}/restart/echam/restart_${NEW_ID}_echam_${DATE}.nc
[ -f "${_e}" ] && ln -s "${_e}" "${NEW}/restart/echam/restart_${NEW_ID}_echam.nc"
for _s in jsbach veg yasso; do
        _j=${NEW}/restart/jsbach/restart_${NEW_ID}_${DATE}_${_s}.nc
        [ -f "${_j}" ] && ln -s "${_j}" "${NEW}/restart/jsbach/restart_${NEW_ID}_${_s}.nc"
done

# checks of what the copied state refers to
for _r in "${NEW}"/couple/*/sea_level_reference.dat; do
        [ -f "${_r}" ] || continue
        _in=$(sed -n 's/^sea_level_of //p' "${_r}" | head -1)
        [ -n "${_in}" ] || _in=$(sed -n 's/^input //p' "${_r}" | head -1)
        if [ -f "${_in}" ]; then
                echo "sea-level reference input still there: ${_in}"
        else
                echo "WARNING: the sea-level reference input named in ${_r} is missing: ${_in}"
                echo "         (keep the first experiment's PISM input; the coupling stops with exit 81 without it)"
        fi
done

# did the old experiment end after a PISM chunk? (else the new chunk 1 stops with exit 78)
command -v ncdump >/dev/null 2>&1 \
        || echo "NOTE: no ncdump here: not checked whether the old experiment ended after a PISM chunk"
for _u in "${NEW}"/couple/*/ice_file_for_atmosphere.used; do
        [ -f "${_u}" ] || continue
        _dir=$(dirname "${_u}")
        _stamp=$(ncdump -h "${_dir}/ice_file_for_atmosphere.nc" 2>/dev/null \
                | sed -n 's/^[[:space:]]*:coupling_chunk_number = \([0-9]*\).*/\1/p' | head -1)
        read _us _uc _ue < "${_u}" || true      # (no newline at the end: read fails under set -e)
        if [ -n "${_stamp}" ] && [ "${_us}" == "${_stamp}" ]; then
                echo "WARNING: $(basename "${_dir}"): its last output (run ${_stamp}) was already used by the"
                echo "         old experiment's AWI-ESM run ${_uc}. The old experiment did not end after a"
                echo "         PISM chunk; the new chunk 1 will stop with exit 78 (RUNNING.md 6b, step 1)."
        fi
done

cat <<EOF

Set in the new experiment's runscripts (RUNNING.md 6b):

general:
    iterative_coupling_continues: true
echam:
    lresume: true
    ini_parent_exp_id: "${NEW_ID}"
    ini_parent_date: "${DATE}"
    ini_parent_dir: "${NEW}/restart/echam/"
# jsbach, hdmodel: nothing to set. They resume with echam and read
#     <echam ini_parent_dir>/../{jsbach,hdmodel}/ under this experiment's expid,
#     i.e. the files staged above. Remove ini_parent_* overrides for them.
fesom, oasis3mct: lresume true, ini_parent_exp_id "${OLD_ID}", ini_parent_date "${DATE}",
    ini_parent_dir "${OLD}/restart/<component>/" (not edited by the coupling)
pism_<domain>: start from the old experiment's last PISM restart; PISM time runs on.

Keep the AWI-ESM dates running on (the next year after ${DATE}).
EOF
