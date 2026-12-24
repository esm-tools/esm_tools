#!/usr/bin/env python3
"""Files continue_experiment.sh --slim leaves out of the couple-dir copy.

    continue_experiment_slim.py OLD_COUPLE_DIR

Prints one rsync exclude pattern per line ("/<path relative to couple>").

A coupled run leaves one file per coupling of every dated family
(gfw_atmo_<dates>.nc, jsbach_init_file_<dates>.nc, hdpara_<date>.nc,
pism_<domain>/atmo_given_file_<dates>.nc, ...). The couplings read only the
current one, through the latest_* links or by the current chunk's dates
(checked 2026-12-24: no script globs or date-looks-up an older one). Left out:
dated files of the couple dir and of each domain folder, except
  - the newest file of each family (by its dates),
  - every target of a link in the couple dir,
  - hdpara_<label>.nc of hd/last_update (re-linked when the routes are kept).
Folders are copied whole (sealevel/, hd/: their state is not dated by
coupling, and ice2hd removes the older hd/<label>/ itself).
"""
import os
import re
import sys

DATE_TAGS = [
    re.compile(r"\d{4,6}-\d{2}-\d{2}T[\d:]+"),       # 3143-01-01T00:00:00
    re.compile(r"(?<=_)\d{8,9}(?=[._])"),            # hdpara_31430101.nc
    re.compile(r"(?<=\.)\d{4,5}-\d{4,5}(?=\.)"),     # ocean_forcing...dis.43690-43699.nc
]


def family_and_key(name):
    """(family, sort key) of a dated file name, or None if it has no date."""
    dates = []
    family = name
    for tag in DATE_TAGS:
        dates += tag.findall(family)
        family = tag.sub("<D>", family)
    if not dates:
        return None
    # numeric parts of the dates, in order: sorts years of any length correctly
    key = tuple(int(n) for d in dates for n in re.findall(r"\d+", d))
    return family, key


def main(argv):
    couple = os.path.realpath(argv[1])
    keep = set()
    # targets of links in the couple dir (any depth)
    for root, dirs, files in os.walk(couple):
        for name in files + dirs:
            path = os.path.join(root, name)
            if os.path.islink(path):
                target = os.path.realpath(path)
                if target.startswith(couple + os.sep):
                    keep.add(target)
    # the routes in use, when ice2hd keeps them
    last = os.path.join(couple, "hd", "last_update")
    if os.path.isfile(last):
        with open(last) as handle:
            label = handle.read().strip()
        if label:
            keep.add(os.path.join(couple, "hdpara_%s.nc" % label))

    # the couple dir itself and each first-level folder except sealevel/ and hd/
    folders = [couple] + [
        os.path.join(couple, d) for d in sorted(os.listdir(couple))
        if os.path.isdir(os.path.join(couple, d)) and not os.path.islink(os.path.join(couple, d))
        and d not in ("sealevel", "hd")
    ]
    out = []
    for folder in folders:
        families = {}
        for name in os.listdir(folder):
            path = os.path.join(folder, name)
            if os.path.isdir(path) or os.path.islink(path):
                continue
            fk = family_and_key(name)
            if fk is None:
                continue
            families.setdefault(fk[0], []).append((fk[1], path))
        for members in families.values():
            members.sort()
            for _, path in members[:-1]:          # the newest stays
                if os.path.realpath(path) not in keep:
                    out.append("/" + os.path.relpath(path, couple))
    for line in sorted(out):
        print(line)
    return 0


if __name__ == "__main__":
    sys.exit(main(sys.argv))
