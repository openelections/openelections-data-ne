"""Deduplicate precinct rows in the 2010/2012/2014/2020 files.

Root causes, verified against the openelections-sources-ne repo:
  * County canvass reports contain two ballot-counting lines labelled the
    same way - e.g. two "EV/AB" lines in the same race - so two rows can
    legitimately carry different vote totals. Those second lines gets a
    distinguishing suffix (" 2", " 3", ...) so no votes are lost.
  * Empty duplicate lines (all zeros) and pure repeat rows in reports and
    parse artifacts are dropped. Rows with "NA" vote totals that duplicate
    a row with real totals (2010) are dropped as well.

Totals are preserved: zero rows and duplicate rows contribute nothing to
sums, and differing rows are renamed, not merged.
"""
import csv
import pathlib
import re
import sys

ROOT = pathlib.Path('/Users/dwillis/code/openelections-data-ne')
YEARS = ('2010', '2012', '2014', '2020')


def vote_key_int(votes):
    try:
        i = int(str(votes).strip())
        return i if i != 0 else None
    except (TypeError, ValueError):
        return None


def clean_file(path):
    """Return (changed, renamed) counts by applying the dedup rules in place."""
    with open(path, newline='') as fh:
        reader = csv.reader(fh)
        headers = next(reader)
        rows = list(reader)
    if not rows:
        return 0, 0

    votes_idx = [i for i, h in enumerate(headers) if 'votes' in h.lower()]
    if len(votes_idx) != 1:
        return 0, 0
    v = votes_idx[0]
    precinct_idx = [h.lower().strip() for h in headers].index('precinct')

    # Group rows (that are not entirely blank) by their duplicate-test key.
    groups = {}
    order = list(range(len(headers)))
    del order[v]
    blank = [False] * len(rows)
    for i, row in enumerate(rows):
        if not any(cell.strip() for cell in row):
            blank[i] = True
            continue
        key = tuple(row[j] for j in order)
        groups.setdefault(key, []).append(i)

    keep = [True] * len(rows)
    renamed = 0
    for key, indexes in groups.items():
        if len(indexes) <= 1:
            continue
        # Drop non-numeric-vote rows (e.g. "NA" totals) that duplicate real rows.
        non_numeric = [i for i in indexes if vote_key_int(rows[i][v]) is None]
        if non_numeric and any(rows[j][v].strip() and vote_key_int(rows[j][v]) is not None
                               for j in indexes):
            for i in non_numeric:
                keep[i] = False
        # Drop zero rows when the group carries real votes, else keep one zero.
        zeros = [i for i in indexes if rows[i][v].strip() in ('', '0')]
        nonzero = [i for i in indexes if i not in zeros and vote_key_int(rows[i][v]) is not None]
        if zeros and nonzero:
            for i in zeros:
                if keep[i]:
                    keep[i] = False
        elif zeros and not nonzero:
            for i in zeros[1:]:
                if keep[i]:
                    keep[i] = False
        # Drop rows that repeat a vote total already recorded in the group.
        totals = {}
        for i in nonzero:
            total = int(rows[i][v])
            if total in totals:
                keep[i] = False
            else:
                totals[total] = i
        # Rename remaining duplicates so the key becomes unique.
        surviving = [i for i in indexes if keep[i]]
        for suffix, i in enumerate(surviving[1:], start=2):
            old = rows[i][precinct_idx]
            rows[i][precinct_idx] = f'{old} {suffix}'
            renamed += 1

    kept_rows = [rows[i] for i in range(len(rows)) if keep[i]]
    if renamed == 0 and all(keep):
        return 0, 0
    with open(path, 'w', newline='') as fh:
        writer = csv.writer(fh)
        writer.writerow(headers)
        writer.writerows(kept_rows)
    return sum(1 for i in range(len(rows)) if not keep[i]), renamed


total_dropped = total_renamed = files_changed = 0
for year in YEARS:
    for path in sorted((ROOT / year).rglob('*.csv')):
        dropped, renamed = clean_file(path)
        if dropped or renamed:
            files_changed += 1
            print(f'{path.name}: dropped {dropped}, renamed {renamed}')
        total_dropped += dropped
        total_renamed += renamed
print(f'\nfiles changed: {files_changed}, rows dropped: {total_dropped}, rows renamed: {total_renamed}')
