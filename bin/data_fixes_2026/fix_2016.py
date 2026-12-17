"""Repair the remaining 2016 files (plus the 2014 Sarpy county file):
  * delete junk rows (all "NA"/blank),
  * fill Box Butte's dropped candidate names (blocks order: Clinton,
    Johnson, Stein - verified against the known county totals),
  * label the blank county/precinct total rows "Countywide" / "Thomas",
  * Richardson "Registered Voters" rows get an office,
  * Thomas: the second "Retain Appeals Court Judge Frankie J. Moore" Yes
    row is the No votes (source has Yes/No pair),
  * restore Lancaster precinct names that Excel turned into scientific
    notation, aligning each block against the source workbook rows.
"""
import csv
import pathlib
import re
import xlrd

ROOT = pathlib.Path('/Users/dwillis/code/openelections-data-ne')

SRC = '/tmp/ne_sources/2016_lancaster.xls'
sheet = xlrd.open_workbook(SRC).sheet_by_index(0)
SRC_NAMES = [str(sheet.cell_value(r, 0)).strip() for r in range(1, sheet.nrows)]

SCI = re.compile(r'^\d+(\.\d+)?E\+\d+$')


def read_csv(path):
    with open(path, newline='') as fh:
        reader = csv.reader(fh)
        return next(reader), list(reader)


def write_csv(path, headers, rows, quoting=csv.QUOTE_MINIMAL):
    with open(path, 'w', newline='') as fh:
        csv.writer(fh, quoting=quoting).writerows([headers] + rows)


def fill_box_butte(headers, rows, use_county_style=True):
    """Box Butte's President blocks lost the candidate names for everyone but
    Trump. The blocks appear after Trump's, in order: Clinton, Johnson, Stein;
    each block ends with its county-total row (blank or "Countywide" precinct).
    Block boundaries are the county-total rows."""
    party_names = {'Clinton': 'DEM', 'Johnson': 'LIB', 'Stein': ''}
    if not use_county_style:
        party_names = {'Clinton': 'Democratic', 'Johnson': 'Libertarian', 'Stein': ''}
    fills = [('Hillary Clinton', party_names['Clinton']),
             ('Gary Johnson', party_names['Johnson']),
             ('Jill Stein', party_names['Stein'])]
    col = {h.lower().strip(): i for i, h in enumerate(headers)}
    precinct, office, party, cand = col['precinct'], col['office'], col['party'], col['candidate']
    county = col['county']

    blocks = []      # list of list-of-row-references; each ends with the total row
    cur = []
    for row in rows:
        if row[county].strip() != 'Box Butte' or row[office].strip() != 'President':
            continue
        cur.append(row)
        if not row[precinct].strip():          # county-total row ends the block
            blocks.append(cur)
            cur = []
    if cur:
        blocks.append(cur)

    fill_idx = -1
    for blk in blocks:
        unnamed = any(not r[party].strip() and not r[cand].strip() for r in blk)
        if unnamed:
            fill_idx += 1
            if fill_idx >= len(fills):
                raise AssertionError('more than 3 unnamed Box Butte President blocks')
            candidate, party_value = fills[fill_idx]
            for r in blk:
                r[party] = party_value
                r[cand] = candidate
    if fill_idx == -1:
        pass                                     # already named (idempotent)
    elif fill_idx + 1 != len(fills):
        raise AssertionError(f'box butte candidate blocks: filled {fill_idx + 1} '
                             f'of {len(fills)}')

    for row in rows:
        if row[county].strip() == 'Box Butte' and not row[precinct].strip():
            row[precinct] = 'Countywide'
    return rows


def fix_registered_voters(headers, rows, counties=None):
    """Rows whose office is missing but candidate says "Registered Voters" or
    "Ballots Cast" get that value as the office."""
    col = {h.lower().strip(): i for i, h in enumerate(headers)}
    o, c, cn = col['office'], col['candidate'], col['county']
    fixed = 0
    for row in rows:
        if counties and row[cn].strip() not in counties:
            continue
        if not row[o].strip() and row[c].strip() in ('Registered Voters', 'Ballots Cast'):
            row[o] = row[c]
            row[c] = ''
            fixed += 1
    return rows, fixed


def fix_thomas_totals(headers, rows):
    col = {h.lower().strip(): i for i, h in enumerate(headers)}
    county, precinct = col['county'], col['precinct']
    n = 0
    for row in rows:
        if not row[county].strip() and not row[precinct].strip() and any(row):
            row[county] = 'Thomas'
            row[precinct] = 'Countywide'
            n += 1
    return rows, n


def fix_frankie_moore(headers, rows):
    col = {h.lower().strip(): i for i, h in enumerate(headers)}
    office, cand, votes = col['office'], col['candidate'], col['votes']
    fixed = 0
    for i, row in enumerate(rows):
        if ('Frankie J. Moore' in row[office] and row[cand].strip() == 'Yes'
                and row[votes].strip() == '76'):
            row[cand] = 'No'
            fixed += 1
    return rows, fixed


def delete_junk(headers, rows):
    col = {h.lower().strip(): i for i, h in enumerate(headers)}
    keep, n = [], 0
    for row in rows:
        if (not row[col['county']].strip() and not row[col['precinct']].strip()
                and not row[col['office']].strip() and not row[col['candidate']].strip()
                and row[col['votes']].strip() in ('', 'NA')):
            n += 1
            continue
        keep.append(row)
    return keep, n


def label_sarpy_countywide(path):
    headers, rows = read_csv(path)
    col = {h.lower().strip(): i for i, h in enumerate(headers)}
    p = col['precinct']
    n = 0
    for row in rows:
        if row[col['county']].strip() == 'Sarpy' and not row[p].strip():
            row[p] = 'Countywide'
            n += 1
    write_csv(path, headers, rows)
    print(f'{pathlib.Path(path).name}: Countywide labels added: {n}')


def relabel_lancaster_simple(path):
    """Simpler, verifiable variant: map each scientific-notation label to the
    unique source name at same 10^ relationship, walking blocks in order."""
    headers, rows = read_csv(path)
    col = {h.lower().strip(): i for i, h in enumerate(headers)}
    county, precinct, district, office, party, cand = (col['county'], col['precinct'],
                                                       col['district'], col['office'],
                                                       col['party'], col['candidate'])
    blocks = []
    cur = None
    for i, row in enumerate(rows, start=1):
        if row[county].strip() != 'Lancaster':
            if cur:
                blocks.append(cur)
                cur = None
            continue
        key = (row[district], row[office], row[party], row[cand])
        if cur and cur['key'] == key:
            cur['idx'].append(i)
        else:
            if cur:
                blocks.append(cur)
            cur = {'key': key, 'idx': [i]}
    if cur:
        blocks.append(cur)

    changed = 0
    for blk in blocks:
        idxs = blk['idx']
        labels = [rows[i - 1][precinct] for i in idxs]
        if not any(SCI.match(l) for l in labels):
            continue
        si = 0
        for pos, i in enumerate(idxs, start=1):
            label = rows[i - 1][precinct]
            if SCI.match(label):
                value = float(label)
                # the source names that Excel collapsed are of the form "NNEE"
                j = si
                while j < len(SRC_NAMES) and not (re.match(r'^\d{2}E\d{2}$', SRC_NAMES[j])
                                                  and float(SRC_NAMES[j]) == value):
                    j += 1
                if j >= len(SRC_NAMES):
                    raise AssertionError(f'lancaster: no source name for {label!r} '
                                         f'at pos {pos} block {blk["key"]}')
                rows[i - 1][precinct] = SRC_NAMES[j]
                si = j + 1
                changed += 1
            else:
                while si < len(SRC_NAMES) and SRC_NAMES[si] != label:
                    si += 1
                if si >= len(SRC_NAMES):
                    raise AssertionError(f'lancaster: anchor {label!r} lost at pos {pos} '
                                         f'block {blk["key"]}')
                si += 1
    write_csv(path, headers, rows)
    print(f'{pathlib.Path(path).name}: lancaster precinct names restored: {changed}')


def main():
    STATE = ROOT / '2016' / '20161108__ne__general__precinct.csv'
    headers, rows = read_csv(STATE)
    rows, junk_n = delete_junk(headers, rows)
    rows = fill_box_butte(headers, rows, use_county_style=False)
    rows, thomas_n = fix_thomas_totals(headers, rows)
    # Sarpy's county-total rows in the statewide file are also unnamed.
    sarpy_n = 0
    for row in rows:
        if row[0].strip() == 'Sarpy' and not row[1].strip():
            row[1] = 'Countywide'
            sarpy_n += 1
    rows, moore_n = fix_frankie_moore(headers, rows)
    rows, rv_n = fix_registered_voters(headers, rows, counties=None)
    write_csv(STATE, headers, rows, quoting=csv.QUOTE_MINIMAL)
    print(f'statewide: junk deleted {junk_n}, thomas rows {thomas_n}, sarpy rows {sarpy_n}, '
          f'moore fixed {moore_n}, rv fixed {rv_n}')

    # County totals rows for Box Butte in the statewide file get "Countywide"
    headers, rows = read_csv(STATE)
    n = 0
    for row in rows:
        if row[0].strip() == 'Box Butte' and not row[1].strip():
            row[1] = 'Countywide'
            n += 1
    write_csv(STATE, headers, rows)
    print(f'statewide: box butte countywide labels {n}')

    relabel_lancaster_simple(STATE)

    # County files
    cd = ROOT / '2016' / 'counties'
    path = cd / '20161108__ne__general__box_butte__precinct.csv'
    headers, rows = read_csv(path)
    rows = fill_box_butte(headers, rows, use_county_style=True)
    junk_n = 0
    keep = []
    for row in rows:
        if (not row[0].strip() and not row[1].strip()
                and not row[3].strip() and not row[5].strip()
                and row[6].strip() in ('', 'NA')):
            junk_n += 1
            continue
        keep.append(row)
    rows = keep
    # blank precinct rows become Countywide
    n = 0
    for row in rows:
        if row[0].strip() == 'Box Butte' and not row[1].strip():
            row[1] = 'Countywide'
            n += 1
    write_csv(path, headers, rows)
    print(f'box_butte county: junk {junk_n}, countywide {n}')

    # greeley / harlan / howard: delete the all-"NA" rows
    for name in ('20161108__ne__general__greeley__precinct.csv',
                 '20161108__ne__general__harlan__precinct.csv',
                 '20161108__ne__general__howard__precinct.csv'):
        path = cd / name
        headers, rows = read_csv(path)
        keep, n = delete_junk(headers, rows)
        write_csv(path, headers, keep)
        print(f'{name}: junk deleted {n}')

    # richardson: Registered Voters rows need an office
    for path in (cd / '20161108__ne__general__richardson__precinct.csv',):
        headers, rows = read_csv(path)
        rows, n = fix_registered_voters(headers, rows)
        write_csv(path, headers, rows)
        print(f'{path.name}: rv fixed {n}')

    # thomas county: totals rows + judge fix
    path = cd / '20161108__ne__general__thomas__precinct.csv'
    headers, rows = read_csv(path)
    rows, thomas_n = fix_thomas_totals(headers, rows)
    rows, moore_n = fix_frankie_moore(headers, rows)
    write_csv(path, headers, rows)
    print(f'thomas county: totals rows {thomas_n}, moore fixed {moore_n}')

    # Sarpy county files: blank precinct totals become "Countywide"
    label_sarpy_countywide(cd / '20161108__ne__general__sarpy__precinct.csv')
    label_sarpy_countywide(ROOT / '2014' / 'counties' / '20141104__ne__general__sarpy__precinct.csv')


if __name__ == '__main__':
    main()
