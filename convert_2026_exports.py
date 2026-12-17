"""Convert precinct_url_scraper_2026_g.py's race workbooks into
OpenElections-style CSVs.

Two modes, because the site's archives differ from its live elections:

  --mode precinct  (labeled exports, e.g. the latest election)
      Every sheet is one county with a 'Precinct' header row and labeled
      precinct rows; all rows of a workbook go into one
      "{date}__ne__{election}__precinct.csv" file.

  --mode county  (archive exports, 2012-2020: the workbook rows carry the
      vote values but the precinct-name cells are blank upstream)
      Only the per-county TOTALS rows are convertible; one
      "{date}__ne__{election}__county.csv" file per race with
      county,office,candidate,votes rows.
"""
import argparse
import csv
import glob
import os
import re

import openpyxl

OFFICE_BY_SLUG = {
    'senate': 'U.S. Senate',
    'governor': 'Governor',
    'secretary_of_state': 'Secretary of State',
    'state_treasurer': 'State Treasurer',
    'attorney_general': 'Attorney General',
    'state_auditor': 'State Auditor',
    'president_and_vice_president_of_the_united_states': 'President',
}
PREFIX_OFFICES = {
    'house': 'U.S. House',
    'state_house': 'State House',
}
PREFIX_GROUP = {
    'house': 'house',
    'state_house': 'state_house',
}


def office_from_slug(slug):
    if slug in OFFICE_BY_SLUG:
        return OFFICE_BY_SLUG[slug]
    match = re.match(r'^(house|state_house)__(.+)$', slug)
    if match:
        return PREFIX_OFFICES[match.group(1)]
    return re.sub(r'[^a-z0-9]+', ' ', slug).strip().title()


def district_from_slug(slug):
    match = re.match(r'^(house|state_house)__(.+)$', slug)
    if match:
        return match.group(2).replace('0', '', 2) if match.group(1) == 'house' else match.group(2)
    return ''


def clean_name(value):
    return ' '.join(str(value).replace('\n', ' ').split()) if value is not None else ''


def to_votes(value):
    try:
        return int(str(value).strip())
    except (TypeError, ValueError):
        return None


def convert_workbook(path):
    """[(county, precinct, candidates, votes)] skipping header/blank rows."""
    wb = openpyxl.load_workbook(path, read_only=True, data_only=True)
    for county in wb.sheetnames:
        sheet = wb[county]
        rows = [list(row) + [None] * 40 for row in sheet.iter_rows(values_only=True)]
        header_idx = None
        precinct_col = None
        for i, row in enumerate(rows):
            for j, cell in enumerate(row):
                if cell is not None and str(cell).strip().lower() == 'precinct':
                    header_idx, precinct_col = i, j
                    break
            if header_idx is not None:
                break
        if header_idx is None:
            print(f'  !! {os.path.basename(path)}: no headers in sheet {county}')
            continue
        header = rows[header_idx]
        candidates = [(j, clean_name(cell)) for j, cell in enumerate(header)
                      if j > precinct_col and clean_name(cell)]
        for row in rows[header_idx + 1:]:
            precinct = clean_name(row[precinct_col]) if len(row) > precinct_col else ''
            if not precinct:
                continue
            votes = [(clean_name(cand), to_votes(row[j])) for j, cand in candidates]
            yield county, precinct, votes
            if precinct.upper() == 'TOTALS':
                break


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument('xlsx_dir')
    parser.add_argument('out_dir')
    parser.add_argument('--mode', choices=('precinct', 'county'), required=True)
    args = parser.parse_args()
    os.makedirs(args.out_dir, exist_ok=True)

    precinct_out = None
    county_files = {}
    for path in sorted(glob.glob(os.path.join(args.xlsx_dir, '*__ne__*__*.xlsx'))):
        name = os.path.basename(path)
        match = re.match(r'(\d{8})__ne__(general|primary)__(.+)\.xlsx$', name)
        if not match:
            continue
        date, election, slug = match.groups()
        office = office_from_slug(slug)
        district = district_from_slug(slug)

        # A row-set per race; unlabeled exports only yield the TOTALS rows.
        if args.mode == 'precinct':
            if precinct_out is None:
                precinct_out = os.path.join(
                    args.out_dir, f'{date}__ne__{election}__precinct.csv')
            writer_out = precinct_out
            has_precincts = True
        else:
            group = next((g for g in PREFIX_GROUP if slug.startswith(g + '__')
                          ), 'statewide')
            writer_out = county_files.setdefault(
                (date, election, group), os.path.join(
                    args.out_dir,
                    f'{date}__ne__{election}__{group}__county_totals.csv')
                if group != 'statewide' else os.path.join(
                    args.out_dir, f'{date}__ne__{election}__county_totals.csv'))
            has_precincts = False

        rows_written = 0
        first = not (os.path.exists(writer_out) and open(writer_out).readline())
        with open(writer_out, 'a', newline='') as fh:
            writer = csv.writer(fh)
            if first:
                writer.writerow(['county', 'precinct', 'office', 'district',
                                 'party', 'candidate', 'votes'])
            for county, precinct, votes in convert_workbook(path):
                if args.mode == 'precinct' and precinct == 'TOTALS':
                    continue
                if args.mode == 'county' and precinct != 'TOTALS':
                    continue
                for candidate, vote in votes:
                    if not candidate:
                        continue
                    # County-total rows use the 'Countywide' label used across
                    # the repository; archives have no precinct labels to give.
                    writer.writerow([county,
                                     precinct if has_precincts else 'Countywide',
                                     office, district, '', candidate,
                                     '' if vote is None else vote])
                    rows_written += 1
        if rows_written:
            print(f'{name}: {rows_written} rows -> {os.path.basename(writer_out)}')


if __name__ == '__main__':
    main()
