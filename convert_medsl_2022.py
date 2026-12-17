"""Convert MEDSL's 2022-ne-local-precinct-general CSV into the
OpenElections precinct layout for the 2022 general.

Source: MEDSL/2022-elections-official, individual_states/
2022-ne-local-precinct-general.zip (ne22_cleaned.csv), compiled from the
secretary of state's original Clarity results site. Precinct-level votes
for all 2022 general races (statewide, federal, legislature, judicial
retention, measures and local offices), one row per candidate per
precinct, mode TOTAL only.
"""
import csv
import re
import sys

SRC = sys.argv[1] if len(sys.argv) > 1 else '/tmp/ne_sources/medsl_ne/ne22_cleaned.csv'
OUT = sys.argv[2] if len(sys.argv) > 2 else '2022/20221108__ne__general__precinct.csv'

SMALL_WORDS = {'of', 'and', 'the', 'for'}


def nice(text):
    """Title-case an ALL-CAPS MEDSL string without mangling it."""
    out = []
    for token in ' '.join(str(text).split()).split(' '):
        lower = token.lower()
        if re.match(r'^(?:[IVX]+)$', token):
            out.append(token)
        elif '-' in token and token.isupper():
            parts = token.split('-')
            joined = '-'.join(w.capitalize() if w.lower() not in SMALL_WORDS or i == 0
                              else w.lower() for i, w in enumerate(parts))
            out.append(joined)
        elif lower in SMALL_WORDS:
            out.append(lower)
        else:
            out.append(token.capitalize())
    return ' '.join(out)


def to_office(office):
    o = ' '.join(office.split())
    judge = re.match(r'^SHALL JUDGE (.+?) BE RETAINED IN OFFICE\?(?: - (\d+) YEAR TERM)?$',
                     o)
    if judge:
        return f'Retain Judge {nice(judge.group(1))}'
    if o == 'GOVERNOR':
        return 'Governor'
    if o == 'SECRETARY OF STATE':
        return 'Secretary of State'
    if o == 'STATE TREASURER':
        return 'State Treasurer'
    if o == 'ATTORNEY GENERAL':
        return 'Attorney General'
    if o == 'AUDITOR OF PUBLIC ACCOUNTS':
        return 'State Auditor'
    if o == 'US HOUSE':
        return 'U.S. House'
    if o == 'STATE SENATE':
        return 'State House'
    if o == 'US SENATE':
        return 'U.S. Senate'
    m = re.match(r'^PROPOSED AMENDMENT NO (\d+)$', o, re.I)
    if m:
        return f'Proposed Amendment No {m.group(1)}'
    m = re.match(r'^INITIATIVE MEASURE (\d+)$', o, re.I)
    if m:
        return f'Initiative Measure {m.group(1)}'
    return nice(o)


def to_district(district):
    d = district.strip().upper()
    if d == 'AT-LARGE':
        return 'At-Large'
    if not d:
        return ''
    return str(int(d)) if d.isdigit() and len(d) == 3 else d


def to_party(row):
    party = row['party_simplified'].strip()
    if party in ('', 'NONPARTISAN'):
        return ''
    if party == 'OTHER':
        party = row['party_detailed'].strip() or party
    return ' '.join(party.split())


reader = csv.DictReader(open(SRC, newline=''))
rows = [r for r in reader if r['stage'] == 'GEN']

with open(OUT, 'w', newline='') as fh:
    writer = csv.writer(fh)
    writer.writerow(['county', 'precinct', 'office', 'district', 'party',
                     'candidate', 'votes'])
    for r in rows:
        votes = r['votes'].strip()
        if not votes.isdigit():
            continue
        writer.writerow([
            nice(r['county_name']),
            ' '.join(r['precinct'].split()),
            to_office(r['office']),
            to_district(r['district']),
            to_party(r),
            nice(r['candidate']),
            int(votes),
        ])
print(f'wrote {OUT}')
