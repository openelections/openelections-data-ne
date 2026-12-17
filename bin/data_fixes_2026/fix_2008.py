"""Disambiguate the multi-judge retention races in the 2008 precinct file.

The 2008 source workbook ("2008 General Precinct Abstract.xlsx") lists
retention votes as Yes/No rows for each judge, but the CSV that was built
from it dropped the RaceJudge name columns. Because more than one judge
shares an office (e.g. Worker's Compensation Court Judge), those rows
collide into duplicate keys.

Fix: for every row whose office is a judicial retention race, append the
judge's name from the source workbook. The workbook rows align 1:1 with
the CSV rows (same order), which this script verifies before writing.
"""
import csv
import openpyxl

SRC = '/tmp/ne_sources/2008_abstract.xlsx'
CSV_PATH = '/Users/dwillis/code/openelections-data-ne/2008/20081104__ne__general__precinct.csv'

# Descriptions in the source workbook that are judicial retention races.
JUDGE_DESCS = {
    "County Court Judge",
    "District Court Judge",
    'Workers\' Compensation Court Judge',
    "Supreme Court Judge",
    "Appeals Court Judge",
    "Juvenile Court Judge",
}

# Hand-mapped full names for the judge name triples, keyed by
# (first, middle, last) exactly as they appear in the workbook.
JUDGE_NAMES = {
    ('Brian C', '. S', 'ilverman'): 'Brian C. Silverman',
    ('Charles', 'Pl', 'antz'): 'Charles Plantz',
    ('Craig Q', '. M', 'cDermott'): 'Craig Q. McDermott',
    ('Curtis', 'L.', 'Maschman'): 'Curtis L. Maschman',
    ('Daniel', 'E.', 'Bryan, Jr.'): 'Daniel E. Bryan, Jr.',
    ('Darryl', 'R.', 'Lowe'): 'Darryl R. Lowe',
    ('Darvid', 'D.', 'Quist'): 'Darvid D. Quist',
    ('David A', '. B', 'ush'): 'David A. Bush',
    ('David K', '. A', 'rterburn'): 'David K. Arterburn',
    ('Donald', 'E.', 'Rowlands'): 'Donald E. Rowlands',
    ('Edna R.', 'At', 'kins'): 'Edna R. Atkins',
    ('Edward', 'D.', 'Steenburg'): 'Edward D. Steenburg',
    ('Gary B.', 'Ra', 'ndall'): 'Gary B. Randall',
    ('Gary G.', 'Wa', 'shburn'): 'Gary G. Washburn',
    ('Gerald', 'E.', 'Moran'): 'Gerald E. Moran',
    ('J. Mich', 'ael', 'Coffey'): 'J. Michael Coffey',
    ('James D', '. L', 'ivingston'): 'James D. Livingston',
    ('James H', 'ans', 'en'): 'James Hansen',
    ('James M', '. W', 'orden'): 'James M. Worden',
    ('Jean A.', 'Lo', 'vell'): 'Jean A. Lovell',
    ('John E.', 'Hu', 'ber'): 'John E. Huber',
    ('John F.', 'Ir', 'win'): 'John F. Irwin',
    ('Joseph', 'P.', 'Caniglia'): 'Joseph P. Caniglia',
    ('Kenneth', 'Va', 'mpola'): 'Kenneth Vampola',
    ('Kent D.', 'Tu', 'rnbull'): 'Kent D. Turnbull',
    ('Kristin', 'e R', '. Cecava'): 'Kristine R. Cecava',
    ('Laureen', 'K.', 'Van Norman'): 'Laureen K. Van Norman',
    ('Lawrenc', 'e D', '. Gendler'): 'Lawrence D. Gendler',
    ('Linda C', 'ast', 'er Senff'): 'Linda Caster Senff',
    ('Linda S', '. P', 'orter'): 'Linda S. Porter',
    ('Lindsey', 'Mi', 'ller-Lerman'): 'Lindsey Miller-Lerman',
    ('Lyn V.', 'Whi', 'te'): 'Lyn V. White',
    ('Marcena', 'M.', 'Hendrix'): 'Marcena M. Hendrix',
    ('Mark Ko', 'zis', 'ek'): 'Mark Kozisek',
    ('Marlon', 'A.', 'Polk'): 'Marlon A. Polk',
    ('Marvin', 'V.', 'Miller'): 'Marvin V. Miller',
    ('Mary C.', 'Gi', 'lbride'): 'Mary C. Gilbride',
    ('Matt Sa', 'mue', 'lson'): 'Matt Samuelson',
    ('Michael', 'K.', 'High'): 'Michael K. High',
    ('Patrici', 'a A', '. Lamberty'): 'Patricia A. Lamberty',
    ('Patrick', 'R.', 'McDermott'): 'Patrick R. McDermott',
    ('Paul W.', 'Ko', 'rslund'): 'Paul W. Korslund',
    ('Randall', 'L.', 'Lippstreu'): 'Randall L. Lippstreu',
    ('Richard', 'D.', 'Sievers'): 'Richard D. Sievers',
    ('Sandra', 'L.', 'Dougherty'): 'Sandra L. Dougherty',
    ('Stephen', 'M.', 'Swartz'): 'Stephen M. Swartz',
    ('Steven', 'B.', 'Timm'): 'Steven B. Timm',
    ('Terri S', '. H', 'arder'): 'Terri S. Harder',
    ('Theodor', 'e L', '. Carlson'): 'Theodore L. Carlson',
    ('Thomas', 'G.', 'McQuade'): 'Thomas G. McQuade',
    ('Todd J.', 'Hu', 'tton'): 'Todd J. Hutton',
    ('William', 'B.', 'Cassel'): 'William B. Cassel',
    ('William', 'L.', 'Binkard'): 'William L. Binkard',
}

wb = openpyxl.load_workbook(SRC, read_only=True, data_only=True)
ws = wb['AbstractVoteCount']
xlsx_rows = [row for row in ws.iter_rows(values_only=True, min_row=2)]
assert len(xlsx_rows) == 151894

with open(CSV_PATH, newline='') as fh:
    reader = csv.reader(fh)
    headers = next(reader)
    csv_rows = list(reader)
assert len(csv_rows) == len(xlsx_rows)

office_fixes = {}
bad_office = 0
new_rows = []
changed = 0
for x, c in zip(xlsx_rows, csv_rows):
    desc = str(x[2] or '')
    county_ok = str(x[1]) == c[0]
    prec_ok = str(x[7]) == c[1]
    xv = x[8]
    if isinstance(xv, (int, float)):
        xvs = str(int(xv))
    elif xv is None:
        xvs = ''
    else:
        xvs = str(xv).strip()
    votes_ok = xvs == c[6]
    if not (county_ok and prec_ok and votes_ok):
        raise AssertionError(f'alignment broke: x={x[:9]} c={c}')

    if desc in JUDGE_DESCS:
        pieces = tuple(str(x[11 + i] or '').strip() for i in range(3))
        # Workbook cell variants sometimes trail the last name with " 1"; drop it.
        import re
        pieces = (pieces[0], pieces[1], re.sub(r'\s*\d+\s*$', '', pieces[2]))
        name = JUDGE_NAMES.get(pieces)
        if name is None:
            raise AssertionError(f'unmapped judge name pieces {pieces} for {c}')
        office = desc + ' ' + name
    else:
        # Keep the office label already in the CSV for non-judge rows.
        office = c[2]
    if office != c[2]:
        bad_office += 1
    new_rows.append(list(c) if office == c[2] else [c[0], c[1], office] + c[3:])
    if office != c[2]:
        changed += 1
        office_fixes[(c[2], office)] = office_fixes.get((c[2], office), 0) + 1

print(f'rows whose office text differs from source desc (renames): {bad_office}')
print(f'judge/office rows rewritten: {changed}')
for k, n in sorted(office_fixes.items()):
    print(f'  {n:6d}  {k[0]!r} -> {k[1]!r}')

with open(CSV_PATH, 'w', newline='') as fh:
    writer = csv.writer(fh)
    writer.writerow(headers)
    writer.writerows(new_rows)
print('written')
