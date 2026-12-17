"""Extract county-level results for the major 2024 general races from the
certified canvass book text (pdftotext -layout), validating every race
against the book's own 'Total' row."""
import csv
import os
import re

TXT = '2024_general.txt'
OUT = '2024/20241105__ne__general__canvass_county_totals.csv'

COUNTIES = "|".join([
    "Adams", "Antelope", "Arthur", "Banner", "Blaine", "Boone", "Box Butte",
    "Boyd", "Brown", "Buffalo", "Burt", "Butler", "Cass", "Cedar", "Chase",
    "Cherry", "Cheyenne", "Clay", "Colfax", "Cuming", "Custer", "Dakota",
    "Dawes", "Dawson", "Deuel", "Dixon", "Dodge", "Douglas", "Dundy",
    "Fillmore", "Franklin", "Frontier", "Furnas", "Gage", "Garden", "Garfield",
    "Gosper", "Grant", "Greeley", "Hall", "Hamilton", "Harlan", "Hayes",
    "Hitchcock", "Holt", "Hooker", "Howard", "Jefferson", "Johnson", "Kearney",
    "Keith", "Keya Paha", "Kimball", "Knox", "Lancaster", "Lincoln", "Logan",
    "Loup", "Madison", "McPherson", "Merrick", "Morrill", "Nance", "Nemaha",
    "Nuckolls", "Otoe", "Pawnee", "Perkins", "Phelps", "Pierce", "Platte",
    "Polk", "Red Willow", "Richardson", "Rock", "Saline", "Sarpy", "Saunders",
    "Scotts Bluff", "Seward", "Sheridan", "Sherman", "Sioux", "Stanton",
    "Thayer", "Thomas", "Thurston", "Valley", "Washington", "Wayne", "Webster",
    "Wheeler", "York"])
ROW_RE = re.compile(r'^\s*(' + COUNTIES + r')\s+(?:\(\d+ precincts\)\s+)?'
                    r'((?:[\d,]+\s+)*[\d,]+)\s*$')
FOOTER_RE = re.compile(r'General Election .* Page \| (\d+)')

RACES = [
    dict(name='President', pages=(10, 12), n=6,
         markers=['Trump'],
         candidates=[('Donald J. Trump & JD Vance', 'Republican'),
                     ('Kamala D. Harris & Tim Walz', 'Democratic'),
                     ('Chase Oliver & Mike ter Maat', 'Libertarian'),
                     ('Cornel West & Melina Abdullah', 'Legal Marijuana NOW'),
                     ('Jill Stein & Samson Kpadenou', 'By Petition'),
                     ('Write-In Scatterings', '')],
         totals=[564816, 369995, 6399, 3062, 2887, 5023]),
    dict(name='U.S. Senate - 6 Year Term', pages=(15, 15), n=3,
         markers=['Fischer'],
         candidates=[('Deb Fischer', 'Republican'),
                     ('Dan Osborn', 'By Petition'),
                     ('Write-In Scatterings', '')],
         totals=[499124, 436493, 2719]),
    dict(name='U.S. Senate - 2 Year Term', pages=(16, 17), n=4,
         markers=['Ricketts'],
         candidates=[('Pete Ricketts', 'Republican'),
                     ('Preston Love Jr.', 'Democratic'),
                     ('Write-In', 'Write-in'),
                     ('Scatterings', '')],
         totals=[585103, 349902, 2925, 590]),
    dict(name='U.S. House - District 1', pages=(18, 19), n=4,
         markers=['Flood'],
         candidates=[('Mike Flood', 'Republican'),
                     ('Carol Blood', 'Democratic'),
                     ('Write-In', 'Write-in'),
                     ('Scatterings', '')],
         totals=[187559, 124498, 2879, 577]),
    dict(name='U.S. House - District 2', pages=(18, 18), n=3,
         markers=['Bacon'],
         candidates=[('Don Bacon', 'Republican'),
                     ('Tony Vargas', 'Democratic'),
                     ('Write-In Scatterings', '')],
         totals=[160198, 154369]),
    dict(name='U.S. House - District 3', pages=(19, 20), n=2,
         markers=['Adrian Smith', 'Ebers'],
         candidates=[('Adrian Smith', 'Republican'),
                     ('Daniel Ebers', 'Democratic')],
         totals=[137263, 162613]),
]


def collect_page_rows(lines, races):
    """county rows per race from the marker headers; rows follow until a
    line without a county or a header of another race."""
    out = {r['name']: {} for r in RACES}
    for race in races:
        spec = next(s for s in RACES if s['name'] == race)
        rows = out[race]
        marker = spec['markers'][0]
        for k, text in enumerate(lines):
            if not re.search(r'\b' + re.escape(marker) + r'\b', text) \
                    or re.search(r'(County|Total)', text):
                continue
            # find the County line within a few lines after the surnames
            county_idx = None
            for off in range(1, 5):
                if k + off < len(lines) and \
                        re.match(r'\s*County\s', lines[k + off]):
                    county_idx = k + off
                    break
            if county_idx is None:
                continue
            for line in lines[county_idx + 1:]:
                if re.search(r'General Election', line) or \
                        re.search(r'\b' + re.escape(marker) + r'\b', line) and \
                        not re.match(r'^\s*(' + COUNTIES + r')', line):
                    break
                # a line may hold two side-by-side county rows; split the
                # line into county segments by the county-name tokens
                segments = []
                pos = 0
                while pos < len(line):
                    m = re.compile(r'^\s*(' + COUNTIES + r')\b').match(line[pos:])
                    if not m:
                        pos += 1
                        continue
                    county = m.group(1)
                    pos += m.end()
                    nxt = None
                    for j in range(pos, len(line)):
                        m2 = re.compile(r'^\s*(' + COUNTIES + r')\b').match(
                            line[j:])
                        if m2:
                            nxt = j
                            break
                    end = nxt if nxt is not None else len(line)
                    rest = line[pos:end]
                    values = [t.replace(',', '')
                              for t in rest.split()
                              if re.fullmatch(r'[\d,]+', t)]
                    if county not in rows:
                        rows[county] = values
                    segments.append(county)
                    pos = end
                if not segments:
                    continue
    return out


def main():
    lines = open(TXT).read().split('\n')
    # races appear on consecutive pages; collect rows per race over pairs of
    # pages, choosing the page block where the race's surnames and county
    # rows line up

    # simple approach: for each race, scan all pages; race rows live on
    # pages where the marker line is followed by a County header
    page_lines = []
    cur_page, buf = None, []
    per_page = []
    for text in lines:
        m = FOOTER_RE.search(text)
        buf.append(text)
        if m and buf:
            per_page.append((int(m.group(1)), buf))
            buf = []
    if buf:
        per_page.append((cur_page or -1, buf))
    lines_by_page = dict(per_page)

    accepted = []
    for spec in RACES:
        page_a, page_b = spec['pages']
        counties = {}
        for pageno in range(page_a, page_b + 1):
            if pageno not in lines_by_page:
                continue
            collected = collect_page_rows(lines_by_page[pageno],
                                          [spec['name']])
            for county, values in collected[spec['name']].items():
                if county not in counties:
                    counties[county] = values
        # validate against the certified totals
        sums = [0] * spec['n']
        for county, values in counties.items():
            for i in range(min(spec['n'], len(values))):
                if values[i].isdigit():
                    sums[i] += int(values[i])
        ok = sums == spec['totals']
        print(spec['name'], 'counties=', len(counties),
              'sums=', sums, 'expected=', spec['totals'],
              'OK' if ok else 'MISMATCH')
        if not ok:
            continue
        for county, values in counties.items():
            for i, (cand, party) in enumerate(spec['candidates']):
                v = values[i] if i < len(values) else ''
                accepted.append([county, 'Countywide', spec['name'], '',
                                 party, cand,
                                 int(v) if str(v).isdigit() else v])
    os.makedirs(os.path.dirname(OUT) or '.', exist_ok=True)
    with open(OUT, 'w', newline='') as fh:
        writer = csv.writer(fh)
        writer.writerow(['county', 'precinct', 'office', 'district', 'party',
                         'candidate', 'votes'])
        writer.writerows(accepted)
    print('wrote', OUT, len(accepted), 'rows')


if __name__ == '__main__':
    main()
