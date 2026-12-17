"""Extract the major 2024 general races from the certified canvass book.

Every 'County' header anchor starts a table column on its page; the race is
the nearest candidate-surname run above or beside the anchor (matched by x
position); county rows run downward inside the column, each row line may
hold one county per column, and a race is validated against the certified
'Total' row in its column before it is written."""
import csv
import os
import re

import pdfplumber

PDF = '/tmp/ne_sources/2024_general_canvass.pdf'
OUT = '2024/20241105__ne__general__canvass_county_totals.csv'

ALL = set("Box Butte Keya Paha Red Willow Scotts Bluff".split()) | set(
    "Adams Antelope Arthur Banner Blaine Boone Boyd Brown Buffalo Burt Butler Cass "
    "Cedar Chase Cherry Cheyenne Clay Colfax Cuming Custer Dakota Dawes Dawson Deuel "
    "Dixon Dodge Douglas Dundy Fillmore Franklin Frontier Furnas Gage Garden Garfield "
    "Gosper Grant Greeley Hall Hamilton Harlan Hayes Hitchcock Holt Hooker Howard "
    "Jefferson Johnson Kearney Keith Kimball Knox Lancaster Lincoln Logan Loup "
    "Madison McPherson Merrick Morrill Nance Nemaha Nuckolls Otoe Pawnee Perkins "
    "Phelps Pierce Platte Polk Richardson Rock Saline Sarpy Saunders Seward Sheridan "
    "Sherman Sioux Stanton Thayer Thomas Thurston Valley Washington Wayne Webster "
    "Wheeler York".split())

RACES = {
    'President': dict(
        markers=['Trump', 'Harris'], n=6,
        candidates=[('Donald J. Trump & JD Vance', 'Republican'),
                    ('Kamala D. Harris & Tim Walz', 'Democratic'),
                    ('Chase Oliver & Mike ter Maat', 'Libertarian'),
                    ('Cornel West & Melina Abdullah', 'Legal Marijuana NOW'),
                    ('Jill Stein & Samson Kpadenou', 'By Petition'),
                    ('Write-In Scatterings', '')],
        totals=[564816, 369995, 6399, 3062, 2887, 5023]),
    'U.S. Senate - 6 Year Term': dict(
        markers=['Fischer', 'Osborn'], n=3,
        candidates=[('Deb Fischer', 'Republican'),
                    ('Dan Osborn', 'By Petition'),
                    ('Write-In Scatterings', '')],
        totals=[499124, 436493, 2719]),
    'U.S. Senate - 2 Year Term': dict(
        markers=['Ricketts'], n=4,
        candidates=[('Pete Ricketts', 'Republican'),
                    ('Preston Love Jr.', 'Democratic'),
                    ('Write-In', ''),
                    ('Scatterings', '')],
        totals=[585103, 349902, 2925, 590]),
    'U.S. House - District 1': dict(
        markers=['Flood'], n=4,
        candidates=[('Mike Flood', 'Republican'),
                    ('Carol Blood', 'Democratic'),
                    ('Write-In', ''),
                    ('Scatterings', '')],
        totals=[187559, 124498, 2879, 577]),
    'U.S. House - District 2': dict(
        markers=['Bacon'], n=3,
        candidates=[('Don Bacon', 'Republican'),
                    ('Tony Vargas', 'Democratic'),
                    ('Write-In Scatterings', '')],
        totals=[160198, 154369]),
    'U.S. House - District 3': dict(
        markers=['Smith', 'Ebers'], n=2,
        candidates=[('Adrian Smith', 'Republican'),
                    ('Daniel Ebers', 'Democratic')],
        totals=[137263, 162613]),
}

pdf = pdfplumber.open(PDF)


def page_lines(page):
    words = page.extract_words(keep_blank_chars=False)
    words = sorted(words, key=lambda w: (w['top'], w['x0']))
    lines, cur = [], []
    for w in words:
        if cur and abs(cur[-1]['top'] - w['top']) > 2.5:
            lines.append(cur)
            cur = []
        cur.append(w)
    if cur:
        lines.append(cur)
    return lines


def main():
    races = {name: {} for name in RACES}
    race_totals = {name: None for name in RACES}

    for pageno in range(9, 24):
        lines = page_lines(pdf.pages[pageno - 1])
        word_recs = []
        for k, line in enumerate(lines):
            for w in line:
                word_recs.append((k, w['text'], w['x0'], w['x1']))

        # surname runs: per word position on marker lines
        runs = []   # (line_k, x_center, race)
        for k, text, x0, x1 in word_recs:
            for race, spec in RACES.items():
                if any(re.search(r'\b' + re.escape(m) + r'\b', text)
                       for m in spec['markers']) and 'County' != text \
                        and 'Total' != text:
                    runs.append((k, (x0 + x1) / 2, race))
                    break

        def race_for(k_line, x):
            best = None
            for run_k, run_x, run_race in runs:
                if run_k <= k_line + 4:
                    d = abs(run_x - x)
                    if d <= 90 and (best is None or d < best[0]):
                        best = (d, run_race)
            return best[1] if best else None

        # county anchors: every 'County' token per line with the race above it
        anchors = []
        for k, text, x0, x1 in word_recs:
            if text == 'County':
                race = race_for(k, (x0 + x1) / 2)
                if race:
                    anchors.append((k, (x0 + x1) / 2, race))

        for k, cx, race in anchors:
            spec = RACES[race]
            n = spec['n']
            seg_counties = {}
            seg_total = None
            for k2, text, x0, x1 in [(kk, t, a, b) for kk, t, a, b in word_recs
                                     if kk >= k]:
                pass
            # walk words after the anchor line, segmenting by county names
            county_words = [rec for rec in word_recs
                            if rec[0] >= k + 1 and rec[2] >= cx - 60]
            county_words.sort(key=lambda w: (w[0], w[2]))
            # county name runs down each column: iterate rows via counties
            rows = []
            row = None
            last_y = None
            for wk, wtext, wx0, wx1 in county_words:
                if wk >= k + 1 and wtext in ALL and wx0 >= cx - 60:
                    if row:
                        rows.append(row)
                    row = {'county': wtext, 'k': wk, 'nums': []}
                elif row is not None and abs(row['k'] - wk) <= 1:
                    if wtext == 'Total' and row['k'] == wk - 1 or \
                            (wtext == 'Total' and abs(row['k'] - wk) <= 1):
                        continue
                    if wtext.isdigit() or wtext.replace(',', '').isdigit():
                        row['nums'].append(wtext.replace(',', ''))
                    elif wtext == 'Total':
                        continue
                    else:
                        break
            if row:
                rows.append(row)
            for row in rows:
                if len(row['nums']) == n:
                    races[race].setdefault(row['county'], row['nums'])
            # totals: 'Total' tokens inside this column
            for wk, wtext, wx0, wx1 in county_words:
                if wtext == 'Total' and abs(wk - (k + 1)) <= 2:
                    nums = []
                    for wk2, wtext2, wx02, wx12 in county_words:
                        if wk2 == wk + 1 and wx0 <= wx02 < wx1:
                            if wtext2.replace(',', '').isdigit():
                                nums.append(wtext2.replace(',', ''))
                    if len(nums) == n and race_totals[race] is None:
                        race_totals[race] = nums[:n]

    accepted_rows = []
    for race, spec in RACES.items():
        counties = races[race]
        totals = race_totals[race]
        n = spec['n']
        sums = [0] * n
        for county, values in counties.items():
            for i in range(n):
                if i < len(values) and str(values[i]).isdigit():
                    sums[i] += int(values[i])
        book_total = [int(v) for v in totals] if totals else None
        ok = book_total == sums and book_total == spec['totals']
        print(f'{race}: counties={len(counties)} sums={sums} '
              f'book_total={book_total} expected={spec["totals"]} '
              f'{"OK" if ok else "UNVERIFIED"}')
        if not ok:
            continue
        for county, values in counties.items():
            for i, (cand, party) in enumerate(spec['candidates']):
                v = values[i] if i < len(values) else ''
                accepted_rows.append([county, 'Countywide', race, '', party,
                                      cand, int(v) if str(v).isdigit() else v])

    os.makedirs(os.path.dirname(OUT) or '.', exist_ok=True)
    with open(OUT, 'w', newline='') as fh:
        writer = csv.writer(fh)
        writer.writerow(['county', 'precinct', 'office', 'district', 'party',
                         'candidate', 'votes'])
        writer.writerows(accepted_rows)
    print('wrote', OUT, len(accepted_rows), 'rows')


if __name__ == '__main__':
    main()
