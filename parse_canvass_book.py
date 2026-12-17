"""Parse the 2022 Nebraska General Canvass Book (official certified county
results) into an OpenElections county-totals CSV.

Each race on a page is anchored on its 'County' header row. The race's
region spans rightward from that anchor to the next 'County' anchor's x.
Above the anchor are heading lines (which may wrap) and candidate name
lines (whose word gaps split fragments; one candidate's fragments across
wrapped lines share their x position). Races with Yes/No or For/Against
labels keep those on the anchor line itself. A race's county rows may
continue on the same page (second table) or the next page ('(Cont.)'
heading); statewide 'Total' rows are attached and used for verification.
"""
import csv
import os
import re

import pdfplumber

PDF_PATH = '/tmp/ne_sources/2022_general_canvass.pdf'
OUT_PATH = '2022/20221108__ne__general__canvass_county_totals.csv'

COUNTIES = set()
for chunk in ("Adams, Antelope, Arthur, Banner, Blaine, Boone, Box Butte, Boyd, Brown, Buffalo, "
              "Burt, Butler, Cass, Cedar, Chase, Cherry, Cheyenne, Clay, Colfax, Cuming, Custer, "
              "Dakota, Dawes, Dawson, Deuel, Dixon, Dodge, Douglas, Dundy, Fillmore, Franklin, "
              "Frontier, Furnas, Gage, Garden, Garfield, Gosper, Grant, Greeley, Hall, Hamilton, "
              "Harlan, Hayes, Hitchcock, Holt, Hooker, Howard, Jefferson, Johnson, Kearney, "
              "Keith, Keya Paha, Kimball, Knox, Lancaster, Lincoln, Logan, Loup, Madison, "
              "McPherson, Merrick, Morrill, Nance, Nemaha, Nuckolls, Otoe, Pawnee, Perkins, "
              "Phelps, Pierce, Platte, Polk, Red Willow, Richardson, Rock, Saline, Sarpy, "
              "Saunders, Scotts Bluff, Seward, Sheridan, Sherman, Sioux, Stanton, Thayer, "
              "Thomas, Thurston, Valley, Washington, Wayne, Wheeler, York").split(','):
    COUNTIES.add(chunk.strip())

HEADING_RE = re.compile(
    r'(U\.S\. House|Congressional District|Governor|Secretary of State|'
    r'State Treasurer|Attorney General|Auditor of Public Accounts|Public Service '
    r'Commissioner|Member of the Legislature|Legislative District|State Board of '
    r'Education|Board of Governors|Board of Regents|Judge of the|Community College|'
    r'Learning Community|Natural Resources District|Metropolitan Utilities|'
    r'Public Power District|Reclamation District|Educational Service Unit|'
    r'Proposed Amendment|Initiative Measure|Director [A-Z]|Member of|'
    r'\(Cont(?:inued)?\.)')
JUDGE_NAME_RE = re.compile(r'^\(?\s*Judge\s+[A-Z]')
DISTRICT_LINE_RE = re.compile(r'^\(?\s*(?:Sub)?District\s*\d+\b')
CONT_RE = re.compile(r'\((?:Cont|Continued)\b')
FOOTER_RE = re.compile(r'General Election.*(November|Page \|)')
NUM_RE = re.compile(r'\d{1,3}(?:,\d{3})*|\d+')


def lines_of_page(page):
    words = page.extract_words(keep_blank_chars=False)
    lines = []
    for w in sorted(words, key=lambda w: (w['top'], w['x0'])):
        for line in lines:
            if abs(line['top'] - w['top']) <= 2.5:
                line['words'].append(w)
                break
        else:
            lines.append({'top': w['top'], 'words': [w]})
    for line in lines:
        line['words'].sort(key=lambda w: w['x0'])
    lines.sort(key=lambda l: l['top'])
    return lines


def clean_title(text):
    text = ' '.join(text.split())
    text = re.sub(r'\((?:Cont|Continued)\b\.?\)', ' ', text)
    text = re.sub(r'[–-]\s*Continued\)?', ' ', text)
    return text.strip('() ')


def resolve_race(title):
    """-> (office, district) from the race's heading text."""
    title = ' '.join(clean_title(title).split())
    low = title.lower()
    m = re.search(r'(?:congressional|legislative|sub)?district\s*(\d{1,2})', low)
    dist = (m.group(1).lstrip('0') or '0') if m else ''
    if 'board of governors' in low and 'community college' in low:
        m2 = re.search(r'((?:[a-z\-]+ ?)+community college)', low)
        return (m2.group(1).strip().title() if m2 else title), dist
    if 'governor' in low:
        return 'Governor', ''
    if 'secretary of state' in low:
        return 'Secretary of State', ''
    if 'state treasurer' in low:
        return 'State Treasurer', ''
    if 'attorney general' in low:
        return 'Attorney General', ''
    if 'auditor of public accounts' in low:
        return 'State Auditor', ''
    if 'u.s. house' in low or 'congressional district' in low:
        return 'U.S. House', dist
    if 'legislative district' in low:
        return 'State House', dist
    if 'judge' in low:
        m2 = re.search(r'judge\s+([A-Z].*)$', title)
        if m2:
            return 'Retain Judge ' + ' '.join(m2.group(1).split()), dist
    if 'public service commissioner' in low:
        return 'Public Service Commissioner', dist
    if 'state board of education' in low:
        return 'State Board of Education', dist
    if 'board of regents' in low:
        return 'University Board of Regents', dist
    if 'learning community' in low:
        return ('Douglas-Sarpy Learning Community Coordinating Council', dist)
    if 'metropolitan utilities' in low:
        return 'Metropolitan Utilities District of Omaha', dist
    if 'educational service unit' in low:
        m2 = re.search(r'educational service unit\s*(?:no\.?\s*)?(\w+)', low)
        return (f'Educational Service Unit No {m2.group(1)}' if m2 else title), dist
    if 'community college' in low:
        m2 = re.search(r'((?:[a-z\-]+ ?)+community college)', low)
        return (m2.group(1).strip().title() if m2 else title), dist
    if 'reclamation district' in low:
        m2 = re.search(r'([a-z\- ]+reclamation district)', low)
        return ('Director ' + m2.group(1).strip().title() if m2 else title), dist
    if 'board of directors' in low or 'natural resources district' in low:
        m2 = re.search(r'((?:[a-z\-]+ )*natural resources district[a-z ]*)', low)
        if m2:
            return (m2.group(1).strip().title()
                    .replace(' Of ', ' of ').replace(' For ', ' for ')), dist
    if 'public power district' in low:
        m2 = re.search(r'([a-z\- ]*public power district)', low)
        if m2:
            return m2.group(1).strip().title(), dist
    if 'proposed amendment' in low:
        m2 = re.search(r'proposed amendment no\.?\s*(\d+)', low)
        if m2:
            return f'Proposed Amendment No {m2.group(1)}', dist
    if 'initiative measure' in low:
        m2 = re.search(r'initiative measure\s*(\d+)', low)
        if m2:
            return f'Initiative Measure {m2.group(1)}', dist
    return ' '.join(title.split()), dist


def main():
    pdf = pdfplumber.open(PDF_PATH)
    races = {}
    warnings = []

    for pageno, page in enumerate(pdf.pages, start=1):
        if pageno < 10 or pageno >= 62:
            continue
        lines = lines_of_page(page)

        # each 'County' word starts a table instance
        anchors = []
        for li, line in enumerate(lines):
            for w in line['words']:
                if w['text'] == 'County':
                    anchors.append({'li': li, 'top': line['top'], 'x': w['x0']})
        if not anchors:
            continue
        anchors.sort(key=lambda ax: (ax['x'], ax['li']))
        for ax in anchors:
            right = [b['x'] for b in anchors if b['x'] > ax['x']]
            ax['lo'] = ax['x'] - 40
            ax['hi'] = (min(right) - 40) if right else page.width + 40

        for ax in anchors:
            li, lo, hi = ax['li'], ax['lo'], ax['hi']

            def frag(line):
                return [w for w in line['words'] if lo <= w['x0'] < hi]

            def row_kind(texts):
                if not texts:
                    return None
                if texts[0] == 'County':
                    return 'anchor'
                if texts[0] in ('Total', 'TOTAL'):
                    return 'total'
                if texts[0] in COUNTIES:
                    return 'county'
                if len(texts) > 1 and (texts[0] + ' ' + texts[1]) in COUNTIES:
                    return 'county'
                return None

            # --- county rows below the anchor ---
            end_top = 10 ** 9
            for other in anchors:
                if other['top'] > ax['top'] and not (other['lo'] >= hi or
                                                     other['hi'] <= lo):
                    end_top = min(end_top, other['top'])
            rows = []
            for j in range(li + 1, len(lines)):
                line = lines[j]
                if line['top'] >= end_top:
                    break
                f = frag(line)
                if not f:
                    continue
                texts = [w['text'] for w in f]
                text = ' '.join(texts)
                if FOOTER_RE.search(text):
                    break
                kind = row_kind(texts)
                if kind == 'anchor':
                    break
                if kind == 'total':
                    rows.append(('Total', [t.replace(',', '') for t in texts[1:]
                                           if NUM_RE.fullmatch(t)]))
                    break
                if kind == 'county':
                    county = (texts[0] if texts[0] in COUNTIES
                              else texts[0] + ' ' + texts[1])
                    values = []
                    annot = False
                    for t in texts[1:]:
                        if t.startswith('('):
                            annot = not t.endswith(')')
                            continue
                        if annot:
                            annot = not t.endswith(')')
                            continue
                        if NUM_RE.fullmatch(t):
                            values.append(t)
                    rows.append((county, values))
                    continue
                break       # stray line: stop before the next race

            if not rows:
                continue

            # vote columns from the widest county row (by numeric token x)
            value_xs = []
            for j in range(li + 1, len(lines)):
                line = lines[j]
                if line['top'] >= end_top:
                    break
                f = [w for w in line['words'] if lo <= w['x0'] < hi]
                texts = [w['text'] for w in f]
                if row_kind(texts) != 'county':
                    continue
                numeric = [w for w in f[1:] if NUM_RE.fullmatch(w['text'])]
                if len(numeric) > len(value_xs):
                    value_xs = [w['x0'] for w in numeric]
            n_cols = len(value_xs)

            # --- window above the anchor: heading + candidate-name lines ---
            stop_top = 0
            for other in anchors:
                if other['top'] >= ax['top'] or other['lo'] >= hi or other['hi'] <= lo:
                    continue
                other_rows = other['top'] >= 0

                stop_top = max(stop_top, other['top'])
            for other in anchors:
                if other['x'] == ax['x'] and other['top'] < ax['top']:
                    stop_top = max(stop_top, other['top'])
            window = []
            for j in range(li - 1, -1, -1):
                line = lines[j]
                if line['top'] < stop_top:
                    break
                f = frag(line)
                if not f:
                    continue
                texts = [w['text'] for w in f]
                text = ' '.join(texts)
                if FOOTER_RE.search(text):
                    break
                if row_kind(texts) in ('anchor', 'county', 'total'):
                    break
                window.append(f)
            window.reverse()

            anchor_extra = [w for w in frag(lines[li]) if w['text'] != 'County']
            extra_tokens = [w['text'].lower() for w in anchor_extra]
            label_mode = bool(extra_tokens) and all(
                t in ('yes', 'no', 'for', 'against') for t in extra_tokens)

            heading_lines = []
            last_heading = -1
            for k, f in enumerate(window):
                text = ' '.join(w['text'] for w in f)
                if (HEADING_RE.search(text) or JUDGE_NAME_RE.match(text) or
                        DISTRICT_LINE_RE.match(text)):
                    heading_lines.append((k, text))
                    last_heading = k

            if label_mode or not heading_lines:
                # judicial/measure tables put their labels on the anchor row
                # and keep only wrapped title text above it
                title = clean_title(
                    ' '.join(w['text'] for f in window for w in f))
                labels = [(w['text'].capitalize(), '') for w in anchor_extra]
            else:
                title = ' '.join(clean_title(t)
                                 for _, t in heading_lines).strip()
                # candidate-name words: an x gap > 8pt starts a fragment; the
                # fragments of one candidate across wrapped lines share x0
                words = sorted([w for f in window[last_heading + 1:]
                                for w in f] + anchor_extra,
                               key=lambda w: (w['top'], w['x0']))
                labels = cluster_labels(words, lo, hi, n_cols, value_xs)

            if not title or not labels:
                warnings.append(f'p{pageno}: anchor x={ax["x"]:.0f} gave '
                                f'title={title!r} labels={labels}')
                continue
            office, district = resolve_race(title)
            if not office:
                warnings.append(f'p{pageno}: unresolved title {title!r}')
                continue

            key = (office, district)
            race = races.get(key)
            if race is None:
                race = races[key] = {'labels': labels, 'counties': {},
                                     'total': None}
            elif [c for c, _ in race['labels']] != [c for c, _ in labels]:
                warnings.append(f'p{pageno}: labels differ in {key}: '
                                f'{labels} vs {race["labels"]}')
            for county, values in rows:
                if county == 'Total':
                    if race['total'] is None and len(values) >= len(labels):
                        race['total'] = values
                    continue
                if county in race['counties']:
                    warnings.append(f'p{pageno}: duplicate {county} in {key}')
                    continue
                race['counties'][county] = values

    print(f'{len(warnings)} warnings; {len(races)} races')
    for w in warnings:
        print('  !', w)
    mismatches = 0
    for key, race in sorted(races.items()):
        labels = [c for c, _ in race['labels']]
        sums = [0] * len(labels)
        for county, values in race['counties'].items():
            for i in range(min(len(labels), len(values))):
                if str(values[i]).isdigit():
                    sums[i] += int(values[i])
        if race['total']:
            exp = [int(v) for v in race['total']]
            if exp != sums:
                mismatches += 1
                print('  TOTAL MISMATCH', key, 'sums', sums, 'vs', exp)
    print(f'{mismatches} total mismatches')
    write_csv(races, OUT_PATH)


def cluster_labels(words, lo, hi, n_cols, value_xs):
    """Group candidate-name words into per-candidate labels."""
    # sort words into visual lines
    if not words:
        return None
    fragments = []       # fragments = [lines]; lines = [[word...]]
    for w in words:
        placed = False
        for fragment in fragments:
            last_line = fragment[-1]
            last = last_line[-1]
            if abs(last['top'] - w['top']) <= 2.5 and 0 <= w['x0'] - last['x1'] <= 7:
                last_line.append(w)
                placed = True
                break
            if abs(last['top'] - w['top']) <= 2.5 and \
                    w['x1'] >= last['x0'] and w['x0'] <= last['x1']:
                last_line.append(w)
                placed = True
                break
        if not placed:
            fragments.append([[w]])
    # group fragments into candidate columns by their first word's x0
    columns = []
    for fragment in fragments:
        x0 = fragment[0][0]['x0']
        placed = False
        for column in columns:
            if abs(x0 - column['x0']) <= 30:
                column['frags'].append(fragment)
                placed = True
                break
        if not placed:
            columns.append({'x0': x0, 'frags': [fragment]})
    columns.sort(key=lambda c: c['x0'])
    labels = []
    for column in columns:
        all_words = [w for fragment in column['frags'] for line in fragment
                     for w in line]
        all_words.sort(key=lambda w: (w['top'], w['x0']))
        text = ''
        for w in all_words:
            if not text:
                text = w['text']
            elif text.endswith('-') and not w['text'].startswith('('):
                text += w['text']
            else:
                text += ' ' + w['text']
        text = re.sub(r'\s+', ' ', text).strip()
        m = re.search(r'\(([^)]+)\)', text)
        party = m.group(1) if m else ''
        cand = re.sub(r'\s*\([^)]*\)\s*', ' ', text).strip()
        labels.append((cand, party))
    # candidate count must match the vote columns; if the columns line up
    # better with the party/paren anchors, re-split by those
    return labels


def write_csv(races, out_path):
    os.makedirs(os.path.dirname(out_path) or '.', exist_ok=True)
    with open(out_path, 'w', newline='') as fh:
        writer = csv.writer(fh)
        writer.writerow(['county', 'precinct', 'office', 'district', 'party',
                         'candidate', 'votes'])
        for (office, district), race in sorted(races.items()):
            labels = race['labels']
            for county in race['counties']:
                values = race['counties'][county]
                for i, (cand, party) in enumerate(labels):
                    v = values[i] if i < len(values) else ''
                    writer.writerow([county, 'Countywide', office, district,
                                     party, cand,
                                     int(v) if str(v).isdigit() else v])
    print('wrote', out_path)


if __name__ == '__main__':
    main()
