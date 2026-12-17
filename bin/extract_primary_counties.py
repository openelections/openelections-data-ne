"""Extract county-level rows from the Nebraska primary canvass books
(2022 + 2024), one county CSV per book, validated per race against the
certified 'Total' row."""
import csv
import os
import re
import sys

import pdfplumber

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

FOOTER_RE = re.compile(r'Primary Election.*Page \| \d+')
PARTY_RE = re.compile(
    r'(Republican|Democratic)\s+Party\s+Nomination\s*(?:\(([^)]+)\))?')
NUM_RE = re.compile(r'^\d{1,3}(?:,\d{3})*$')
COUNTY_RE = re.compile(
    r'\b(?:' + '|'.join(re.escape(c) for c in sorted(ALL)) + r')\b')

OFFICE_PATTERNS = [
    (re.compile(r'President of the United States', re.I), 'President'),
    (re.compile(r'Congressional District', re.I), 'U.S. House'),
    (re.compile(r'United States Senate', re.I), 'U.S. Senate'),
    (re.compile(r'\bGovernor\b', re.I), 'Governor'),
    (re.compile(r'Secretary of State', re.I), 'Secretary of State'),
    (re.compile(r'State Treasurer', re.I), 'State Treasurer'),
    (re.compile(r'Attorney General', re.I), 'Attorney General'),
    (re.compile(r'Auditor of Public Accounts', re.I), 'State Auditor'),
    (re.compile(r'Public Service Commissioner', re.I),
     'Public Service Commissioner'),
    (re.compile(r'Member of the Legislature', re.I), 'State House'),
    (re.compile(r'State Board of Education', re.I), 'State Board of Education'),
    (re.compile(r'Board of Regents', re.I), 'University Board of Regents'),
    (re.compile(r'Board of Governors', re.I), 'Community College'),
    (re.compile(r'Learning Community', re.I),
     'Learning Community Coordinating Council'),
    (re.compile(r'Natural Resources District', re.I), 'District Director'),
    (re.compile(r'Metropolitan Utilities District', re.I),
     'Metropolitan Utilities District of Omaha'),
    (re.compile(r'Public Power District', re.I), 'Public Power District'),
    (re.compile(r'Reclamation District', re.I), 'Reclamation District'),
    (re.compile(r'Educational Service Unit', re.I), 'Educational Service Unit'),
]


def clean(text):
    text = re.sub(r'\((?:Cont\.?|Continued)\)', ' ', text)
    text = FOOTER_RE.sub('', text)
    return ' '.join(text.split())


def lines_of_page(page):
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
    clean_lines = []
    for line in lines:
        good_words = []
        for w in line:
            if not isinstance(w.get('text', ''), str):
                print('  dropped word:', repr(w)[:80])
                continue
            good_words.append(w)
        if good_words:
            clean_lines.append(good_words)
    return clean_lines


def parse_book(pdf_path):
    import warnings
    warnings.filterwarnings('ignore')
    logging = None
    pdf = pdfplumber.open(pdf_path)
    races = {}
    race_totals = {}

    for pageno in range(12, min(50, len(pdf.pages) + 1)):
        try:
            plines = lines_of_page(pdf.pages[pageno - 1])
        except Exception as e:
            print(f'  !! p{pageno}: page failed to extract ({e})')
            continue
        if not plines:
            continue

        anchors = []
        for j, line in enumerate(plines):
            try:
                for m in re.finditer(r'\bCounty\b', line):
                    anchors.append((j, m.start()))
            except (TypeError, AttributeError):
                continue
        if not anchors:
            continue
        anchors.sort(key=lambda ax: (ax[0], ax[1]))

        # column regions per anchor LINE (two anchors on one line = two
        # columns): [anchor_x - 2, next_anchor_x - 2); the last one runs to
        # the line end (the layout keeps rows column-aligned)
        for anchor_j, anchor_x in anchors:
            same_line = [ax2 for jj, ax2 in anchors if jj == anchor_j
                         and ax2 > anchor_x]
            col_start = anchor_x
            col_end = (same_line[0] - 2) if same_line else \
                len(plines[anchor_j]) + 60

            # race: nearest heading lines above that name an office
            office = district = party = None
            heading_bits = [clean(plines[j2])
                            for j2 in range(max(0, anchor_j - 6), anchor_j)
                            if plines[j2]]
            heading_text = ' '.join(b for b in heading_bits if b)
            for pattern, office in OFFICE_PATTERNS:
                if pattern.search(heading_text):
                    break
            else:
                continue
            m2 = re.search(r'(?:Legislative )?District\s*(\d+)|'
                           r'Sub(?:district|division)\s*(\d+)|'
                           r'No\.?\s*(\d+)', heading_text, re.I)
            if m2 and m2.group(1):
                district = str(int(m2.group(1)))
            elif m2 and m2.group(2):
                district = str(int(m2.group(2)))
            elif m2 and m2.group(3):
                district = str(int(m2.group(3)))
            m_party = PARTY_RE.search(heading_text)
            if m_party:
                party = m_party.group(1)
            key = (office, district, party)

            # per-column candidate label: non-numeric words in [col_start,
            # col_end) over the three lines above the County line
            candidate_words = []
            for j2 in range(max(0, anchor_j - 3), anchor_j + 1):
                line = plines[j2]
                for w in line:
                    w_x = w['x0']
                    if col_start <= w_x < col_end and \
                            w['text'] != 'County' and w['text'] != 'Total' \
                            and not NUM_RE.match(w['text']) and \
                            not re.search(r'Party Nomination', w['text']) and \
                            not re.search(r'Primary Election', w['text']):
                        candidate_words.append(w['text'])
            label = ' '.join(candidate_words).strip()

            # county rows within the column, with the Total row
            total_row = None
            county_seq = []
            for j2 in range(anchor_j + 1, len(plines)):
                line = plines[j2]
                if re.search(r'General Election', line):
                    break
                marks = []
                for m in re.finditer(
                        r'(?P<cty>\b(?:' + '|'.join(
                            re.escape(c) for c in sorted(ALL)) + r')\b)'
                        r'|(?P<tot>\bTotal\b)', line):
                    x = m.start('cty') if m.group('cty') else m.start('tot')
                    if col_start <= x < col_end:
                        marks.append(
                            (x, 'county' if m.group('cty') else 'total',
                             m.group('cty')))
                if not marks:
                    continue
                marks.sort()
                for i2, (x2, kind, name) in enumerate(marks):
                    end = marks[i2 + 1][0] if i2 + 1 < len(marks) else col_end
                    body = line[x2:end]
                    nums = [t.replace(',', '')
                            for t in re.findall(r'[\d,]+', body)]
                    if kind == 'total':
                        if total_row is None or len(nums) > len(total_row):
                            total_row = nums
                    else:
                        county_seq.append((name, nums))

            entry = races.setdefault(key, {'candidate': '', 'counties': {}})
            if label and (not entry['candidate'] or len(label) >
                          len(entry['candidate']) and label != 'Total'):
                if label and not label == 'Total':
                    if len(label) > len(entry['candidate']):
                        entry['candidate'] = label
            for county, nums in county_seq:
                if county not in entry['counties']:
                    entry['counties'][county] = nums
            if total_row is not None:
                race_totals.setdefault(key, None)
                if race_totals[key] is None or len(total_row) > \
                        len(race_totals[key]):
                    race_totals[key] = total_row
    return races, race_totals


def main(book_txt, pdf_path, out_path):
    races, race_totals = parse_book(pdf_path)
    accepted = []
    print(f'== {pdf_path}')
    for key in sorted(races):
        office, district, party = key
        entry = races[key]
        counties = entry['counties']
        candidate = entry['candidate']
        totals = race_totals.get(key)
        if not counties or not totals or not candidate:
            print(f'  skip (no total/rows/candidate): {key}')
            continue
        n = len(totals)
        sums = [0] * n
        bad = 0
        for county, values in counties.items():
            if len(values) != n:
                bad += 1
                continue
            for i in range(n):
                if values[i].isdigit():
                    sums[i] += int(values[i])
        expected = [int(v.replace(',', '')) for v in totals]
        ok = sums == expected
        print(f'  {office} [{party}] d={district}: cand={candidate!r} '
              f'counties={len(counties)} sums={sums} certified={totals} '
              f'bad={bad} {"OK" if ok else "MISMATCH"}')
        if not ok:
            continue
        for county, values in sorted(counties.items()):
            if len(values) != n:
                continue
            accepted.append([county, office, district, '', party, candidate,
                             int(v) if str(v).isdigit() else v])
    with open(out_path, 'w', newline='') as fh:
        writer = csv.writer(fh)
        writer.writerow(['county', 'office', 'district', 'party', 'candidate',
                         'votes'])
        writer.writerows(accepted)
    print('wrote', out_path, len(accepted), 'rows')


if __name__ == '__main__':
    main(sys.argv[1], sys.argv[2], sys.argv[3])
