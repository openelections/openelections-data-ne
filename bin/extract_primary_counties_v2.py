"""Parse county-level values from the Nebraska SOS primary canvass books
(-layout text from pdfplumber page.extract_text(layout=True)).

Model
-----
Every vote table starts at a 'County' header token (a 'County' token
followed by a candidate name word). A block is one or more such token
positions near one line (side-by-side table halves); a header token that
appears 1-2 lines below an earlier one is a late-starting half of the
same block. 'Total' rows and county rows follow, possibly interleaving
two halves on one visual line. Races continue across pages where the
County header line repeats.

Numbers are segmented to the nearest preceding token (county name or
'Total') and assigned to the half whose header position is nearest on
the page. Race labels (office / district / party) come from heading
lines within a window above the block; a block without any label
inherits the race of the previous block (continuation pages). Each race
is validated against its certified 'Total' line (statewide totals).

Candidate names are NOT parsed here — the JSON catalog records column
counts and header fragments so a vision pass over the PDFs can supply
the labels per column.

Usage:  python3 extract_primary_counties_v2.py <book.txt> <catalog.json>
"""
import json
import sys

COUNTIES = set("Box Butte Keya Paha Red Willow Scotts Bluff".split()) | set(
    "Adams Antelope Arthur Banner Blaine Boone Boyd Brown Buffalo Burt Butler Cass "
    "Cedar Chase Cherry Cheyenne Clay Colfax Cuming Custer Dakota Dawes Dawson Deuel "
    "Dixon Dodge Douglas Dundy Fillmore Franklin Frontier Furnas Gage Garden Garfield "
    "Gosper Grant Greeley Hall Hamilton Harlan Hayes Hitchcock Holt Hooker Howard "
    "Jefferson Johnson Kearney Keith Kimball Knox Lancaster Lincoln Logan Loup "
    "Madison McPherson Merrick Morrill Nance Nemaha Nuckolls Otoe Pawnee Perkins "
    "Phelps Pierce Platte Polk Richardson Rock Saline Sarpy Saunders Seward Sheridan "
    "Sherman Sioux Stanton Thayer Thomas Thurston Valley Washington Wayne Webster "
    "Wheeler York".split())

import re
COUNTY_RE = re.compile(r"\b(?:" + "|".join(
    sorted((c.replace(' ', r'\\s+') for c in COUNTIES), key=len,
           reverse=True)) + r")\b")
NUM_RE = re.compile(r'(?<![\d,.])\d{1,3}(?:,\d{3})*\b')
PARTY_RE = re.compile(
    r'((?:Republican|Democratic|Libertarian|Legal Marijuana NOW)\s+Party'
    r'\s+[Nn]omination)', re.I)
HEADER_RE = re.compile(r'\bCounty\b')
TOTAL_RE = re.compile(r'\bTotal\b')
FOOTER_RE = re.compile(r'Primary Election.*Page \| (\d+)')

REJECT_AFTER = set('Precincts Republican Democratic Libertarian NOW Nonpartisan '
                   'Total Place Voting Ballot Overseas Polls Provisional Early '
                   'Voter Grand'.split())

OFFICE_RES = [
    (re.compile(r'President of the United States', re.I), 'President'),
    (re.compile(r'Member of the United States Senate\s*[–-]\s*Six Year Term',
                re.I), 'U.S. Senate - 6 Year Term'),
    (re.compile(r'Member of the United States Senate\s*[–-]\s*Two Year Term',
                re.I), 'U.S. Senate - 2 Year Term'),
    (re.compile(r'U\.S\. House of Representatives', re.I), 'U.S. House'),
    (re.compile(r'\bGovernor\b', re.I), 'Governor'),
    (re.compile(r'Secretary of State', re.I), 'Secretary of State'),
    (re.compile(r'State Treasurer', re.I), 'State Treasurer'),
    (re.compile(r'Attorney General', re.I), 'Attorney General'),
    (re.compile(r'Auditor of Public Accounts', re.I), 'State Auditor'),
    (re.compile(r'Public Service Commissioner', re.I),
     'Public Service Commissioner'),
    (re.compile(r'Member of the Legislature', re.I), 'State House'),
    (re.compile(r'State Board of Education', re.I),
     'Member of the State Board of Education'),
    (re.compile(r'Board of Regents', re.I), 'University Board of Regents'),
    (re.compile(r'Board of Governors\s+((?:\w[\w-]*\s+)+College)', re.I),
     None),
    (re.compile(r'Learning Community', re.I),
     'Learning Community Coordinating Council'),
    (re.compile(r'Director\s+((?:[\w-]+\s+){1,6}Natural Resources District)',
                re.I), None),
    (re.compile(r'Metropolitan Utilities District', re.I),
     'Metropolitan Utilities District of Omaha'),
    (re.compile(r'Director\s+((?:[\w-]+\s+){1,6}Public Power District)', re.I),
     None),
    # bare forms used in parenheticals and one-line headings
    (re.compile(r'U\.S\. Senate\s*[\u2013-]\s*Six Year Term', re.I),
     'U.S. Senate - 6 Year Term'),
    (re.compile(r'U\.S\. Senate\s*[\u2013-]\s*Two Year Term', re.I),
     'U.S. Senate - 2 Year Term'),
    (re.compile(r'United States Senate\s*[\u2013-]\s*Six Year Term', re.I),
     'U.S. Senate - 6 Year Term'),
    (re.compile(r'United States Senate\s*[\u2013-]\s*Two Year Term', re.I),
     'U.S. Senate - 2 Year Term'),
    (re.compile(r'Congressional District\s+\d+', re.I), 'U.S. House'),
]

DIST_RES = [
    (re.compile(r'Legislative District\s+(\d+)', re.I), 'LD'),
    (re.compile(r'Congressional District\s+(\d+)', re.I), 'CD'),
    (re.compile(r'(?:Subdistrict|Subdivision)\s+(\d+)', re.I), 'S'),
    (re.compile(r'(?<!Legislative )(?<!Congressional )(?<!Subdistrict )'
                r'(?<!Subdivision )(?<!\w)District\s+(\d+)', re.I), 'D'),
    (re.compile(r'\bAt Large\b', re.I), 'AL'),
]

NOISE_RE = re.compile(
    r'[Dd]id not (?:make|have)|Nominated without opposition|Nonpartisan Primary'
    r'|Vote For|Nominees per Office|Auto-advance|Statutory Reference'
    r'|Term Length|Write-In|may request|receive more', re.I)


def numbers_between(line, a, b):
    """ints in line[a:b]; ignores numbers inside (N precincts)."""
    out = []
    seg = line[a:b]
    for m in NUM_RE.finditer(seg):
        before = seg[:m.start()]
        if before.rfind('(') > before.rfind(')'):
            continue
        out.append(int(m.group(0).replace(',', '')))
    return out


def is_header_county(line, pos):
    m = re.match(r'\s+([A-Za-z\'.\-]+)', line[pos + len('County'):])
    return bool(m) and m.group(1) not in REJECT_AFTER


def find_pages(lines):
    pages, page = [], 1
    for line in lines:
        m = FOOTER_RE.search(line)
        if m:
            page = int(m.group(1))
        pages.append(page)
    return pages


def token_spans(line, cutoff=None):
    """sorted [(pos, kind, text)] for county names and 'Total' words."""
    toks = []
    for m in COUNTY_RE.finditer(line):
        if cutoff is None or m.start() < cutoff:
            toks.append((m.start(), 'county', m.group(0)))
    for m in TOTAL_RE.finditer(line):
        if cutoff is None or m.start() < cutoff:
            toks.append((m.start(), 'total', m.group(0)))
    toks.sort()
    return toks


def scan_labels(lines, start, back):
    """label matches in lines[start-back : start]."""
    offices, districts, parties = [], [], []
    for j in range(max(0, start - back), start):
        text = lines[j].replace('(Cont.)', ' ')
        if not text.strip() or NOISE_RE.search(text):
            continue
        if len(text.strip()) > 105:
            continue
        dist_away = start - j
        for m in PARTY_RE.finditer(text):
            if dist_away > 6:      # party line belongs to the table below
                continue
            parties.append({'line_dist': dist_away, 'pos': m.start(),
                            'text': m.group(0)})
            pm = re.search(r'\(([^)]+)\)', text[m.end():])
            if pm:
                parties[-1]['paren'] = pm.group(1)
        for res, tag in DIST_RES:
            for m in res.finditer(text):
                # district labels belong to the table directly below them
                if dist_away > 6:
                    continue
                window = text[max(0, m.start() - 30):m.end() + 30]
                districts.append({'line_dist': dist_away, 'pos': m.start(),
                                  'tag': tag,
                                  'recount': bool(re.search(r'[Rr]ecount',
                                                            window)),
                                  'n': m.group(1) if m.groups() else 'At Large'})
        for res, office in OFFICE_RES:
            m = res.search(text)
            if m:
                offices.append({'line_dist': dist_away, 'pos': m.start(),
                                'text': m.group(0),
                                'name': office or (m.group(1) or
                                                   '').strip() or
                                text.strip()})
    return offices, districts, parties


def parse_book(txt_path):
    lines = open(txt_path).read().split('\n')
    pages = find_pages(lines)

    header_groups = {}
    for i, line in enumerate(lines):
        poss = [m.start() for m in HEADER_RE.finditer(line)
                if is_header_county(line, m.start())]
        if poss:
            header_groups[i] = sorted(set(poss))
    group_lines = sorted(header_groups)

    # cluster: a header group 1-2 lines below another whose token starts
    # mid-page becomes a late half of the same block
    clusters = []
    for gl in group_lines:
        if clusters:
            prev = clusters[-1]
            gap = gl - prev['line']
            far = min(abs(a - b) for a in header_groups[gl]
                      for b in prev['origins']) > 20
        else:
            gap, far = None, False
        if clusters and gap == 1 and far:
            prev['origins'] = sorted(set(prev['origins'] +
                                         header_groups[gl]))
            prev['lines_'] = prev.get('lines_', []) + [gl]
        else:
            clusters.append({'line': gl, 'origins': header_groups[gl]})

    blocks = []
    for c in clusters:
        offices, districts, parties = scan_labels(
            lines, c['line'], 300)
        blocks.append({
            'line': c['line'], 'origins': c['origins'],
            'offices': offices, 'districts': districts, 'parties': parties,
            'page': pages[c['line']],
            'halves': [{'origin': p, 'rows': {}, 'totals': []}
                       for p in c['origins']],
        })

    # attribute data lines; tokens on a later block's header line that sit
    # before its first County token belong to the previous (open) block
    for bi, block in enumerate(blocks):
        start = block['line']
        end = blocks[bi + 1]['line'] if bi + 1 < len(blocks) else len(lines)
        for i in range(start, end + 1):
            if i >= len(lines):
                break
            line = lines[i]
            cutoff = blocks[bi + 1]['origins'][0] if i == end else None
            toks = token_spans(line, cutoff=cutoff)
            if not toks:
                continue
            _attribute(block, line, toks, i)
    resolve_pending(blocks, lines)
    return blocks, lines


def _attribute(block, line, toks, line_no):
    for k, (pos, kind, text) in enumerate(toks):
        best, dist = None, None
        for hpos in block['origins']:
            d = abs(pos - hpos)
            if dist is None or d < dist:
                best, dist = hpos, d
        half = block['halves'][block['origins'].index(best)]
        if kind == 'total':
            nxt = toks[k + 1][0] if k + 1 < len(toks) else len(line)
            vals = numbers_between(line, pos + len('Total'), nxt)
            if vals:
                half['totals'].append(vals)
        else:
            nxt = toks[k + 1][0] if k + 1 < len(toks) else len(line)
            vals = numbers_between(line, pos + len(text), nxt)
            if not vals:
                block.setdefault('pending', []).append(
                    (text, half, line_no))
                continue
            rows = half['rows']
            if text not in rows:
                rows[text] = vals
            elif vals == rows[text]:
                pass      # same values re-printed (page boundary)
            else:
                rows[text] = _merge(rows[text], vals)


def resolve_pending(blocks, lines):
    """a county row split across visual lines: the token line has no
    numbers; the numbers appear alone on a later line (headings in
    between). Attach the first following numbers-only line."""
    for bi, block in enumerate(blocks):
        for item in block.get('pending', []):
            county, half, line_no = item
            start = line_no + 1
            for j in range(start, min(start + 5, len(lines))):
                line = lines[j]
                if COUNTY_RE.search(line) or TOTAL_RE.search(line):
                    break           # another table row intervened
                if not NUM_RE.search(line):
                    continue
                if re.search(r'[A-Za-z]', line):
                    continue        # attach only pure numbers lines
                C = max((len(v) for v in half['rows'].values()), default=0)
                vals = numbers_between(line, 0, len(line))
                if not vals or (C and len(vals) != C):
                    continue
                if county not in half['rows']:
                    half['rows'][county] = vals
                break
    return [b for b in blocks if b.pop('pending', None)]


def _merge(old, new):
    if set(new) <= set(old):
        return old                      # subset re-print
    if len(new) > len(old):
        return new
    return old


def label_hints(lines, block):
    """per-half name fragments from the County line and the line above."""
    out = []
    line = lines[block['line']]
    above = lines[block['line'] - 1] if block['line'] > 0 else ''
    orig = block['origins']
    for hi, o in enumerate(orig):
        lo, hi_end = o, (orig[hi + 1] if hi + 1 < len(orig) else len(line))
        parts = {}
        for key, src in (('county_line', line), ('above', above)):
            seg = src[lo:hi_end]
            words = [w for w in seg.split()
                     if w != 'County' and not NUM_RE.search(w)]
            parts[key] = ' '.join(words)
        out.append(parts)
    return out


def validate_and_catalog(blocks, lines):
    catalog = []
    prev_keys = None          # race keys of the previous block's halves
    for bi, block in enumerate(blocks):
        offices = sorted(block['offices'], key=lambda x: x['line_dist'])
        parties = sorted(block['parties'],
                         key=lambda p: (p['line_dist'], p['pos']))
        dists = sorted(block['districts'],
                       key=lambda d: (d['line_dist'], d['pos']))
        k = len(block['halves'])
        orig = block['origins']

        def assign_by_pos(items):
            if len(items) == k:
                return items
            if len(items) == 1:
                return [items[0]] * k
            if k == 1 and items:
                return [min(items, key=lambda it: abs(it['pos'] - orig[0]))]
            return None

        p_assign = assign_by_pos(parties)
        d_assign = assign_by_pos(dists)
        if p_assign and len(p_assign) == 1 and k > 1:
            p_assign = [p_assign[0]] * k
        if d_assign and len(d_assign) == 1 and k > 1:
            d_assign = [d_assign[0]] * k

        def pname(p):
            if not p:
                return None
            return ('Legal Marijuana NOW'
                    if p['text'].lower().startswith('legal') else
                    p['text'].split(' Party ')[0].strip())

        rec = {'block': bi, 'page': block['page'], 'line': block['line'],
               'k': k, 'office': None, 'hint': label_hints(lines, block),
               'halves': []}
        if offices:
            rec['office'] = offices[0]['name']
        inherited = rec['office'] is None and not p_assign and \
            not d_assign and prev_keys is not None
        for hi in range(k):
            half = block['halves'][hi]
            party = pname(p_assign[hi]) if p_assign else None
            office_h = rec['office']
            if p_assign and p_assign[hi] and p_assign[hi].get('paren') and \
                    rec['office'] is None:
                paren = p_assign[hi]['paren']
                for res, o_name in OFFICE_RES:
                    pm = res.search(paren)
                    if pm:
                        office_h = o_name or pm.group(1)
                        break
            dist = None
            recount = False
            if d_assign and d_assign[hi]:
                dm = d_assign[hi]
                recount = dm.get('recount', False)
                dist = dm['n'] if dm['tag'] != 'AL' else 'At Large'
            if inherited and len(prev_keys) >= 1:
                use = prev_keys[hi] if len(prev_keys) == k else prev_keys[0]
                office_h, dist, party = use['office'], use['district'], \
                    use['party']
            elif office_h is not None and (dist is None or party is None):
                # a party-only block continuing an office's series (e.g.
                # CD tables one party per block) or a page continuation
                # whose office matches: borrow party/district
                for pk in (prev_keys or []):
                    if pk['office'] == office_h:
                        if party is None:
                            party = pk['party']
                        if dist is None:
                            dist = pk['district']
                        break
            rec['halves'].append({'party': party, 'district': dist,
                                  'dist_tag': (d_assign[hi]['tag']
                                               if d_assign and d_assign[hi]
                                               else None),
                                  'office': office_h, 'recount': recount,
                                  'inherited': inherited,
                                  'rows': half['rows'],
                                  'totals': half['totals']})
        prev_keys = [{'office': h['office'], 'district': h['district'],
                      'party': h['party']} for h in rec['halves']]
        catalog.append(rec)
    return catalog


def build_races(catalog):
    """Merge block halves into races; validate each race."""
    races = {}
    order = []
    problems = []
    for rec in catalog:
        for hi, h in enumerate(rec['halves']):
            C = max((len(v) for v in h['rows'].values()), default=0)
            if rec['page'] < 10:                   # turnout & abstract pages
                continue
            if C == 0:
                problems.append(f"p{rec['page']} b{rec['block']} h{hi}: "
                                f"no county rows")
                continue
            if h['recount']:
                problems.append(f"p{rec['page']} recount half skipped")
                continue
            office, dist, party = h['office'], h['district'], h['party']
            tag = h.get('dist_tag')
            if office is None and dist is not None:
                office = {'CD': 'U.S. House', 'LD': 'State House'}.get(tag)
            if office is None:
                problems.append(f"p{rec['page']} b{rec['block']} h{hi}: "
                                f"no office for {len(h['rows'])} rows "
                                f"(parties={h['party']}, dist={dist})")
                continue
            key = (office, dist, party or '')
            if key not in races:
                races[key] = {'C': C, 'rows': {}, 'totals': [],
                              'places': []}
                order.append(key)
            r = races[key]
            r['places'].append((rec['page'], rec['block'], hi))
            for county, vals in h['rows'].items():
                if len(vals) != C:
                    problems.append(f"{key} p{rec['page']}: row {county} "
                                    f"len {len(vals)} != C {C}")
                elif county in r['rows'] and r['rows'][county] != vals:
                    problems.append(f"{key} p{rec['page']}: duplicate county "
                                    f"{county} {vals} != {r['rows'][county]}")
                elif county not in r['rows']:
                    r['rows'][county] = vals
            for tot in h['totals']:
                if len(tot) == C and tot not in r['totals']:
                    r['totals'].append(tot)
    accepted = []
    for key in order:
        r = races[key]
        C = max([len(v) for v in r['rows'].values()] +
                [len(t) for t in r['totals']])
        r['C'] = C
        sums = [0] * C
        for county, vals in r['rows'].items():
            if len(vals) != C:
                continue    # flagged above
            for j in range(C):
                sums[j] += vals[j]
        if not r['totals']:
            problems.append(f"{key}: no certified Total row")
            continue
        if len(r['totals']) > 1:
            problems.append(f"{key}: multiple totals {r['totals']}")
        ok = sums == r['totals'][0]
        accepted.append({'key': key, 'C': C, 'rows': r['rows'],
                         'totals': r['totals'][0], 'sums': sums, 'ok': ok,
                         'places': r['places']})
    return accepted, problems


def main():
    txt_path = sys.argv[1] if len(sys.argv) > 1 else \
        '/tmp/cleanwork/2024_primary.txt'
    out_path = sys.argv[2] if len(sys.argv) > 2 else \
        '/tmp/cleanwork/catalog_2024.json'
    blocks, lines = parse_book(txt_path)
    catalog = validate_and_catalog(blocks, lines)
    with open(out_path, 'w') as fh:
        json.dump(catalog, fh, indent=1, default=str)
    print(f'== {txt_path}: {len(blocks)} blocks')
    accepted, problems = build_races(catalog)
    print(f'-- races: {len(accepted)}')
    for r in accepted:
        status = 'OK' if r['ok'] else 'MISMATCH'
        print(f"  {r['key']} C={r['C']} counties={len(r['rows'])} {status}")
        if not r['ok']:
            print(f"     sums={r['sums']} vs totals={r['totals']}")
    if problems:
        print('-- problems:')
        for p in problems:
            print('  ', p)


if __name__ == '__main__':
    main()
