import argparse
import os
import re
import sys
import time

import requests
from bs4 import BeautifulSoup

# The Secretary of State rebuilt electionresults.nebraska.gov after the 2020
# election, so the old Clarity-style scrapers (precinct_url_scraper_2018_g.py
# and _2020_g.py) no longer work. On the new site the race list is served by
# resultsSW.aspx, one page per election type, and every race carries its own
# "Precinct Level" export button implemented as an ASP.NET postback that
# returns a multi-sheet .xlsx (one sheet per county, one row per precinct).
#
# Usage:
#   python3 precinct_url_scraper_2026_g.py --list          discover elections
#   python3 precinct_url_scraper_2026_g.py                 latest election
#   python3 precinct_url_scraper_2026_g.py --eid 25        2020 general, etc.
#
# Election ids change between site runs; --list prints the current ids.
# The live (latest) election is only addressable without an eid; archived
# elections are addressed with --eid, and not every archived election has
# precinct exports for every type.
#
# The exports are .xlsx files; converting them to the repository's CSV layout
# is a separate step. This script only downloads.

BASE_URL = 'https://electionresults.nebraska.gov/'
RESULTS_URL = BASE_URL + 'resultsSW.aspx'

# Fallback election types. Each page's own menu is authoritative, but types
# only ever appear there, so the fallback is what gets tried first.
ELECTION_TYPES = {
    'SW': 'CTY',   # statewide contests
    'CG': 'DIST',  # congressional
    'LD': 'DIST',  # legislature
}

# Race title -> file slug, same convention as the older scrapers.
# 'District NN' suffixes are handled separately.
OFFICE_SLUGS = {
    'For United States Senator': 'senate',
    'For Governor and Lt. Governor': 'governor',
    'For Secretary of State': 'secretary_of_state',
    'For Auditor of Public Accounts': 'state_auditor',
    'For State Treasurer': 'state_treasurer',
    'For Attorney General': 'attorney_general',
    'For Representative in Congress': 'house',
    'For Member of the Legislature': 'state_house',
    'For Presidential Electors': 'president',
}


def norm(text):
    """Collapse the site's double spaces (e.g. '6  Year Term')."""
    return ' '.join(text.split())


def get_page(session, url, tries=5, **kwargs):
    """The site intermittently answers with a redirect to an error page or
    truncates; retry until something resembling a results page comes back."""
    last_error = None
    for attempt in range(tries):
        try:
            response = session.get(url, timeout=45, **kwargs)
            response.raise_for_status()
            if 'ErrorPages' in response.text or len(response.content) < 1000:
                raise RuntimeError(f'unusable response ({len(response.content)} bytes)')
            return response
        except (requests.RequestException, RuntimeError) as error:
            last_error = error
            print(f'    retrying ({attempt + 1}): {error}', file=sys.stderr)
            time.sleep(3 * (attempt + 1))
    raise RuntimeError(f'{url} never returned a usable page: {last_error}')


def page_state(soup, page_url):
    """ASP.NET postback fields and the election identity of one results page."""
    hidden = {el.get('name'): (el.get('value') or '')
              for el in soup.find_all('input', type='hidden') if el.get('name')}
    date_text = hidden.pop('ctl00$hidElectionDate', '')
    type_text = hidden.pop('ctl00$hidElectionType', '')
    match = re.search(r'(\d{1,2})/(\d{1,2})/(\d{4})', date_text)
    return {
        'hidden': hidden,
        'date': (f'{match.group(3)}{int(match.group(1)):02d}{int(match.group(2)):02d}'
                 if match else None),
        'election': 'primary' if 'primary' in type_text.lower() else 'general',
        'page_url': page_url,
    }


def parse_races(soup):
    """[(race_title, precinct_event_target, raceid)] in page order."""
    races = []
    for box in soup.find_all('div', class_='display-results-box-wrapper'):
        heading = box.find('h1')
        if heading is None:
            continue
        title = norm(heading.get_text())
        precinct_button = box.find(
            'input', class_='export-button', attrs={'value': 'Precinct Level'})
        if precinct_button is None:
            continue
        target = precinct_button.get('name')
        if not target:
            continue
        races.append((title, target, precinct_button.get('raceid')))
    return races


def race_slug(title):
    district = None
    match = re.search(r'\bDistrict\s*0*([0-9]+)', title)
    if match:
        district = f'{int(match.group(1)):02d}'
    stripped = re.sub(r'\s*-\s*District\s*\d+.*$', '', norm(title))
    stripped = re.sub(r'\s*-\s*\d+ Year Term', '', stripped)
    slug = OFFICE_SLUGS.get(stripped) or OFFICE_SLUGS.get(strip_term(stripped))
    if slug is None:
        slug = re.sub(r'[^a-z0-9]+', '_', stripped.lower().replace('for ', ''))
        slug = slug.strip('_')
        print(f'    unknown office "{title}" -> slug "{slug}"')
    if slug and district:
        if slug == 'state_house':
            slug = f'state_house__{district}'
        else:
            district = str(int(district))   # keep the old house__N convention
            slug = f'{slug}__{district}'
    return slug or 'unknown'


def strip_term(title):
    """Tolerate the '- 6  Year Term' fragment when matching office slugs."""
    return re.sub(r'\s*-\s*\d+\s*Year Term\s*$', '', title)


def election_types_for_page(soup, eid_query):
    """Read this page's own menu so archived elections pick up their types."""
    types = {}
    for link in soup.find_all('a', href=re.compile(r'resultsSW\.aspx\?type=[A-Z]+')):
        params = dict(pair.split('=', 1) for pair in link['href'].split('?')[1].split('&'))
        types[params['type']] = params.get('map', 'CTY')
    return types or ELECTION_TYPES


def postback_export(session, state, target, out_path, refresh=None, tries=5):
    payload = dict(state['hidden'])
    payload['__EVENTTARGET'] = target
    payload['__EVENTARGUMENT'] = ''
    for attempt in range(tries):
        response = session.post(state['page_url'], data=payload, timeout=90,
                                headers={'Referer': state['page_url']})
        ctype = response.headers.get('Content-Type', '')
        if response.status_code == 200 and 'spreadsheetml' in ctype:
            with open(out_path, 'wb') as f:
                f.write(response.content)
            return len(response.content)
        print(f'    export did not come back ({response.status_code} {ctype}), retrying',
              file=sys.stderr)
        time.sleep(5 * (attempt + 1))
        if refresh is not None:
            # A stale viewstate makes the postback re-render the page instead
            # of returning the workbook, so re-fetch the page between tries.
            new_state = refresh()
            if new_state is not None:
                state = new_state
                payload = dict(state['hidden'])
                payload['__EVENTTARGET'] = target
                payload['__EVENTARGUMENT'] = ''
    raise RuntimeError(f'no export for {target}')


def scrape_election(session, eid=None, out_dir='.', date=None, election=None,
                    types=None, sleep_seconds=1.5):
    """Download the precinct-level export for every race in an election."""
    # A stale ASP.NET session from another election makes the export postbacks
    # re-render the page instead of returning the workbook; start clean.
    session.cookies.clear()
    eid_query = '' if eid is None else f'&eid={eid}'
    os.makedirs(out_dir, exist_ok=True)
    total = 0
    for election_type in types:
        page_url = (f'{RESULTS_URL}?type={election_type}&map={types[election_type]}'
                    f'{eid_query}')
        try:
            response = get_page(session, page_url)
        except RuntimeError as error:
            print(f'{election_type}: skipping, no usable results page '
                  f'({error})')
            continue
        soup = BeautifulSoup(response.text, 'lxml')
        state = page_state(soup, page_url)
        date = date or state['date']
        election = election or state['election']
        races = parse_races(soup)
        print(f'{election_type}: {len(races)} precinct-level races '
              f'({state["date"]} {state["election"]})')
        soup = BeautifulSoup(response.text, 'lxml')  # keep for refresh use
        referer = page_url

        def refresh():
            nonlocal soup, state
            response = get_page(session, page_url)
            soup = BeautifulSoup(response.text, 'lxml')
            new_state = page_state(soup, page_url)
            state = new_state
            return new_state

        for title, target, raceid in races:
            slug = race_slug(title)
            file_name = f'{date}__ne__{election}__{slug}.xlsx'
            out_path = os.path.join(out_dir, file_name)
            print(f'   {title} -> {file_name}')
            try:
                postback_export(session, state, target, out_path, refresh=refresh)
            except RuntimeError as error:
                print(f'    giving up on export: {error}', file=sys.stderr)
            total += 1
            time.sleep(sleep_seconds)
    print(f'downloaded {total} precinct exports to {out_dir}')


def list_elections(session, max_eid=60):
    """Probe the site's election ids and print what each one is."""
    seen = {}
    current = get_page(session, RESULTS_URL)
    soup = BeautifulSoup(current.text, 'lxml')
    state = page_state(soup, RESULTS_URL)
    for eid in range(1, max_eid + 1):
        try:
            response = get_page(session, BASE_URL + f'Default.aspx?eid={eid}', tries=3)
        except RuntimeError:
            continue
        match = re.search(r'ctl00\$hidElectionDate" id="hidElectionDate" value="([^"]*)"',
                          response.text)
        if not match:
            continue
        label = norm(match.group(1))
        seen.setdefault(label, []).append(eid)
        time.sleep(0.6)
    print('Election id -> date (latest = no eid needed):')
    for label, eids in seen.items():
        print(f'  {label}: eid ' + ', '.join(str(e) for e in eids))
    print(f'  current page: {state["date"]} {state["election"]} (no eid)')


def main():
    parser = argparse.ArgumentParser(
        description='Download precinct-level result exports from '
                    'electionresults.nebraska.gov.')
    parser.add_argument('--eid', type=int, default=None,
                        help='election id on the site; omitted = latest election')
    parser.add_argument('--date', default=None,
                        help='override the file date prefix, e.g. 20201103')
    parser.add_argument('--election', choices=('general', 'primary'), default=None,
                        help='override the general/primary part of the file name')
    parser.add_argument('--types', default=None,
                        help='comma-separated override of election types (e.g. SW,CG,LD)')
    parser.add_argument('--out-dir', default='.')
    parser.add_argument('--list', action='store_true',
                        help='probe and print the site\'s election ids, then exit')
    args = parser.parse_args()

    session = requests.Session()
    session.headers['User-Agent'] = (
        'Mozilla/5.0 (compatible; openelections-data-ne scraper)')

    if args.list:
        list_elections(session)
        return

    types = ELECTION_TYPES
    if args.types:
        types = {t: ('DIST' if t in ('CG', 'LD', 'PS', 'SE', 'RD', 'RG')
                     else 'CTY') for t in args.types.split(',')}
    scrape_election(session, eid=args.eid, out_dir=args.out_dir,
                    date=args.date, election=args.election, types=types)


if __name__ == '__main__':
    main()
