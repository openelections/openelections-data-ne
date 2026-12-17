"""Merge vision-captured candidate labels with parser-validated county
values from the NE primary canvass books and write the two county CSVs.

Labels were read from the book pages themselves (each race block's
column headers) across 2022 & 2024 primary canvass books; county values
& certified totals come from bin/extract_primary_counties_v2.py.
"""
import csv
import os
import sys

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from extract_primary_counties_v2 import parse_book, validate_and_catalog, \
    build_races

LABELS = {
    '2024': {
        ('U.S. Senate - 6 Year Term', None, 'Legal Marijuana NOW'):
            ['Kenneth Peterson', 'Kerry Eddy'],
        ('U.S. Senate - 6 Year Term', None, 'Republican'):
            ['Deb Fischer', 'Arron Kowalski'],
        ('U.S. Senate - 2 Year Term', None, 'Democratic'):
            ['Preston Love Jr.'],
        ('U.S. Senate - 2 Year Term', None, 'Republican'):
            ['Pete Ricketts', 'John Glen Weaver', 'Mac Stevens'],
        ('President', None, 'Republican'):
            ['Nikki Haley', 'Perry Johnson', 'Donald J. Trump'],
        ('President', None, 'Democratic'):
            ['Joseph R. Biden Jr.', 'Dean Phillips'],
        ('President', None, 'Libertarian'):
            ['Charles Ballay', 'Jacob Hornberger', 'Lars Mapstead',
             'Chase Russell Oliver', 'Michael Rectenwald', 'Mike ter Maat'],
        ('U.S. House', '1', 'Republican'): ['Mike Flood', 'Michael Connely'],
        ('U.S. House', '1', 'Democratic'): ['Carol Blood'],
        ('U.S. House', '2', 'Republican'): ['Dan Frei', 'Don Bacon'],
        ('U.S. House', '2', 'Democratic'): ['Tony Vargas'],
        ('U.S. House', '3', 'Republican'):
            ['Adrian Smith', 'John Walz', 'Robert McCuiston'],
        ('U.S. House', '3', 'Democratic'): ['Daniel Ebers', 'David J. Else'],
        ('Public Service Commissioner', '1', 'Republican'):
            ['Dan Watermeier'],
        ('Public Service Commissioner', '3', 'Republican'): ['Tim Schram'],
        ('State House', '1', ''):
            ['Dennis Schaardt', 'Bob Holman', 'Glenda Willnerd',
             'Robert Hallstrom'],
        ('State House', '3', ''):
            ['Felix Ungerman', 'Victor Rountree'],
        ('State House', '5', ''):
            ['Flint Harkness', 'Margo R. Juarez', 'Gilbert Ayala'],
        ('State House', '7', ''):
            ['Christopher N. Geary', 'Dunixi Guereca', 'Tim C. Pendrell',
             'Ben Salazar'],
        ('State House', '9', ''):
            ['Julia K. Palzer', 'John Cavanaugh Jr.'],
        ('State House', '11', ''):
            ['Terrell McKinney', 'Calandra Cooper', 'Ernie Chambers'],
        ('State House', '13', ''):
            ['Tracy Hightower-Henne', 'Nick Batter', 'Ashlei Spivey',
             'Matthew Clough'],
        ('State House', '15', ''):
            ['Dave Wordekemper', 'Anthony D. Hanson', 'Roxie Kracl',
             'Scott Thomas', 'Peter Mayberry'],
        ('State House', '17', ''):
            ['Glen Meyer', 'Cindy Kai', 'Mike Albrecht'],
        ('State House', '19', ''):
            ['Rob Dover', 'Jeanne M. Reigle', 'Melissa Temple'],
        ('State House', '21', ''):
            ['Seth Derner', 'Beau Ballard', 'Bryan Paseka'],
        ('State House', '23', ''):
            ['Dennis C. Fujan', 'Alan Zavodny', 'Jacob A. Wolff',
             'Jared Storm', 'Allie French', 'Larissa Schultz'],
        ('State House', '25', ''):
            ['Carolyn Bosn', 'Nicki Behmer Popp', 'Maher Aurang Zeb'],
        ('State House', '27', ''):
            ['Jason Prokop', 'Dawn Liphardt'],
        ('State House', '29', ''):
            ['Eliot Bostar'],
        ('State House', '31', ''):
            ['Kathleen Kauth', 'Mary Ann Folchert'],
        ('State House', '33', ''):
            ['Michelle R. Smith', 'Dan Lonowski', 'Paul C. Hamelink',
             'Joshua Frederick'],
        ('State House', '35', ''):
            ['Dan Quick', 'Ray Aguilar'],
        ('State House', '37', ''):
            ['Stanley Clouse', 'Lana Peister', 'Nathan Leach'],
        ('State House', '39', ''):
            ['Tony Sorrentino', 'Allison Heimes'],
        ('State House', '41', ''):
            ['Daniel D. McKeon', 'Nadine Diane Bane', 'Ethan Clark'],
        ('State House', '43', ''):
            ['Tanya Storer', 'Tony Tangwall'],
        ('State House', '45', ''):
            ['Rita Sanders', 'Sarah F. Centineo'],
        ('State House', '47', ''):
            ['Paul E. Strommen', 'Larry L.S. Bolinger'],
        ('State House', '49', ''):
            ['Bob Andersen', 'Caleb Muhs', 'Jen Day'],
        ('Member of the State Board of Education', '1', ''):
            ['Liz Davids', 'Kristin Christensen'],
        ('Member of the State Board of Education', '2', ''):
            ['Maggie Douglas', 'Linda Vermooten', 'Karen Morgan'],
        ('Member of the State Board of Education', '3', ''):
            ['Lisa Schonhoff', 'Bill McAllister'],
        ('Member of the State Board of Education', '4', ''):
            ['Stacy Matula', 'Liz Renner', 'LeDonna White Griffin'],
        ('University Board of Regents', '3', ''):
            ['Jim Scheer'],
        ('University Board of Regents', '4', ''):
            ['Elizabeth R. O\'Connor', 'Jim Rogers'],
        ('University Board of Regents', '5', ''):
            ['Rob Schafer', 'Gary L. Rogge', 'Jerome Wohleb'],
        ('University Board of Regents', '8', ''):
            ['Barbara Weitz', 'Zachary Mellender'],
        ('Learning Community Coordinating Council', '2', ''):
            ['Sharnelle Shelton', 'Carol Hahn'],
        ('Learning Community Coordinating Council', '4', ''):
            ['Angie Miller', 'Stephen Bloom', 'Brooktynn Blood',
             'Raquel Dixon Rodriguez'],
        ('Learning Community Coordinating Council', '6', ''):
            ['Jason Taylor', 'Tim Hall', 'Michael J. Elkins'],
        ('Lower Platte South Natural Resources District', '1', ''):
            ['Don Jacobson', 'Carla McCullough Dittman', 'Rod DeBuhr'],
        ('Papio-Missouri River Natural Resources District', '1', ''):
            ['Rodney Storm', 'Dan Conway', 'Shawn Mohr Melotz',
             'Van Harman'],
        ('Metropolitan Utilities District of Omaha', '1', ''):
            ['Jim Begley'],
        ('Metropolitan Utilities District of Omaha', '2', ''):
            ['Dennis J. Madsen', 'David Friend', 'Patrick M. Brennan'],
        ('Norris Public Power District', None, ''):
            ['Alan A. Wallman', 'Kenny Myers', 'James A. Zvolanek'],
        ('Omaha Public Power District', '8', ''):
            ['Mike Cavanaugh', 'Tyler Sondag', 'Morgan Rye-Craft'],
    },
    '2022': {
        ('U.S. House', '1', 'Republican'):
            ['Jeff Fortenberry', 'Curtis D. Huffman', 'Thireena Yuki Connely',
             'John Glen Weaver', 'Mike Flood'],
        ('U.S. House', '1', 'Democratic'):
            ['Patty Pansing Brooks', 'Jazari Kual Zakaria'],
        ('U.S. House', '2', 'Republican'): ['Don Bacon', 'Steve Kuehl'],
        ('U.S. House', '2', 'Democratic'):
            ['Alisha Shelton', 'Tony Vargas'],
        ('U.S. House', '3', 'Republican'): ['Adrian Smith', 'Mike Calhoun'],
        ('U.S. House', '3', 'Democratic'): ['David J. Else', 'Daniel M. Wik'],
        ('U.S. House', '3', 'Legal Marijuana NOW'): ['Mark Elworth Jr.'],
        ('Governor', None, 'Republican'):
            ['Michael Connely', 'Brett Lindstrom', 'Donna Nicole Carpenter',
             'Lela McNinch', 'Theresa Thibodeau', 'Jim Pillen', 'Troy Wentz',
             'Charles W. Herbster', 'Breland Ridemour'],
        ('Governor', None, 'Democratic'):
            ['Carol Blood', 'Roy A. Harris'],
        ('Governor', None, 'Libertarian'): ['Scott Zimmerman'],
        ('Secretary of State', None, 'Republican'):
            ['Bob Evnen', 'Rex Schroder', 'Robert J. Borer'],
        ('State Treasurer', None, 'Republican'):
            ['John Murante', 'Paul Anderson'],
        ('State Treasurer', None, 'Libertarian'): ['Katrina Tomsen'],
        ('Attorney General', None, 'Republican'):
            ['Jennifer Hicks', 'Mike Hilgers'],
        ('Attorney General', None, 'Legal Marijuana NOW'):
            ['Larry Bolinger'],
        ('State Auditor', None, 'Republican'):
            ['Mike Foley', 'Larry Anderson'],
        ('State Auditor', None, 'Libertarian'): ['Gene Siadek'],
        ('State Auditor', None, 'Legal Marijuana NOW'): ['L. Leroy Lopez'],
        ('Public Service Commissioner', '4', 'Republican'):
            ['Rod Johnson', 'Eric Kamler'],
        ('Public Service Commissioner', '5', 'Republican'):
            ['Kevin Stocker', 'Mary Ridder', 'Dakota Delka'],
        ('State House', '2', ''):
            ['Robert Clements', 'Sarah J. Slattery', 'Janet Chung',
             'Schuyler Windham'],
        ('State House', '4', ''):
            ['Cindy Maxwell-Ostdiek', 'R. Brad von Gillern'],
        ('State House', '6', ''):
            ['Christian Mirch', 'Elizabeth Hallgren', 'Machaela Cavanaugh'],
        ('State House', '8', ''):
            ['Megan Hunt', 'Katie Opitz', 'Marilyn Arant Asher'],
        ('State House', '10', ''):
            ['Wendy DeBoer', 'Lou Ann Goding'],
        ('State House', '12', ''):
            ['Haile Kucera', 'Robin Richards', 'Merv Riepe',
             'Bob Borgeson'],
        ('State House', '14', ''):
            ['John Arch', 'Cori Villegas', 'Rob Plugge'],
        ('State House', '16', ''):
            ['Ben Hansen', 'Connie L. Petersen'],
        ('State House', '18', ''):
            ['Clarice Jackson', 'Christy Armendariz', 'Michael Young'],
        ('State House', '20', ''):
            ['Julie Fredrickson', 'Stu Dornan', 'John A. Fredrickson'],
        ('State House', '22', ''):
            ['Mike Moser', 'Mike Goos', 'Roy M. Zach'],
        ('State House', '24', ''):
            ['Jana Hughes', 'Patrick Hotovy', 'Write-In Scatterings'],
        ('State House', '26', ''):
            ['George C. Dungan III', 'Bob Van Valkenburg', 'Russ Barger',
             'Larry Weixelman'],
        ('State House', '28', ''):
            ['Jane Raybould', 'Roy A. Christensen'],
        ('State House', '30', ''):
            ['Myron Dorn'],
        ('State House', '32', ''):
            ['Tom Brandt'],
        ('State House', '34', ''):
            ['Loren Lippincott', 'Michael Reimers'],
        ('State House', '36', ''):
            ['Angie Lauritsen', 'Rick Holdcroft'],
        ('State House', '38', ''):
            ['Tyler R. Cappel', 'Dave Murman'],
        ('State House', '40', ''):
            ['Barry DeKay', 'Keith F. Kube', 'Mark Patefield',
             'Robert E. Johnston'],
        ('State House', '42', ''):
            ['Chris Bruns', 'Brenda K. Fourtner', 'Mike Jacobson'],
        ('State House', '44', ''):
            ['Edward Dunn', 'Teresa J. Ibach'],
        ('State House', '46', ''):
            ['James Michael Bowers', 'James A. Herrold', 'Danielle Conrad'],
        ('State House', '48', ''):
            ['Don L. Lease II', 'Brian Hardin', 'Talon Cordle',
             'Scott Shaver', 'Jeremiah Jake Teeple'],
        ('Member of the State Board of Education', '5', ''):
            ['Kirk Penner', 'Helen Raikes'],
        ('Member of the State Board of Education', '6', ''):
            ['Sherry Jones', 'Danielle Helzer'],
        ('Member of the State Board of Education', '7', ''):
            ['Robin Stevens', 'Pat Moore', 'Elizabeth Tegtmeier'],
        ('Member of the State Board of Education', '8', ''):
            ['John Sieler', 'Deborah Neary', 'Marni Hodgen'],
        ('University Board of Regents', '6', ''):
            ['Paul R. Kenney', 'Julie Hohnke'],
        ('University Board of Regents', '7', ''):
            ['Matt Williams', 'Nolan Gurnsey', 'Kathy Wilmot'],
        ('Metropolitan Community College', '2', ''):
            ['Erin Feichtinger', 'Tammy L. Wright', 'Jon Tucker'],
        ('Metropolitan Community College', 'At Large', ''):
            ['John Horsechief', 'Kristen DuPree', 'Cornelius F. Williams',
             'John M. McCarthy'],
        ('Southeast Community College', '5', ''):
            ['Josie Rodriguez', 'Megan Neiles-Brasch', 'Joann M. Herrington'],
        ('Learning Community Coordinating Council', '1', ''):
            ['Brian Thommes', 'Gerald Mike Kuhn II', 'Brenda Banks',
             'Ryan Cohagan'],
        ('Learning Community Coordinating Council', '3', ''):
            ['Mark Hoeger', 'Sally Otis', 'Chris Tooker'],
        ('Learning Community Coordinating Council', '5', ''):
            ['Andy Allen', 'Erik Servellon', 'Tonya Ward', 'Douglas Brady'],
        ('Lower Big Blue Natural Resources District', '2', ''):
            ['Heidi McClintock', 'Chad G. Weichel', 'James Hahn'],
        ('Lower Elkhorn Natural Resources District', '6', ''):
            ['Mark Burenheide', 'David Gustin', 'Chuck Hamerik'],
        ('Lower Platte South Natural Resources District', '1', ''):
            ['David A. Kendle', 'Jim Schultz', 'Gary Hellerich'],
        ('Upper Big Blue Natural Resources District', '7', ''):
            ['Ronda L. Rich', 'Wayne A. Nestor', 'Anthony J. Bohaty'],
        ('Upper Big Blue Natural Resources District', 'At Large', ''):
            ['Becky Roesler', 'Eugene R. Ulmer', 'Jacob Ericksen',
             'Curtis Farrall', 'Teresa Otte'],
        ('Upper Republican Natural Resources District', '10', ''):
            ['Brock Stromberger', 'Brad K. Dixon', 'Steven Grams'],
        ('Metropolitan Utilities District of Omaha', '6', ''):
            ['Mike McGowan', 'John S. McCollister', 'Dan Ryberg'],
        ('Metropolitan Utilities District of Omaha', '7', ''):
            ['Ronald Wanek', 'Scott Murray', 'Bob Sidzyik', 'Bob Lausten'],
        ('Loup River Public Power District', None, ''):
            ['Jim Donoghue', 'John Hannah', 'Brian Oppliger'],
        ('Nebraska Public Power District', '4', ''):
            ['Larry E. Linstrom', 'Bill Hoyt', 'David Gale'],
        ('Omaha Public Power District', '4', ''):
            ['Gary Lynn Rogge', 'Matt Core', 'Jim Grotrian',
             'Randy J. Davis'],
        ('Omaha Public Power District', '5', ''):
            ['Craig Moody', 'Kevin Ryan', 'David Goldsmith'],
    },
}

# overrides: (office, district) -> (csv office, csv district)
OFFICE_REWRITE = {
    '2024': {
        ('U.S. House', '1'): ('U.S. House - District 1', ''),
        ('U.S. House', '2'): ('U.S. House - District 2', ''),
        ('U.S. House', '3'): ('U.S. House - District 3', ''),
        ('Norris Public Power District', None):
            ('Norris Public Power District', 'Central'),
    },
    '2022': {
        ('Loup River Public Power District', None):
            ('Loup River Public Power District', '3'),
    },
}

REPO = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))


def csv_office_dist(year, office, dist):
    for (o, d), (co, cd) in OFFICE_REWRITE[year].items():
        if o == office and d == dist:
            return co, cd
    return office, dist


def main():
    year, txt_path, out_csv = sys.argv[1], sys.argv[2], sys.argv[3]
    blocks, lines = parse_book(txt_path)
    catalog = validate_and_catalog(blocks, lines)
    races, problems = build_races(catalog)
    labels = LABELS[year]
    rows = []
    for r in races:
        if not r['ok']:
            raise SystemExit(f'total mismatch: {r["key"]}')
        office, dist, party = r['key']
        col_labels = labels.get(r['key'])
        if col_labels is None:
            raise SystemExit(f'no labels for {r["key"]}')
        if len(col_labels) != r['C']:
            raise SystemExit(f'label count {len(col_labels)} != C {r["C"]} '
                             f'for {r["key"]}')
        for county in sorted(r['rows']):
            for i, cand in enumerate(col_labels):
                co, cd = csv_office_dist(year, office, dist)
                rows.append([county, co, cd, party, cand,
                             r['rows'][county][i]])
    rows.sort(key=lambda x: (x[0], x[1], x[2], x[4], str(x[3])))
    with open(out_csv, 'w', newline='') as fh:
        w = csv.writer(fh)
        w.writerow(['county', 'office', 'district', 'party', 'candidate',
                    'votes'])
        w.writerows(rows)
    print(f'{out_csv}: {len(rows)} rows, {len(races)} races')
    for p in problems:
        print('  note:', p)


if __name__ == '__main__':
    main()
