# One-off data fixes, December 2026

These scripts repaired the issues that made the repo fail its
[Data Tests](https://github.com/openelections/openelections-data-tests) workflow
(OpenElections data tests v2.2.0): 23,366 duplicate entries across 189 files and
704 rows missing required values. They are kept for provenance; they are not
meant to be re-run, since the fixes are already applied to the data and the
scripts hard-code local paths used when they were run.

Every fix preserves vote totals: zero/duplicate rows contribute nothing to sums,
and differing rows are renamed, not merged. Per-candidate totals were verified
to be unchanged against the pre-fix data (except 2008, where offices were split
by judge name with row values unchanged).

## What ran

- `fix_2008.py` — The 2008 source workbook ("2008 General Precinct Abstract.xlsx",
  from openelections-sources-ne) carries a Race# column and judge names that were
  dropped when the CSV was built, so multi-judge judicial retention races
  (Workers' Compensation, County, District courts, etc.) collided into duplicate
  keys. The script realigns the CSV 1:1 with the workbook and appends each judge's
  name to the office, e.g. `Workers' Compensation Court Judge Laureen K. Van Norman`.
- `fix_dedup.py` — 2010/2012/2014/2020. County canvass reports list the same
  ballot-counting line twice per race (two "EV/AB" or "Absentee/Early Vote"
  lines, all-zero repeats, 2010 "NA"-vote blocks). Differing counting lines get
  a " 2" suffix; zero/"NA" duplicate rows are dropped.
- `fix_2016.py` — 2016 + the 2014 Sarpy county file. Restores Lancaster precinct
  names mangled into Excel scientific notation ("01E02" -> "1.00E+02") by
  aligning each race block against `2016Lancaster.xls`; fills Box Butte's three
  unnamed President blocks as Hillary Clinton / Gary Johnson / Jill Stein
  (block order, confirmed by county totals); labels blank county/precinct total
  rows "Countywide"; fills in "Registered Voters"/"Ballots Cast" offices in
  Richardson; corrects one Thomas judge row mislabeled "Yes" instead of "No";
  deletes junk all-"NA" rows.

Two additional small fixes not in these scripts: renaming Box Butte's second
"Early"/"Handcount" counting-batch rows in district 43 (2016 statewide and county
files) and restoring the real second Sioux absentee line for Governor (2014
statewide and county files) that carried 2 votes twice in the source.
