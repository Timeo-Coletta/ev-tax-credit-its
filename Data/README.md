# Data

This project uses data from Atlas EV Hub's state dashboards, where an observation is an original vehicle registration count by Month x ZIP x Make x Model (first time a vehicle appears in a state DMV's system). For controls, demographic data comes from the U.S. Census and public charger data comes from the National Laboratory of the Rockies through free APIs. Files in the `Model Build` folder clean and standardize files from the `Data/Export Data` and `Data/Controls` folders into the `Data/Merged Data` folder.

## Folder structure

| Folder | Contents | Created by |
|---|---|---|
| `Export Data/` | Raw dashboard exports, one folder per state (`<ST> Raw/`) | Browser exports (see below), not in repo |
| `Controls/` | Crosswalks, ACS, election, and charger data | Downloads; some by `Build Controls.R` |
| `Merged Data/` | Cleaned state files and the ZCTA × month panel | `Build Merged States.R`, `Build State Panel.R` |

## Sources

| Data | Source | Accessed | How obtained | File(s) |
|---|---|---|---|---|
| EV registrations | Atlas EV Hub state dashboards | November 2, 2026 | Dashboard exports | `Export Data/<ST> Raw/` |
| 2020-2024 5-year demographic estimates | American Community Survey | December 13, 2026 | tidycensus API Query in `Build Controls.R` | `Controls/acs5_2024_zcta_raw.csv`
| U.S. Election Returns by County | Harvard Dataverse, MIT Election Lab | November 2, 2026 | Manual Download | `Controls/countypres_2000-2024.tab` |
| Public Level 2 + DC fast ports | U.S. Department of Energy Alternative Fuels Data Center | December 9, 2026 | AFDC API (developer.nlr.gov) in `Build Controls.R` | `Controls/afdc_ev_stations_2026-12-09.csv` |
| ZIP -> ZCTA crosswalk | HRSA UDS Mapper | November 2, 2026| Manual download | `Controls/ZIPCodetoZCTACrosswalk2025UDS.xlsx` |
| ZCTA -> County Crosswalk with Population weights | Missouri Census Data Center (Geocorr 2022) | December 9, 2026 | Manual download | `Controls/geocorr_zcta_county.csv`
| Census ZCTA -> county relationship file | U.S. Census Bureau | December 9, 2026 | URL download in `Build Controls.R` | `Controls/tab20_zcta520_county20_natl.txt` |

## Registration data collection

### What was collected
Counts for registrations by ZIP x month x make/model. For many ZIP codes, the count for an observation in a given month is usually 1 because of the granularity (e.g. how many Tesla Cybertrucks registered in XX ZIP code in January 2026?). Data was collected for Texas, Minnesota, Colorado, New Mexico, New York, Maine, Vermont, and New Jersey.

### How it was collected
I used a .js browser script (available on request, written with AI assistance) in each state dashboard's console to automate the data export which takes a few hours depending on your CPU's memory. It exported statewide totals and ZIP totals of registrations, then one ZIP table per make and model written as part files. The following steps describe the process:
1. Open a state's dashboard.
2. Click "Reset Filters."
3. Open the console and type `allow pasting`.
4. Paste the export js script to automate filtering and exports based on the data you need.

### Reproducing it manually
Atlas EV Hub's state dashboards have a data export feature. Set the month, make and model filters, then export the ZIP table. However, doing it by hand would require thousands of manual downloads (it requires an individual export for each month x make x model x zip table of original registrations).

### State notes
Colorado's registration snapshots aren't reported perfectly on the 1st of the month (usually the 7th with some anomalies), so they measure something slightly different from the other states. I account for this by matching snapshots to the month at their midpoint (e.g. a snapshot from Feb 7th to March 7th shows up as February) and making registrations day-weighted (e.g. especially important if the window is 28 days or 35, windows > 45 days are dropped). NY DMV files through October 2025 were linked directly from the NY dashboard page, which is where I downloaded them. This data also included non-EV vehicle registrations. Any data that comes after is exported via the js script flow. Data for Maine, Vermont, and New Jersey was exported but not used in the analysis; ME had an early data cutoff in March 2026, VT and NJ had non-monthly aggregation.

## Controls
Processing for all control files is documented in `Build Controls.R`. Files marked "Manual download" in the Sources table must be downloaded by hand into `Data/Controls/`. The Geocorr 2022 settings I used for `geocorr_zcta_county.csv` are:
- States: CO, ME, MN, NJ, NM, NY, TX, VT
- Source geography: ZCTA; target geography: County
- Weighting variable: 2020 Census population
- "Ignore census blocks with a value of 0 for the weighting variable": checked
- Output: CSV only

## Checking a reproduction
Check `Data/Merged Data/Merge Report.csv` and compare make/model sums vs. ZIP totals by state-month (they should match, mismatches are listed in report).

## Not included in the repo
The `Export Data/` folder is not included in the repository because it is too large (2.1 GB, files > 100 MB). Your own API keys should be stored in `.Renviron` as `CENSUS_API_KEY=` and `NREL_API_KEY=` so that you don't push them to GitHub. 

## Data license copied from Atlas EV Hub
This State EV Registration Database is made available under the Open Database License: http://opendatacommons.org/licenses/odbl/1.0/. Any rights in individual contents of the database are licensed under the Database Contents License: http://opendatacommons.org/licenses/dbcl/1.0/