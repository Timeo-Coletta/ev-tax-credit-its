# ==============================================================================
# Title:    Build Controls
# Author:   Timeo Coletta
# Created:  2026-11-12 Last updated: 2026-12-16
#
# Purpose:  This script builds ZCTA-level demographic, political, and charging access
#           controls for the analysis. It creates the crosswalks that link ZIP codes to
#           ZCTAs (the Census approximation of ZIP codes) and ZCTAs to counties, so that
#           every control lines up with the analysis panel built in 'Build State Panel.R'.
#
# Inputs:   Data/Controls/
#           - ZIPCodetoZCTACrosswalk2025UDS.xlsx       (ZIP -> ZCTA crosswalk)
#           - geocorr_zcta_county.csv                  (ZCTA -> County Crosswalk with Population weights)
#           - tab20_zcta520_county20_natl.txt          (ZCTA -> county, downloaded below)
#           - acs5_2024_zcta_raw.csv                   (ACS 2020-2024 5-year estimates, downloaded below)
#           - countypres_2000-2024.tab                 (MIT Election Lab county returns)
#           - afdc_ev_stations_2026-12-09.csv          (AFDC public Level 2 + DC fast ports)
#
# Outputs:  Data/Controls/
#           - zip_to_zcta.csv                          (ZIP -> ZCTA lookup, used by the panel)
#           - zcta_controls.csv                        (one row per ZCTA with all controls)
#             controls: population, income, share of households earning $200k+, voting shares
#                       (population and area weighted), main county codes (for clustering SEs),
#                       and public ports per 1,000 people
#
# Notes:    - ZCTAs that span counties get a population-weighted average of county vote shares 
#             and a land area-weighted robustness check (see B)
#           - Chargers counted only if open before Sept 30, 2025 (see D)
#           - To re-download the ACS or charger data, create a .Renviron file (not tracked by Git)
#             with your free API keys: CENSUS_API_KEY=your_key (sign-up at
#             api.census.gov/data/key_signup.html) and NREL_API_KEY=your_key (developer.nlr.gov/signup)
#
# Requires: tidyverse, readxl, tidycensus
# ==============================================================================

# load packages
library(tidyverse)
library(readxl)

# A: Crosswalks and population weighted county file

# read the ZIP to ZCTA crosswalk, reading every column as text to keep leading 0s
zip_zcta_cross <- read_excel("Data/Controls/ZIPCodetoZCTACrosswalk2025UDS.xlsx",
                             col_types = "text")

# keep only the necessary columns (ZIP_JOIN_TYPE flags ZIPs assigned to a surrounding ZCTA)
zip_zcta_cross <- zip_zcta_cross |>
  select(STATE, ZIP_CODE, ZCTA, ZIP_JOIN_TYPE)

# save the ZIP -> ZCTA lookup as a CSV in the controls folder
write_csv(zip_zcta_cross, "Data/Controls/zip_to_zcta.csv")

# inspect results (ZIP codes and ZCTAs should be <chr> with leading 0s)
glimpse(zip_zcta_cross)

# download the Census ZCTA to county relationship file (only if not already downloaded)
url  <- "https://www2.census.gov/geo/docs/maps-data/data/rel2020/zcta520/tab20_zcta520_county20_natl.txt"
dest <- "Data/Controls/tab20_zcta520_county20_natl.txt"
if (!file.exists(dest)) download.file(url, dest)

# read the ZCTA population file
zcta_pop <- read_csv("Data/Controls/geocorr_zcta_county.csv",
                             col_types = cols(.default = col_character()))

# clean ZCTA file to remove description row, rows with no ZCTA, and fix data types
zcta_pop <- zcta_pop |>
  slice(-1) |>
  filter(str_trim(zcta) != "") |>
  mutate(afact = as.numeric(afact)) |>
  group_by(zcta) |>
  mutate(weight = afact / sum(afact)) |>
  ungroup()

# check that ZCTA population weights add up to 1
zcta_pop |> group_by(zcta) |>
  summarise(total = sum(weight)) |>
  summary()

# read the ZCTA to county file and compute each county's share of the ZCTA's land area
zcta_county <- read_delim(dest, delim = "|",
                          col_types = cols(.default = col_character()))

# keep only columns relevant for analysis and weight county membership by land area
zcta_county <- zcta_county |>
  select(GEOID_ZCTA5_20, GEOID_COUNTY_20, NAMELSAD_COUNTY_20, AREALAND_PART) |>
  filter(!is.na(GEOID_ZCTA5_20)) |>
  group_by(GEOID_ZCTA5_20) |>
  mutate(AREALAND_PART = as.numeric(AREALAND_PART),
         weight = AREALAND_PART / sum(AREALAND_PART)) |>
  ungroup()

# check that ZCTA area weights add up to 1
zcta_county |> group_by(GEOID_ZCTA5_20) |>
  summarise(total = sum(weight)) |>
  summary()

# B: Voting controls (county level 2024 democrat or republican president, population-weighted to ZCTA)

# read county presidential election results file and converts columns to character types
county_votes <- read_delim("Data/Controls/countypres_2000-2024.tab", delim = "\t",
                          col_types = cols(.default = col_character()))

# check how party names are spelled
count(county_votes, party)

# check voting modes reported in each state, keep TOTAL only
county_votes |>
  filter(year == 2024, office == "US PRESIDENT",
         state_po %in% c("CO", "ME", "MN", "NJ", "NM", "NY", "TX", "VT")) |>
  count(state_po, mode)

# only keeps 2024 presidential election results, not considering mode of voting and adds leading zeros 
# to Colorado identifiers without it (8 -> 08)
county_votes <- county_votes |>
  filter(year == 2024, office == "US PRESIDENT", mode == "TOTAL",
       state_po %in% c("CO", "ME", "MN", "NJ", "NM", "NY", "TX", "VT")) |>
  mutate(county_fips = str_pad(county_fips, 5, pad = "0"), 
         candidatevotes = as.numeric(candidatevotes))

# sum votes by county and party
county_votes <- county_votes |> 
  group_by(county_fips, party) |>
  summarise(votes = sum(candidatevotes)) |>
  ungroup()

# compute two-party share
county_votes <- county_votes |>
  pivot_wider(names_from = party,
    values_from = votes) |>
    mutate(dem_share = DEMOCRAT / (DEMOCRAT + REPUBLICAN))

# check that every county in the 8 states is included (551 counties)
nrow(county_votes)

# check that the two-party share is between 0 and 1 with no NAs
summary(county_votes$dem_share)

# weight the vote shares by population to ZCTA
zcta_votes_pop <- zcta_pop |>
  inner_join(county_votes, by = c("county" = "county_fips")) |>
  group_by(zcta) |>
  summarise(dem_share_pop = sum(weight * dem_share) / sum(weight))

# weight the vote shares by land area to ZCTA
zcta_votes_area <- zcta_county |>
  inner_join(county_votes, by = c("GEOID_COUNTY_20" = "county_fips")) |>
  group_by(GEOID_ZCTA5_20) |>
  summarise(dem_share_area = sum(weight * dem_share) / sum(weight))

# combine the two voting share results
zcta_votes <- zcta_votes_pop |>
  left_join(zcta_votes_area, by = c("zcta" = "GEOID_ZCTA5_20"))

# compare voting share results by population and land area
summary(zcta_votes)
cor(zcta_votes$dem_share_pop, zcta_votes$dem_share_area, use = "complete.obs")

# Results are robust to area vs population weighting (correlation = 0.997). Neither column has any NAs.

# C: ACS demographics (ZCTA level)

# load the Census API key from the git-ignored .Renviron file
readRenviron(".Renviron")

# download ACS 2020-2024 5-year estimates by ZCTA; ZCTA data comes for the whole country
acs_dest <- "Data/Controls/acs5_2024_zcta_raw.csv"
if (!file.exists(acs_dest)) {
  tidycensus::get_acs(geography = "zcta", year = 2024, survey = "acs5", output = "wide",
                      variables = c(pop         = "B01003_001", # total population
                                    median_age  = "B01002_001", # median age
                                    med_hh_inc  = "B19013_001", # median household income
                                    occ_units   = "B25003_001", # occupied housing units
                                    owner_occ   = "B25003_002", # owner-occupied
                                    workers     = "B08301_001", # workers 16+
                                    drove_alone = "B08301_003", # drove alone to work
                                    wfh         = "B08301_021", # worked from home
                                    households  = "B08201_001", # households
                                    hh_no_car   = "B08201_002", # households with no vehicle
                                    hh_total    = "B19001_001", # households (by income bracket)
                                    hh_200k     = "B19001_017")) |> # households earning $200k+
    write_csv(acs_dest)
}

# read the ACS demographic information file
acs_data <- read_csv(acs_dest, col_types = cols("GEOID" = col_character()))

# rename acs columns for readability and compute the share of households earning $200k+ (the top
# income bracket, closest to the credit's $150k / $300k income caps)
acs_data <- acs_data |>
  mutate(zcta = GEOID, pop = popE, med_hh_inc = med_hh_incE,
         share_200k = if_else(hh_totalE > 0, hh_200kE / hh_totalE, NA)) |>
         select(zcta, pop, med_hh_inc, share_200k)

# check that shares are between 0 and 1 (note that max and min income are census set limits, not real values)
summary(acs_data)

# D: Charging stations (ZIP level, summed to ZCTA)

# pull charging location data for all 8 states, note that the pull is always for the most recent date
# (which may change by the time you see this); most recent download date is 2026-12-09 currently
url <- paste0("https://developer.nlr.gov/api/alt-fuel-stations/v1.csv",
              "?api_key=", Sys.getenv("NREL_API_KEY"),
              "&fuel_type=ELEC&state=CO,ME,MN,NJ,NM,NY,TX,VT",
              "&status=all&access=all&limit=all")
dest <- "Data/Controls/afdc_ev_stations_2026-12-09.csv"

# download the charging data file if it doesn't already exist, hiding API key from output
if (!file.exists(dest)) download.file(url, dest, quiet = TRUE)

# read the charging station location file
charger_data <- read_csv("Data/Controls/afdc_ev_stations_2026-12-09.csv",
                         col_types = cols(.default = col_character()))

# filter to keep only EVs (fuel type code), the 8 states with original registration data, assign
# charger opening date as a date object, count ports per station, keep only public chargers (only
# non-public charging stations in the data are usually workplace provided, not homeowner ports
# which are not available in this data)
charger_data <- charger_data |>
 filter(`Fuel Type Code` == "ELEC",
        State %in% c("CO", "ME", "MN", "NJ", "NM", "NY", "TX", "VT"),
       `Status Code` %in% c("E", "T"),
        `Access Code` == "public",
        as.Date(`Open Date`) < as.Date("2025-09-30")) |>
        select(ZIP, State, `Open Date`, `EV Level2 EVSE Num`, `EV DC Fast Count`) |>
  mutate(ports = coalesce(as.numeric(`EV Level2 EVSE Num`), 0) +
                 coalesce(as.numeric(`EV DC Fast Count`), 0))

# check station counts per state
count(charger_data, State)

# sum ports by zip code, then map to ZCTA and sum again
charger_zcta <- charger_data |>
  group_by(ZIP) |>
  summarise(ports = sum(ports)) |>
  ungroup() |>
  left_join(zip_zcta_cross, by = c("ZIP" = "ZIP_CODE")) |>
  group_by(ZCTA) |>
  summarise(ports = sum(ports)) |>
  ungroup()

# count the number of public ports with no ZIP or ZCTA (~0.6% in my case so negligible)
filter(charger_zcta, is.na(ZCTA))

# check that the total ports count is equal after mapping ZIP to ZCTA (TRUE means they are equal)
sum(charger_data$ports) == sum(charger_zcta$ports)

# E: Join all controls by ZCTA and save

# add each ZCTA's main county (where most of its population falls) for reference
zcta_main_county <- zcta_pop |>
  group_by(zcta) |>
  slice_max(afact, n = 1, with_ties = FALSE) |>
  ungroup() |>
  select(zcta, county_fips = county)

# store all controls by ZCTA in the same dataframe
zcta_controls <- acs_data |>
  left_join(zcta_votes, by = "zcta") |>
  left_join(charger_zcta, by = c("zcta" = "ZCTA")) |>
  mutate(ports = coalesce(ports, 0),
         ports_per_1k = if_else(pop > 0, ports / pop * 1000, NA)) |>
  filter(zcta %in% zcta_pop$zcta) |>
  left_join(zcta_main_county, by = "zcta")

# check that there are no duplicate ZCTAs and summarize the data
count(zcta_controls, zcta) |> filter(n > 1)
summary(zcta_controls)

# save the joined controls data to folder
write_csv(zcta_controls, "Data/Controls/zcta_controls.csv")