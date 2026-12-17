# ==============================================================================
# Title:    Build State Panel
# Author:   Timeo Coletta
# Created:  2026-11-14 Last updated: 2026-12-12
#
# Purpose:  This script builds the panel used for econometric analysis. It stacks the ZIP-level
#           EV registration totals for the 5 analysis states, maps ZIP codes to ZCTAs so they line
#           up with the controls, and fills in months with 0 registrations. It then joins the controls
#           built in 'Build Controls.R', sorts ZCTAs into groups for comparing effects, and flags each
#           month's policy period.
#
# Inputs:   Data/Merged Data/
#           - <STATE>_zip_month_totals.csv  (ZIP x month EV registration totals from
#                                           'Build Merged States.R'; CO, MN, NM, NY, TX)
#           Data/Controls/
#           - zip_to_zcta.csv               (ZIP -> ZCTA lookup from 'Build Controls.R')
#           - zcta_controls.csv             (one row per ZCTA with all controls)
#
# Outputs:  Data/Merged Data/
#           - zcta_month_panel.csv          (State x ZCTA x month EV registrations with
#                                           controls, groups, and policy periods;
#                                           Jan 2024 - June 2026)
#
# Notes:    - Analysis uses CO, MN, NM, NY, TX; ME/NJ/VT aren't used (NJ/VT data is zip-code level,
#             but not monthly, and ME data runs only until March 2026)
#           - CO uses day-adjusted registrations (see 'Build Merged States.R', section C)
#           - Months with no registrations are filled in as 0, since leaving them out would make
#             the drop after the policy look smaller than it was
#           - Periods: pre (Jan 2024 - June 2025), pull-forward (July - Sept 2025),
#             transition (Oct 2025), post (Nov 2025 - June 2026)
#           - Income, share of households earning $200k+, and vote share
#             (population- and area-weighted) are split into population-weighted terciles; chargers are
#             split into no public ports / low / high, since over half of ZCTAs have none.
#
# Requires: tidyverse
# ==============================================================================

# load packages
library(tidyverse)

# A: Load the original registration totals files by state and stack them; convert ZIP to ZCTA

# load the 5 state total original registrations files and stack them into one
panel_raw <- c("CO", "MN", "NM", "NY", "TX") |>
  set_names() |>
  map(function(s) read_csv(paste0("Data/Merged Data/", s, "_zip_month_totals.csv"),
                    col_types = cols(`ZIP Code` = col_character()))) |>
  list_rbind(names_to = "state") |>
  mutate(regs = if_else(state == "CO", `EV Registrations Adjusted`, `EV Original Registrations`)) |>
  select(state, zip = `ZIP Code`, month, regs) |>
  mutate(regs = coalesce(regs, 0))

# check that all 5 states are still present and that no NA values are left after mutating;
count(panel_raw, state)
sum(is.na(panel_raw$regs))

# check how many registrations leave compared to the total for dropping unknown ZIP codes
panel_raw |> filter(is.na(zip) | zip == "Out of State or Unknown") |> summarise(sum(regs))
sum(panel_raw$regs)

# drop unknown/out-of-state ZIP codes; note that about 1.7% of registrations drop out over entire period
panel <- panel_raw |>
  filter(!is.na(zip), zip != "Out of State or Unknown")

# B: Match original registrations by ZIP code to ZCTA for comparison with controls

# read the ZIP to ZCTA equivalent file
zip_zcta <- read_csv("Data/Controls/zip_to_zcta.csv",
                    col_types = cols(.default = col_character()),
                    col_select = c(ZIP_CODE, ZCTA))

# join both dataframes matched by ZIP
panel <- panel |>
  left_join(zip_zcta, by = c("zip" = "ZIP_CODE"))

# check what share of registrations has no ZCTA to compare it to total (166 reg / 1.2 million have no ZCTA)
panel |> filter(is.na(ZCTA)) |>
  summarise(sum(regs))
sum(panel$regs)

# aggregate original registrations by ZCTA
panel <- panel |>
  filter(!is.na(ZCTA)) |>
  group_by(state, zcta = ZCTA, month) |>
  summarise(regs = sum(regs)) |>
  ungroup()

# filter for dates of analysis and fill in 0; nesting avoids creating ZCTAs from one state in another
panel <- panel |>
  filter(month >= as.Date("2024-01-01"), month <= as.Date("2026-06-01")) |>
  complete(nesting(state, zcta), month, fill = list(regs = 0))

# check number of months in panel is present for every state and ZCTA, and share of ZCTA-months with
# 0 registrations
length(unique(panel$month))
nrow(panel) == n_distinct(paste(panel$state, panel$zcta)) * 30
mean(panel$regs == 0)

# C: Build groups on controls table and join with panel of original registration totals

# read the controls file and keep only panel ZCTAs
zcta_controls <- read_csv("Data/Controls/zcta_controls.csv",
                    col_types = cols(zcta = col_character(),
                                     county_fips = col_character()))

# create function that forms population terciles for controls
pop_ntile <- function(x, pop, n) {
  ord <- order(x)
  cum <- cumsum(pop[ord]) / sum(pop[!is.na(x)])
  grp <- rep(NA_integer_, length(x))
  grp[ord] <- pmin(ceiling(cum * n), n)
  grp[is.na(x)] <- NA
  grp
}

# keep only ZCTAs in states of interest and create terciles based on population for each control
# sort ports into groups differently because of the high quantity of ZCTAs with 0 ports
controls <- zcta_controls |>
  filter(zcta %in% panel$zcta) |>
  mutate(inc_group  = pop_ntile(med_hh_inc, pop, 3),
       hi_group = pop_ntile(share_200k, pop, 3),
       vote_group = pop_ntile(dem_share_pop, pop, 3),
       vote_area_group = pop_ntile(dem_share_area, pop, 3),
       port_half  = pop_ntile(if_else(ports > 0, ports_per_1k, NA), pop, 2),
       port_group = case_when(is.na(ports_per_1k) ~ NA,
                       ports == 0 ~ "none",
                       port_half == 1 ~ "low",
                       TRUE ~ "high"))

# join the controls onto the panel
panel <- panel |>
  left_join(controls, by = "zcta")

# check that each group variable has roughly one third of the population (or half for ports) and how
# many rows didn't match a ZCTA in controls; 22 ZCTAs (488 registrations) don't have controls and are
# excluded from group comparisons (e.g. ZCTAs that go across state lines)
controls |> group_by(inc_group) |> summarise(pop = sum(pop))
controls |> group_by(vote_group) |> summarise(pop = sum(pop))
controls |> group_by(port_group) |> summarise(pop = sum(pop))
controls |> group_by(hi_group) |> summarise(pop = sum(pop))
controls |> group_by(vote_area_group) |> summarise(pop = sum(pop))
sum(is.na(panel$pop))

# D: Add EV tax credit cut policy periods to the panel 

# build pre, pullforward, transition, and post policy period labels in the panel and order months
# numerically to model the time trend (keep month position within a year for seasonal trends)
panel <- panel |> 
  mutate(period = case_when(month < as.Date("2025-07-01") ~ "pre",
                          month < as.Date("2025-10-01") ~ "pullforward",
                          month == as.Date("2025-10-01") ~ "transition",
                          TRUE                           ~ "post"),
                          time = as.numeric(factor(month)),
                          month_of_year = month(month))

# check that the periods were properly attributed to ZCTA-month pairs (8, 18, 3, 1)
count(panel, period) |> mutate(months = n / n_distinct(panel$zcta))

# save the joined panel data to folder
write_csv(panel, "Data/Merged Data/zcta_month_panel.csv")