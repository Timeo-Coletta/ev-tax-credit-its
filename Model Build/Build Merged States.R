# ==============================================================================
# Title:    Build Merged States
# Author:   Timeo Coletta
# Created:  2026-11-06 Last updated: 2026-12-12
#
# Purpose:  This script stacks part files, pulled from Atlas EValuate state dashboards using
#           a JS script, with original electric vehicle registration counts by vehicle make
#           and model into one file for each state (8 states total). NY partly comes from
#           raw DMV files. It also builds a merging report to check consistency with 
#           non-filtered original registration counts. This merged raw data is used to
#           build a panel for econometric analysis in the 'Build State Panel.R' script.
#
# Inputs:  Data/Export Data/
#           - <STATE> Raw/ for CO, ME, MN, NJ, NM, NY, TX, VT
#           - <STATE>_zip_month_model_partNNN.csv (model-level exports)
#           - <STATE>_zip_month_originals.csv     (ZIP-level totals, for checks)
#           Exceptions: NY (New Registrations.csv, Vehicle Description.csv,
#           NY_zip_month_dashboard.csv); CO (CO_zip_snapshot_model_partNNN.csv,
#           CO_statewide_by_snapshot.csv)
#
# Outputs:  Data/Merged Data/
#           - <STATE>_zip_month_model.csv (ZIP x month x make/model EV registrations;
#                                          CO, ME, MN, NJ, NM, NY, TX, VT)
#           Exception: CO's file has an extra column, EV Registrations adjusted
#           - <STATE>_zip_month_totals.csv (ZIP x month EV registration totals; input
#                                           for 'Build State Panel.R'. CO's is summed
#                                           from its model file; NY's is its dashboard file)
#           - Merge Report.csv (months/snapshots where model-level totals
#                               differ from ZIP-level or statewide totals)
#
# Notes:    - Analysis uses CO, MN, NM, NY, TX; ME/NJ/VT built for the dashboard only (see D)
#           - NY spliced from raw DMV data (to Oct 2025) and exports (Nov 2025+) (see B)
#           - CO snapshots mapped to months by midpoint and day-adjusted (see C)
#           - Validation results in Merge Report.csv
#
# Requires: tidyverse
# ==============================================================================

# load packages
library(tidyverse)

# A: Create a function to stack Minnesota (MN), New Mexico (NM), Texas (TX), Maine (ME), 
# New Jersey (NJ), and Vermont (VT) part files for registrations by model/make into one per state

stack_state <- function(state, orig_file = paste0(state, "_zip_month_originals.csv")) {

# list part files using standardized naming structure
paths <- list.files(paste0("Data/Export Data/", state, " Raw"),
                    pattern = "zip_month_model_part",
                    full.names = TRUE)

# read the files and stack them into one, setting zip codes as chr to keep leading 0s
zip_month_model <- read_csv(paths, col_types = cols('ZIP Code' = col_character(),
                                                          'export_flag' = col_character()))

# read the count file (not filtered by model/make)
zip_month_originals <- read_csv(paste0("Data/Export Data/", state, " Raw/", orig_file), 
                                   col_types = cols('ZIP Code' = col_character(),
                                   'export_flag' = col_character()))

# for NY, rename the new registrations column to match other state names
if (state == "NY") {
  zip_month_originals <- zip_month_originals |>
    rename('EV Original Registrations' = 'EV New Registrations')
}  
  
# compare counts by month in raw count file to the stacked model/make count file
model_regs <- zip_month_model |> 
             group_by(month) |> 
             summarise(model_regs = sum(`EV Original Registrations`))
orig_regs <- zip_month_originals |> 
             group_by(month) |> 
             summarise(orig_regs = sum(`EV Original Registrations`, na.rm = TRUE))

# check the difference in counts
diff_check <- model_regs |>
  full_join(orig_regs, by = "month") |>
  mutate(diff = model_regs - orig_regs) |>
  filter(is.na(diff) | diff != 0)

# check that all part files were included and inspect results
print(length(paths))
glimpse(zip_month_model)
print(count(zip_month_model, export_flag))  

# remove the export_flag column from the data
zip_month_model <- zip_month_model |>
                   select(-export_flag)
  
# save stacked file as a CSV in the data folder
write_csv(zip_month_model, paste0("Data/Merged Data/", state, "_zip_month_model.csv"))

# save the ZIP-level totals file (input for the analysis panel); NY's keeps its extra
# columns (e.g. Total New Registrations) for the EV share analysis
zip_month_originals <- zip_month_originals |>
                       select(-any_of("export_flag"))
write_csv(zip_month_originals, paste0("Data/Merged Data/", state, "_zip_month_totals.csv"))

# inspect results (last line since function only returns last value)
list(data = zip_month_model, check = diff_check)
}

# map the function to each state
results <- c("MN", "NM", "TX", "ME", "NJ", "VT") |> 
           set_names() |> 
           map(stack_state)

# B: Stack New York (NY) part files for registrations by model/make into one 

# apply stack function to NY
results$NY <- stack_state("NY", orig_file = "NY_zip_month_dashboard.csv")

# read NY new registrations and vehicle descriptions files, keeping only necessary columns
ny_new_regs <- read_csv("Data/Export Data/NY Raw/New Registrations.csv", 
                              col_types = cols('ZIP Code' = col_character(),
                                          RegistrationMonth = col_date(format = "%m/%d/%Y")),
                              col_select = c('Vehicle Count', 'ZIP Code', "RegistrationMonth", 
                                                "Vehicle_Index"))
ny_vehicle_desc <- read_csv("Data/Export Data/NY Raw/Vehicle Description.csv", 
                              col_select = c("Vehicle_Index", "Drivetrain_Type",
                                             "NHTSA_Make_Name", "NHTSA_Model_Name"))

# merge the NY original registration files and sum vehicle count by month x ZIP x make x model
NY_zip_month_model <- ny_new_regs |>
  inner_join(ny_vehicle_desc, by = "Vehicle_Index") |>
  filter(Drivetrain_Type %in% c("BEV", "PHEV")) |>
  rename("month" = "RegistrationMonth","Vehicle Make" = "NHTSA_Make_Name", "Vehicle Model" = "NHTSA_Model_Name" ) |>
  group_by(month, `ZIP Code`, `Vehicle Make`, `Vehicle Model`) |>
  summarise(`EV Original Registrations` = sum(`Vehicle Count`)) |>
  ungroup()

# read the count file (not filtered by model/make)
NY_zip_month_originals <- read_csv("Data/Export Data/NY Raw/NY_zip_month_dashboard.csv",
                                    col_types = cols('ZIP Code' = col_character(),
                                   'export_flag' = col_character()))

# rename column to match other states
NY_zip_month_originals <- NY_zip_month_originals |>
  rename(`EV Original Registrations` = `EV New Registrations`) |>
  select(-export_flag)

# write original counts file
write_csv(NY_zip_month_originals, "Data/Merged Data/NY_zip_month_totals.csv")

# compare counts by month in raw count file to the stacked model/make count file
ny_model_regs <- NY_zip_month_model |> 
             group_by(month) |> 
             summarise(model_regs = sum(`EV Original Registrations`))
ny_orig_regs <- NY_zip_month_originals |> 
             group_by(month) |> 
             summarise(orig_regs = sum(`EV Original Registrations`, na.rm = TRUE))

# check the difference in counts
NY_diff_check <- ny_model_regs |>
  full_join(ny_orig_regs, by = "month") |>
  mutate(diff = model_regs - orig_regs) |>
  filter(is.na(diff) | diff != 0)

# build the combined data from both sources
ny_combined <- bind_rows(
  NY_zip_month_model |>
    filter(month <= as.Date("2025-10-01")),
  results$NY$data |>
    filter(month >= as.Date("2025-11-01")))

# save stacked file as a CSV in the data folder
write_csv(ny_combined, "Data/Merged Data/NY_zip_month_model.csv")

# Note that New York has a different process because the Atlas EValuate dashboard released 
# part of the data by vehicle/make as a condensed file (New Registrations.csv), and I added
# on the contemporary data  (Nov. 2025 - June 2026) by filtering the dashboard with a JS 
# script as I did for the other states. Rebuilt NY model-level data exceed dashboard totals
# by 1–3% per month (2023 - Aug 2025); used only for descriptive make/model views. If you 
# wanted to rebuild this data (or lengthen it), I recommend using the JS script for the whole
# time period instead of pulling the condensed file.

# C: Stack Colorado's part files for registrations by model/make into one.

# store CO part files using standardized naming structure
paths <- list.files('Data/Export Data/CO Raw',
                    pattern = "zip_snapshot_model_part",
                    full.names = TRUE)

# read CO new registrations file, keeping only necessary columns
co_month_model <- read_csv(paths, col_types = cols('ZIP Code' = col_character(),
                                                   "export_flag" = col_character(),
                                                   `Snapshot Date` = col_datetime()),
                                                    col_select = c("make", 'ZIP Code', 'EV Original Registrations', 
                                                                   "model", "County", 'Snapshot Date'))

# rename the column to avoid using backticks and make it into a date type
co_month_model <- co_month_model |>
    mutate(snapshot_date = as.Date(`Snapshot Date`))

# read the statewide count file (not filtered by model/make)
co_statewide <- read_csv("Data/Export Data/CO Raw/CO_statewide_by_snapshot.csv",
                                    col_types = cols(`Snapshot Date` = col_datetime()),
                                    col_select = c('EV Original Registrations', 
                                                   'Snapshot Date'))
  
# rename the column to avoid using backticks and make it into a date type
co_statewide <- co_statewide |>
    mutate(snapshot_date = as.Date(`Snapshot Date`))

# compare counts by month in raw count file to the stacked model/make count file
co_model_regs <- co_month_model |>
  group_by(snapshot_date) |> 
  summarise(model_regs = sum(`EV Original Registrations`))
co_orig_regs <- co_statewide |>
  group_by(snapshot_date) |> 
  summarise(orig_regs = sum(`EV Original Registrations`, na.rm = TRUE))

# check the difference in counts
CO_diff_check <- co_model_regs |>
  full_join(co_orig_regs, by = "snapshot_date") |>
  mutate(diff = model_regs - orig_regs) |>
  filter(is.na(diff) | diff != 0)

# make naming consistent with other checks for the merge report
CO_diff_check <- CO_diff_check |>
  rename(period = snapshot_date)

co_snapshots <- co_month_model |>
  distinct(snapshot_date) |>
  arrange(snapshot_date) |>
  mutate(prev = lag(snapshot_date),
         window_days = as.numeric(snapshot_date - prev),
         midpoint = prev + window_days / 2,
         month = floor_date(midpoint, "month"))

# convert snapshots to the midpoint of the month that it covers, keep only ~1 month long observations
co_month_model <- co_month_model |>
  left_join(co_snapshots, by = "snapshot_date") |>
  filter(window_days <= 45)

# calculate the number of days in each snapshot window per calendar month
co_month_days <- co_snapshots |>
  filter(window_days <= 45) |>
  group_by(month) |>
  summarise(window_days = sum(window_days))

# turns one row per snapshot into one row per calendar month for each ZIP code and model
co_month_model <- co_month_model |>
  group_by(month, `ZIP Code`, County, make, model) |>
  summarise(`EV Original Registrations` = sum(`EV Original Registrations`)) |>
  ungroup()

# adjust CO data for comparability to account for some snapshot windows not being exactly 31 days
adjusted_co <- co_month_model |>
  left_join(co_month_days, by = "month") |>
  mutate(`EV Registrations Adjusted` = `EV Original Registrations` * days_in_month(month) / window_days) |>
  rename('Vehicle Make' = "make", 'Vehicle Model' = "model")

# save stacked file as a CSV in the data folder
write_csv(adjusted_co, paste0("Data/Merged Data/CO_zip_month_model.csv"))

# CO has no ZIP-level totals file, so build one by summing over make/model
co_totals <- adjusted_co |>
  group_by(month, `ZIP Code`, County) |>
  summarise(`EV Original Registrations` = sum(`EV Original Registrations`),
            `EV Registrations Adjusted` = sum(`EV Registrations Adjusted`)) |>
  ungroup()
write_csv(co_totals, "Data/Merged Data/CO_zip_month_totals.csv")

# Data for Colorado is organized by snapshot (usually the 7th of the month), so it requires a 
# different stacking process than the other states. I use the snapshot's midpoint as the "month"
# to allow for comparison between states, and multiply original registrations by the number of
# days in the calendar month divided by days in the snapshot window, with the assumption that 
# purchases are relatively steady over each period. When trying to identify the effect of a
# policy, I recommend treating the month of interest as a "transition month" for this reason
# and because registrations may take a couple weeks after purchase to show up in the DMV's system.

# D: General: Merging the state files and creating a report

# My analysis window (2024 - June 2026) is clean, but Texas has real inconsistencies
# in counts pre-2023, on 2026-09, and 2026-10. Minnesota is only 1 vehicle off in 1 month
# which is negligible (Same for Colorado, 1 off in 4 months). New Mexico is consistent. The
# other 3 states aren't in my analysis because NJ/VT data is zip-code level, but
# not monthly, and ME data runs only until March 2026. The stack function still works on them,
# so feel free to include whichever ones you need in the mapping.
#   
# Run print(results$state_abbreviation$check, n = Inf) to check the details for each state, or
# check the 'Merge Report.csv' file created that lists checks for every state at the end of 
# this script.

# create a dataframe that checks the consistency in counts between model/make files and general count files,
# also adding NY and CO checks since they were obtained seperately from the stack function
merge_report <- bind_rows(
  bind_rows(map(results, "check"), .id = "state") |>
    rename(period = month),
    NY_diff_check |> mutate(state = "NY (raw rebuild)") |>
      rename(period = month),
    CO_diff_check |> mutate(state = "CO"))

# save stacked check file as a CSV in the data folder
write_csv(merge_report, paste0('Data/Merged Data/Merge Report.csv'))