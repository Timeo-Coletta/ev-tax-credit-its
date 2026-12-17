# ==============================================================================
# Title:    Build Model
# Author:   Timeo Coletta
# Created:  2026-11-28 Last updated: 2026-12-17
#
# Purpose:  This script estimates the effect of the federal EV tax credit ending (Sept 30, 2025)
#           on EV registrations using an interrupted time series. It compares registrations after
#           the cutoff to where the pre-policy trend would have been, then checks whether the
#           drop was larger or smaller across ZCTA groups (income, voting share, and public
#           charger access), and runs robustness checks.
#
# Inputs:   Data/Merged Data/
#           - zcta_month_panel.csv          (State x ZCTA x month EV registrations with controls,
#                                           groups, and policy periods from 'Build State Panel.R')
#           - NY_zip_month_totals.csv       (NY EV and total new registrations, for the non-EV
#                                           placebo outcome)
#
# Outputs:  Output/Figures/
#           - state_monthly.png             (raw monthly registrations by state, log scale)
#           - counterfactual.png            (5-state total: actual, model, expected without policy)
#           - state_model.png               (same model by state, indexed to 2024 average = 100)
#           - ny_placebo.png                (NY EVs vs. non-EVs, indexed to pre-policy average = 100)
#           Output/Tables/
#           - main_its.csv                  (full main model results with % changes and 95% CIs)
#           - counterfactual.csv            (5-state monthly totals: actual, fitted, expected; dashboard)
#           - inc_its.csv, vote_its.csv, port_its.csv (full group model results, same format)
#           - main_results.csv, main_r2.txt (main results in % terms and the adjusted R^2)
#           - group_results.csv             (group comparison results)
#           - robustness.csv                (immediate drop and recovery across robustness checks)
#           - robustness_groups.csv         (group differences across income / vote share measures)
#           - summary_states.csv            (avg monthly registrations by state and period, ZCTAs)
#           - summary_controls.csv          (mean / SD / min / median / max of income, vote share, ports)
#           - summary_panel.csv             (N, mean, SD, min, median, max of state x month registrations)
#           - models.rds                    (named list of fitted models, for modelsummary tables)
#
# Notes:    - Main model: OLS on log registrations summed to state x month, with a time trend,
#             pull-forward (July - Sept 2025), transition (Oct 2025), post (Nov 2025 - June 2026),
#             post trend, month-of-year (seasonality), and state fixed effects
#           - Group comparisons: same model on state x group x month totals with post x group
#             interactions (e.g income thirds)
#           - Standard errors allow for errors correlated over time
#           - Robustness checks: quarter instead of month effects, curved (time squared) trend,
#             NY non-EV registrations as a placebo outcome (no credit so no drop expected), and
#             income measured as the share of households earning $200k+, and vote share
#             terciles built from the land area-weighted (instead of population-weighted) share
#
# Requires: tidyverse, fixest, scales
# ==============================================================================

# load packages
library(tidyverse)
library(fixest)
library(scales)

# A: Load the panel and sum to state x month

# read the panel file and keep only panel ZCTAs
zcta_panel <- read_csv("Data/Merged Data/zcta_month_panel.csv",
                    col_types = cols(zcta = col_character(),
                                     county_fips = col_character()))

# sum original registrations to state and month
state_month <- zcta_panel |>
  group_by(state, month, time, month_of_year, period) |>
  summarise(regs = sum(regs)) |>
  ungroup() |>
  mutate(pullforward = as.numeric(period == "pullforward"),
       transition = as.numeric(period == "transition"),
       post = as.numeric(period == "post"),
       post_time = if_else(post == 1, time - 23, 0))

# check that all state-month rows were kept
nrow(state_month)

# count the number of state-month observations by policy period
count(state_month, period)

# B: Plot raw monthly registrations by state

# plot raw data for reference, styled like the counterfactual plot (shaded policy periods);
# log10 axis so that small and large states are comparable (equal distances = equal % changes)
raw_top <- max(state_month$regs)

ggplot(state_month, aes(x = month, y = regs, color = state)) +
  annotate("rect", xmin = as.Date("2025-06-15"), xmax = as.Date("2025-09-15"),
           ymin = 0, ymax = Inf, fill = "#F4A259", alpha = 0.18) +
  annotate("rect", xmin = as.Date("2025-09-15"), xmax = as.Date("2026-06-15"),
           ymin = 0, ymax = Inf, fill = "#4C8BF5", alpha = 0.10) +
  geom_line(linewidth = 1.1) +
  annotate("text", x = as.Date(c("2024-09-15", "2025-08-01", "2026-02-01")), y = raw_top * 1.9,
           label = c("Pre-policy", "Rush", "Post-credit"),
           color = c("grey20", "#C0651A", "#2F6BD6"), fontface = "bold", size = 4.5) +
  annotate("text", x = as.Date(c("2025-08-01", "2026-02-01")), y = raw_top * 1.45,
           label = c("Bill signed Jul 4", "Credit ended Sep 30"),
           color = c("#C0651A", "#2F6BD6"), size = 3.3) +
  scale_color_manual(values = c(CO = "#C0392B", MN = "#2E8B57", NM = "#8E44AD",
                                NY = "#1F4E79", TX = "#7F6000")) +
  scale_y_log10(labels = comma, expand = expansion(mult = c(0.03, 0.06))) +
  scale_x_date(breaks = as.Date(c("2024-01-01", "2025-01-01", "2025-07-01", 
                                "2025-09-01", "2026-01-01", "2026-06-01")),
                date_labels = "%b\n%Y") +
  labs(x = NULL, y = NULL, color = NULL,
       caption = "Log scale: labels are real counts, equal distances = equal % changes.") +
  theme_minimal(base_size = 13) +
  theme(plot.title = element_text(size = 20, face = "bold", color = "grey10"),
        text = element_text(color = "grey10"),
        axis.text = element_text(color = "grey20"),
        plot.caption = element_text(color = "grey25", hjust = 0),
        legend.position = "bottom")

# save plot to folder
ggsave("Output/Figures/state_monthly.png", width = 10, height = 6, bg = "white")

# C: Main ITS model

# interrupted time series predicts the log of each state's monthly EV registrations using state
# fixed effects, time of the year (seasonality), time, the pullforward window, the transition 
# window, the post policy window, and months since the drop (recovery trend)
its <- feols(log(regs) ~ time + pullforward + transition + post + post_time |
               state + month_of_year,
             data = state_month, panel.id = ~state + time, vcov = "NW")
summary(its)

# check percent changes
(exp(coef(its)) - 1) * 100

# report regression coefficients and convert to percentage terms
its_table <- coeftable(its) |>
  as.data.frame() |>
  rownames_to_column("term") |>
  mutate(pct_change = (exp(Estimate) - 1) * 100,
         pct_low    = (exp(Estimate - 1.96 * `Std. Error`) - 1) * 100,
         pct_high   = (exp(Estimate + 1.96 * `Std. Error`) - 1) * 100)
write_csv(its_table, "Output/Tables/main_its.csv")

# report results only in percentage terms, with the adjusted R^2 saved separately
main_results <- its_table |>
  filter(term %in% c("pullforward", "post", "post_time")) |>
  mutate(Effect = case_when(term == "pullforward" ~ "Pre-deadline rush (Jul-Sep 2025)",
                            term == "post"        ~ "Immediate drop (Nov 2025)",
                            term == "post_time"   ~ "Monthly recovery after drop"),
         `Change vs trend` = sprintf("%+.0f%%", pct_change)) |>
  select(Effect, `Change vs trend`)

main_r2 <- sprintf("Adjusted R²: %.2f", r2(its, "ar2"))

write_csv(main_results, "Output/Tables/main_results.csv")
writeLines(main_r2, "Output/Tables/main_r2.txt")

# store fitted values with the policy impact
state_month <- state_month |>
  mutate(fitted = exp(predict(its)))

# counterfactual, the same model with no policy
cf_data <- state_month |>
  mutate(pullforward = 0, transition = 0, post = 0, post_time = 0)
state_month <- state_month |>
  mutate(counterfactual = exp(predict(its, newdata = cf_data)))

# make a monthly total for all states for plotting
cf_plot_data <- state_month |>
  group_by(month) |>
  summarise(actual = sum(regs), fitted = sum(fitted),
            counterfactual = sum(counterfactual)) |>
  ungroup()

# save the monthly totals for the Shiny dashboard
write_csv(cf_plot_data, "Output/Tables/counterfactual.csv")

# build counterfactual plot with actual data, solid line as model fit, dashed
# line as estimated effect
label_y <- max(cf_plot_data$actual, cf_plot_data$fitted, cf_plot_data$counterfactual) * 1.07

ggplot(cf_plot_data, aes(x = month)) +
  annotate("rect", xmin = as.Date("2025-06-15"), xmax = as.Date("2025-09-15"),
           ymin = -Inf, ymax = Inf, fill = "#F4A259", alpha = 0.18) +
  annotate("rect", xmin = as.Date("2025-09-15"), xmax = as.Date("2026-06-15"),
           ymin = -Inf, ymax = Inf, fill = "#4C8BF5", alpha = 0.10) +
  geom_point(aes(y = actual), color = "grey25") +
  geom_line(aes(y = fitted, linetype = "Model (with policy)"), color = "grey10") +
  geom_line(aes(y = counterfactual, linetype = "Expected without policy"), color = "grey10") +
  annotate("text", x = as.Date(c("2024-09-15", "2025-08-01", "2026-02-01")), y = label_y,
           label = c("Pre-policy", "Rush", "Post-credit"),
           color = c("grey20", "#C0651A", "#2F6BD6"), fontface = "bold", size = 4.5) +
  annotate("text", x = as.Date(c("2025-06-15", "2025-09-15")), y = -Inf,
           label = c("Bill signed\n(Jul 4)", "Credit ends\n(Sep 30)"),
           vjust = -0.4, lineheight = 0.9, color = "grey20", size = 3.5) +
  scale_linetype_manual(values = c("Model (with policy)" = "solid",
                                   "Expected without policy" = "dashed")) +
  # start the y-axis at 0 (no padding below 0), keep headroom above for the period labels
  scale_y_continuous(labels = comma, limits = c(0, NA), expand = expansion(mult = c(0, 0.10))) +
  # month labels at the start and end of the rush and the end of post-credit, plus year markers
  scale_x_date(breaks = as.Date(c("2024-01-01", "2025-01-01", "2025-07-01",
                                  "2025-09-01", "2026-01-01", "2026-06-01")),
               date_labels = "%b\n%Y") +
  labs(x = NULL, y = NULL, linetype = NULL,
       caption = paste("Points = actual registrations. Expected line assumes the pre-policy trend and",
                       "seasonal pattern would have continued without the policy change.")) +
  theme_minimal(base_size = 13) +
  theme(plot.title      = element_text(size = 20, face = "bold", color = "grey10"),
        text            = element_text(color = "grey10"),
        axis.text       = element_text(color = "grey20"),
        plot.caption    = element_text(color = "grey25", hjust = 0),
        legend.position = "bottom")

# save plot to folder
ggsave("Output/Figures/counterfactual.png", width = 10, height = 6, bg = "white")

# same model shown state by state: actual, fitted, and expected without policy, each indexed to the
# state's own 2024 average (= 100) so every state is on the same scale without a log axis
state_index <- state_month |>
  group_by(state) |>
  mutate(base = mean(regs[year(month) == 2024]),
         across(c(regs, fitted, counterfactual), \(x) x / base * 100)) |>
  ungroup()

ggplot(state_index, aes(x = month)) +
  annotate("rect", xmin = as.Date("2025-06-15"), xmax = as.Date("2025-09-15"),
           ymin = -Inf, ymax = Inf, fill = "#F4A259", alpha = 0.18) +
  annotate("rect", xmin = as.Date("2025-09-15"), xmax = as.Date("2026-06-15"),
           ymin = -Inf, ymax = Inf, fill = "#4C8BF5", alpha = 0.10) +
  geom_hline(yintercept = 100, color = "grey60", linewidth = 0.4) +
  geom_point(aes(y = regs), color = "grey25", size = 1.2) +
  geom_line(aes(y = fitted, linetype = "Model (with policy)"), color = "grey10") +
  geom_line(aes(y = counterfactual, linetype = "Expected without policy"), color = "grey10") +
  facet_wrap(~state, nrow = 1) +
  scale_linetype_manual(values = c("Model (with policy)" = "solid",
                                   "Expected without policy" = "dashed")) +
  scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
  labs(x = NULL, y = NULL, linetype = NULL,
       caption = paste("Points = actual registrations. Shaded: pre-deadline rush (Jul-Sep 2025)",
                       "and post-credit period (Oct 2025 on).")) +
  theme_minimal(base_size = 13) +
  theme(plot.title      = element_text(size = 20, face = "bold", color = "grey10"),
        text            = element_text(color = "grey10"),
        strip.text      = element_text(size = 14, face = "bold"),
        axis.text       = element_text(color = "grey20"),
        plot.caption    = element_text(color = "grey25", hjust = 0),
        legend.position = "bottom")

# save plot to folder
ggsave("Output/Figures/state_model.png", width = 12, height = 5, bg = "white")

# D: Group comparisons

# sum group comparisions by income, state, and month
inc_month <- zcta_panel |>
  filter(!is.na(inc_group)) |>
  group_by(state, inc_group, month, time, month_of_year, period) |>
  summarise(regs = sum(regs), .groups = "drop") |>
  mutate(pullforward = as.numeric(period == "pullforward"),
         transition  = as.numeric(period == "transition"),
         post        = as.numeric(period == "post"),
         post_time   = if_else(post == 1, time - 23, 0),
         panel_id = paste(state, inc_group))

# model with interactions
its_inc <- feols(log(regs) ~ time + pullforward + transition + post + post_time +
                   post:factor(inc_group) | state^inc_group + month_of_year,
                 data = inc_month, panel.id = ~panel_id + time,
                 vcov = "NW")

summary(its_inc)

(exp(coef(its_inc)) - 1) * 100

# report regression coefficients and convert to percentage terms
inc_table <- coeftable(its_inc) |>
  as.data.frame() |>
  rownames_to_column("term") |>
  mutate(pct_change = (exp(Estimate) - 1) * 100,
         pct_low    = (exp(Estimate - 1.96 * `Std. Error`) - 1) * 100,
         pct_high   = (exp(Estimate + 1.96 * `Std. Error`) - 1) * 100)
write_csv(inc_table, "Output/Tables/inc_its.csv")

# sum group comparisions by voting (Democratic two-party share terciles), state, and month
vote_month <- zcta_panel |>
  filter(!is.na(vote_group)) |>
  group_by(state, vote_group, month, time, month_of_year, period) |>
  summarise(regs = sum(regs), .groups = "drop") |>
  mutate(pullforward = as.numeric(period == "pullforward"),
         transition  = as.numeric(period == "transition"),
         post        = as.numeric(period == "post"),
         post_time   = if_else(post == 1, time - 23, 0),
         panel_id = paste(state, vote_group))

# check there are no zero-registration group-months (log(0) would break the model)
min(vote_month$regs)

# model with interactions (baseline group 1 = least Democratic third)
its_vote <- feols(log(regs) ~ time + pullforward + transition + post + post_time +
                    post:factor(vote_group) | state^vote_group + month_of_year,
                  data = vote_month, panel.id = ~panel_id + time,
                  vcov = "NW")

summary(its_vote)

(exp(coef(its_vote)) - 1) * 100

# report regression coefficients and convert to percentage terms
vote_table <- coeftable(its_vote) |>
  as.data.frame() |>
  rownames_to_column("term") |>
  mutate(pct_change = (exp(Estimate) - 1) * 100,
         pct_low    = (exp(Estimate - 1.96 * `Std. Error`) - 1) * 100,
         pct_high   = (exp(Estimate + 1.96 * `Std. Error`) - 1) * 100)
write_csv(vote_table, "Output/Tables/vote_its.csv")

# sum group comparisions by public charger access (no public ports / low / high per 1,000 people),
# state, and month; set the order so the baseline group is ZCTAs with no public ports
port_month <- zcta_panel |>
  filter(!is.na(port_group)) |>
  mutate(port_group = factor(port_group, levels = c("none", "low", "high"))) |>
  group_by(state, port_group, month, time, month_of_year, period) |>
  summarise(regs = sum(regs), .groups = "drop") |>
  mutate(pullforward = as.numeric(period == "pullforward"),
         transition  = as.numeric(period == "transition"),
         post        = as.numeric(period == "post"),
         post_time   = if_else(post == 1, time - 23, 0),
         panel_id = paste(state, port_group))

# check there are no zero-registration group-months (log(0) would break the model)
min(port_month$regs)

# model with interactions (baseline group = ZCTAs with no public ports)
its_port <- feols(log(regs) ~ time + pullforward + transition + post + post_time +
                    post:port_group | state^port_group + month_of_year,
                  data = port_month, panel.id = ~panel_id + time,
                  vcov = "NW")

summary(its_port)

(exp(coef(its_port)) - 1) * 100

# report regression coefficients and convert to percentage terms
port_table <- coeftable(its_port) |>
  as.data.frame() |>
  rownames_to_column("term") |>
  mutate(pct_change = (exp(Estimate) - 1) * 100,
         pct_low    = (exp(Estimate - 1.96 * `Std. Error`) - 1) * 100,
         pct_high   = (exp(Estimate + 1.96 * `Std. Error`) - 1) * 100)
write_csv(port_table, "Output/Tables/port_its.csv")

# results table for group comparisons: one row per group, showing how much bigger (-) or smaller (+)
# its drop was than the baseline group's, as a % difference (exp(coef) - 1), with a significance marker
group_terms <- function(model, grouping) {
  coeftable(model) |>
    as.data.frame() |>
    rownames_to_column("term") |>
    filter(str_detect(term, "^post:")) |>
    mutate(Grouping = grouping)
}

group_table <- bind_rows(group_terms(its_inc, "Income"),
                         group_terms(its_vote, "Vote share"),
                         group_terms(its_port, "Public chargers")) |>
  mutate(Group = case_when(term == "post:factor(inc_group)2"  ~ "Middle third (vs lowest)",
                           term == "post:factor(inc_group)3"  ~ "Highest third (vs lowest)",
                           term == "post:factor(vote_group)2" ~ "Middle third (vs most Republican)",
                           term == "post:factor(vote_group)3" ~ "Most Democratic third (vs most Republican)",
                           term == "post:port_grouplow"       ~ "Low access (vs none)",
                           term == "post:port_grouphigh"      ~ "High access (vs none)"),
         stars = case_when(`Pr(>|t|)` < 0.01 ~ "***",
                           `Pr(>|t|)` < 0.05 ~ "**",
                           `Pr(>|t|)` < 0.10 ~ "*",
                           TRUE ~ ""),
         `Difference in drop` = paste0(sprintf("%+.0f%%", (exp(Estimate) - 1) * 100), stars)) |>
  select(Grouping, Group, `Difference in drop`)

write_csv(group_table, "Output/Tables/group_results.csv")

# E: Robustness checks

# run a placebo test on gas cars in NY to see if a similar drop in registrations is visible

# read NY file
ny_placebo_data <- read_csv("Data/Merged Data/NY_zip_month_totals.csv",
                    col_types = cols(`ZIP Code` = col_character()))

# sum registrations by EV and gas cars, add controls
ny_placebo_data <- ny_placebo_data |>
  group_by(month) |>
  summarise(total = sum(`Total New Registrations`, na.rm = TRUE),
            ev = sum(`EV Original Registrations`, na.rm = TRUE)) |>
  ungroup() |>
  mutate(non_ev = total - ev) |>
  filter(month >= as.Date("2024-01-01") & month <= as.Date("2026-06-01")) |>
  arrange(month) |>
  mutate(time = row_number(), month_of_year = month(month),
         pullforward = as.numeric(month >= as.Date("2025-07-01") & month <= as.Date("2025-09-01")),
         transition = as.numeric(month == as.Date("2025-10-01")),
         post = as.numeric(month >= as.Date("2025-11-01")),
         post_time = if_else(post == 1, time - 23, 0),
         state = "NY")

# check that there are 30 months and that Nov 2025 is time 23 with post_time 0
nrow(ny_placebo_data)
filter(ny_placebo_data, month == as.Date("2025-11-01"))

# main model on NY (single state, month-of-year effects), first on gas and other
# non-EV cars (no credit, so post should be about 0), then on EVs for comparison
ny_gas <- feols(log(non_ev) ~ time + pullforward + transition + post + post_time | month_of_year,
                data = ny_placebo_data, panel.id = ~state + time, vcov = "NW")
ny_ev  <- feols(log(ev) ~ time + pullforward + transition + post + post_time | month_of_year,
                data = ny_placebo_data, panel.id = ~state + time, vcov = "NW")

summary(ny_gas)
summary(ny_ev)

# check percent changes
(exp(coef(ny_gas)) - 1) * 100
(exp(coef(ny_ev)) - 1) * 100

# edit data for plot by indexing each series to its own pre-policy average (= 100)
ny_plot_data <- ny_placebo_data |>
  pivot_longer(c(ev, non_ev), names_to = "series", values_to = "regs") |>
  group_by(series) |>
  mutate(index = regs / mean(regs[month < as.Date("2025-07-01")]) * 100) |>
  ungroup()

# check that each series averages 100 before the policy
ny_plot_data |>
  filter(month < as.Date("2025-07-01")) |>
  group_by(series) |>
  summarise(mean(index))

# plot NY EVs vs. gas and other cars on the same index, styled like the counterfactual plot
ggplot(ny_plot_data, aes(x = month, y = index, color = series)) +
  annotate("rect", xmin = as.Date("2025-06-15"), xmax = as.Date("2025-09-15"),
           ymin = -Inf, ymax = Inf, fill = "#F4A259", alpha = 0.18) +
  annotate("rect", xmin = as.Date("2025-09-15"), xmax = as.Date("2026-06-15"),
           ymin = -Inf, ymax = Inf, fill = "#4C8BF5", alpha = 0.10) +
  geom_hline(yintercept = 100, linetype = "dotted", color = "grey50") +
  geom_line(linewidth = 1.1) +
  annotate("text", x = as.Date(c("2024-09-15", "2025-08-01", "2026-02-01")), y = Inf,
           label = c("Pre-policy", "Rush", "Post-credit"), vjust = 1.5,
           color = c("grey20", "#C0651A", "#2F6BD6"), fontface = "bold", size = 4.5) +
  annotate("text", x = as.Date(c("2025-06-15", "2025-09-15")), y = -Inf,
           label = c("Bill signed\n(Jul 4)", "Credit ends\n(Sep 30)"),
           vjust = -0.4, lineheight = 0.9, color = "grey20", size = 3.5) +
  scale_color_manual(values = c(ev = "#1F4E79", non_ev = "#7F6000"),
                     labels = c(ev = "EVs (incl. plug-in hybrids)",
                                non_ev = "Gas, diesel & regular hybrids")) +
  scale_y_continuous(limits = c(0, NA), expand = expansion(mult = c(0, 0.15))) +
  scale_x_date(breaks = as.Date(c("2024-01-01", "2025-01-01", "2025-07-01",
                                  "2025-09-01", "2026-01-01", "2026-06-01")),
               date_labels = "%b\n%Y") +
  labs(x = NULL, y = NULL, color = NULL,
       caption = paste("Each line is indexed to its own Jan 2024 - Jun 2025 average.")) +
  theme_minimal(base_size = 13) +
  theme(plot.title = element_text(size = 20, face = "bold", color = "grey10"),
        text = element_text(color = "grey10"),
        axis.text = element_text(color = "grey20"),
        plot.caption = element_text(color = "grey25", hjust = 0),
        legend.position = "bottom")

# save plot to folder
ggsave("Output/Figures/ny_placebo.png", width = 10, height = 6, bg = "white")

# alternative measure of income terciles for robustness
# sum group comparisions by share of households with $200k+ income (terciles, the 
# ACS top income bracket, closest to the credit's $150k / $300k caps), state, and month
hi_month <- zcta_panel |>
  filter(!is.na(hi_group)) |>
  group_by(state, hi_group, month, time, month_of_year, period) |>
  summarise(regs = sum(regs), .groups = "drop") |>
  mutate(pullforward = as.numeric(period == "pullforward"),
         transition  = as.numeric(period == "transition"),
         post        = as.numeric(period == "post"),
         post_time   = if_else(post == 1, time - 23, 0),
         panel_id = paste(state, hi_group))

# check there are no zero-registration group-months
min(hi_month$regs)

# model with interactions (baseline group = fewest high-earning households); if the income caps
# matter, group 3 (most high earners, more likely ineligible) should have a smaller drop
its_hi <- feols(log(regs) ~ time + pullforward + transition + post + post_time +
                  post:factor(hi_group) | state^hi_group + month_of_year,
                data = hi_month, panel.id = ~panel_id + time,
                vcov = "NW")
summary(its_hi)

# check percent changes
(exp(coef(its_hi)) - 1) * 100

# alternative vote share measure for robustness: same vote model, but with terciles of the land
# area-weighted county vote share instead of the population-weighted one
vote_area_month <- zcta_panel |>
  filter(!is.na(vote_area_group)) |>
  group_by(state, vote_area_group, month, time, month_of_year, period) |>
  summarise(regs = sum(regs), .groups = "drop") |>
  mutate(pullforward = as.numeric(period == "pullforward"),
         transition  = as.numeric(period == "transition"),
         post        = as.numeric(period == "post"),
         post_time   = if_else(post == 1, time - 23, 0),
         panel_id = paste(state, vote_area_group))

# check there are no zero-registration group-months
min(vote_area_month$regs)

# model with interactions (baseline group = least Democratic third)
its_vote_area <- feols(log(regs) ~ time + pullforward + transition + post + post_time +
                         post:factor(vote_area_group) | state^vote_area_group + month_of_year,
                       data = vote_area_month, panel.id = ~panel_id + time,
                       vcov = "NW")
summary(its_vote_area)

# check percent changes
(exp(coef(its_vote_area)) - 1) * 100

# assume EV growth is not linear to check if straight-line assumption drives the result
its_curve <- feols(log(regs) ~ time + I(time^2) + pullforward + transition + post + post_time |
                     state + month_of_year,
                   data = state_month, panel.id = ~state + time, vcov = "NW")
summary(its_curve)

# check percent changes
(exp(coef(its_curve)) - 1) * 100

# use quarter splits as a check on the original model to make sure that month seasonal effects aren't driving the result
its_quarter <- feols(log(regs) ~ time + pullforward + transition + post + post_time |
                                 state + quarter, data = state_month |> mutate(quarter = quarter(month)),
                                 panel.id = ~state + time, vcov = "NW")
summary(its_quarter)

# check percent changes
(exp(coef(its_quarter)) - 1) * 100

models <- list("Main" = its, "Quarter FE" = its_quarter, "Curved trend" = its_curve,
               "NY EVs" = ny_ev, "NY non-EVs (placebo)" = ny_gas,
               "Income" = its_inc, "Vote share" = its_vote, "Chargers" = its_port,
               "$200k+ share" = its_hi, "Vote share (area)" = its_vote_area)

saveRDS(models, "Output/Tables/models.rds")

# combined robustness table showing the immediate drop (post) and monthly recovery (post_time) as % changes
robust_row <- function(model, label) {
  coeftable(model) |>
    as.data.frame() |>
    rownames_to_column("term") |>
    filter(term %in% c("post", "post_time")) |>
    mutate(stars = case_when(`Pr(>|t|)` < 0.01 ~ "***",
                             `Pr(>|t|)` < 0.05 ~ "**",
                             `Pr(>|t|)` < 0.10 ~ "*",
                             TRUE ~ ""),
           value = paste0(sprintf("%+.0f%%", (exp(Estimate) - 1) * 100), stars),
           Check = label) |>
    select(Check, term, value)
}

# table for robustness checks on main model
robustness_table <- bind_rows(robust_row(its,         "Main model"),
                              robust_row(its_quarter, "Quarter instead of month effects"),
                              robust_row(its_curve,   "Curved trend (time squared)"),
                              robust_row(ny_ev,       "NY only: EVs"),
                              robust_row(ny_gas,      "NY only: gas and other cars (placebo)")) |>
  pivot_wider(names_from = term, values_from = value) |>
  rename(`Immediate drop` = post, `Monthly recovery` = post_time)

write_csv(robustness_table, "Output/Tables/robustness.csv")

# group robustness table, for each way of measuring income and vote share, how the drop
# changed in the middle and top terciles than in the bottom one 
group_row <- function(model, label) {
  coeftable(model) |>
    as.data.frame() |>
    rownames_to_column("term") |>
    filter(str_detect(term, "^post:")) |>
    mutate(stars = case_when(`Pr(>|t|)` < 0.01 ~ "***",
                             `Pr(>|t|)` < 0.05 ~ "**",
                             `Pr(>|t|)` < 0.10 ~ "*",
                             TRUE ~ ""),
           value = paste0(sprintf("%+.0f%%", (exp(Estimate) - 1) * 100), stars),
      
           # the tercile number is the last character of the term name
           tercile = if_else(str_ends(term, "2"), "Middle third", "Top third"),
           Measure = label) |>
    select(Measure, tercile, value)
}

# create table for group variables robustness
group_robustness_table <- bind_rows(
  group_row(its_inc, "Income: median household income (main)"),
  group_row(its_hi, "Income: share of households earning $200k+"),
  group_row(its_vote, "Vote share: population-weighted (main)"),
  group_row(its_vote_area, "Vote share: land area-weighted")) |>
  pivot_wider(names_from = tercile, values_from = value)

write_csv(group_robustness_table, "Output/Tables/robustness_groups.csv")

# F: Summary Statistics

# store summary stats for state variables
state_summary <- state_month |>
  group_by(state, period) |>
  summarise(avg = mean(regs), .groups = "drop") |>
  pivot_wider(names_from = period, values_from = avg)

# join the number of ZCTAs in each state
state_summary <- state_summary |>
  left_join(zcta_panel |> distinct(state, zcta) |> count(state, name = "ZCTAs"), by = "state")

write_csv(state_summary, "Output/Tables/summary_states.csv")

# summary stats for the controls, one row per ZCTA (income, vote share, and ports as rows)
controls_summary <- zcta_panel |>
  distinct(state, zcta, .keep_all = TRUE) |>
  pivot_longer(c(med_hh_inc, dem_share_pop, ports_per_1k), names_to = "Variable") |>
  group_by(Variable) |>
  summarise(Mean = mean(value, na.rm = TRUE), SD = sd(value, na.rm = TRUE),
            Min = min(value, na.rm = TRUE), Median = median(value, na.rm = TRUE),
            Max = max(value, na.rm = TRUE))

write_csv(controls_summary, "Output/Tables/summary_controls.csv")

# summary stats for the outcome, monthly registrations per state
panel_summary <- state_month |>
  summarise(Variable = "Monthly EV registrations (state x month)",
            N = n(), Mean = mean(regs), SD = sd(regs), Min = min(regs),
            Median = median(regs), Max = max(regs))

write_csv(panel_summary, "Output/Tables/summary_panel.csv")