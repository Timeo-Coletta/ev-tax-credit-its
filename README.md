# The End of the Federal EV Tax Credit and EV Registrations

Welcome! This repository is my attempt to answer: What effect did the removal of the federal EV tax credit (September 30, 2025) have on EV sales? I model the policy removal's effect using an interrupted time series with ZIP-level vehicle registration data (as a proxy for sales) from Texas, New York, Colorado, New Mexico, and Minnesota. The analysis runs from January 2024 to June 2026. Write-up: [`Final-Write-up.pdf`](Final-Write-up.pdf)

**Dashboard:**
[EV Tax Credit Repeal Dashboard](https://timeo-coletta-federal-ev-tax-credit-dashboard.share.connect.posit.cloud/)

## Key findings
- EV registrations dropped 54% below their expected level under a "no removal" counterfactual in November 2025, and were still about 20% below it in June 2026
- Recovery in registrations was only partial at around 8% faster monthly growth than the pre-policy trend up to June 2026
- Differences in the drop across income, vote share, and charger groups were not statistically significant

## Repository structure

| Folder | Contents |
|---|---|
| `Model Build/` | Analysis pipeline (4 scripts, run in order) |
| `Data/` | Controls and merged data; see [`Data/README.md`](Data/README.md) |
| `Output/` | Figures and tables produced by `Build Model.R` |

## Reproducing the analysis

### Requirements
- R version: 4.4.2
- Packages: tidyverse, fixest, tidycensus, readxl, scales
- Free API keys: Store your own `CENSUS_API_KEY` and `NREL_API_KEY` in `.Renviron` (not tracked by git)

### Run order
All scripts run from the project root, see their headers for descriptions.
1. `Model Build/Build Merged States.R` (only if using new data)
2. `Model Build/Build Controls.R`
3. `Model Build/Build State Panel.R`
4. `Model Build/Build Model.R`

### Data
Raw exports not included because of file size. See `Data/README.md`

## Author
Timeo Coletta, Pomona College, DS capstone, Fall 2026; advisors: Professor Michelle Zemel and Professor Johanna Hardin

## License
- Code: MIT (see `LICENSE`)
- Data derived from Atlas EV Hub (`Data/Merged Data/`): [Open Database License (ODbL)](https://opendatacommons.org/licenses/odbl/1-0/). Figures use data from Atlas EV Hub.

## AI acknowledgement

I used coding assistance from Claude Code (Anthropic) for debugging, checking syntax, formatting, and data export scripts. Instructions in a `.md` file to "Act only as a tutor: explain concepts, user writes code, point to built-in functions only if user describes what they need accurately. User values understanding/ownership over speed."