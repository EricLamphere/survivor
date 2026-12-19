# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

## What This Is

A Shiny web application (structured as an R package) for managing a Survivor TV show betting pool. It reads data from Google Sheets and displays standings, winnings, and historical records. Live app: https://ericlamphere.shinyapps.io/survivor/

## Commands

```r
# Run locally (in R console)
survivor::survivor_app()
# OR: Rscript app.R

# Restore dependencies
renv::restore()

# Regenerate documentation (devtools isn't in renv)
library(dplyr); library(ezextras); roxygen2::roxygenise()

# Run tests
library(dplyr); library(ezextras); testthat::test_local(".")

# Reload package during development
pkgload::load_all()
```

**Deployment** is to Posit Connect Cloud (migrated from shinyapps.io), via `deploy/rsconnect_deploy.R`:
- Locally: `Rscript deploy/rsconnect_deploy.R prod` (or `dev`). Logs in with `rsconnect::connectCloudUser()` if needed and builds `GCP_SERVICE_ACCOUNT_KEY_BASE64` from `.secrets/gcp-service-account.json`
- GitHub Actions (manual trigger): `deploy_dev.yml` / `deploy_production.yml` call the reusable `_deploy.yml`, which authenticates with Connect Cloud client credentials (`RSCONNECT_CLIENT_ID` / `RSCONNECT_CLIENT_SECRET` secrets)
- Every deploy syncs `GCP_SERVICE_ACCOUNT_KEY_BASE64` to the content as a Connect Cloud secret (`deployApp(envVars = ...)`). `ADMIN_PASSWORD` is synced too, but only when set in the deploying environment (`.Renviron` locally, the `ADMIN_PASSWORD` repo secret in CI), so a deploy without it never blanks the stored value. `.secrets/`, `.Renviron` and `tests/` are excluded from the bundle by `.rscignore`
- Content ids for each target live in `TARGETS` in the deploy script. Requires rsconnect >= 1.12.0

## Architecture

### Data Flow

1. `app.R` → authenticates with Google Sheets via `gs_auth()`, fetches all data, then calls `survivor_app()`
2. `R/data_init.R` → core data pipeline: fetches 4 Google Sheet tabs, joins and transforms them into `season_picks` and `season_participants` data frames used globally
3. `R/server.R` → reactive bindings that filter/display the global data frames based on sidebar inputs
4. `R/ui.R` → dashboard layout with 4 tabs: Welcome, Standings, Winners Club, Admin

### Key Files

- `R/data_init.R` — Google Sheets auth, data fetching, all scoring/winnings calculation logic
- `R/server.R` — Shiny server (reactive outputs, refresh button handler)
- `R/ui.R` — UI layout (shinydashboard with bslib "darkly" theme)
- `R/seasons.R` — Season utility functions
- `R/winners.R` — Winners Club display logic
- `R/formatters.R` — DT table rendering with conditional formatting
- `R/admin.R` — Admin page Shiny module (password gate via `ADMIN_PASSWORD`, record-eliminations form)
- `R/admin_sheet.R` — pure elimination planner + the only package code that writes to the sheet (`gs_auth_write()`)
- `R/admin_fandom.R` — parses a season's Fandom castaway table into suggested eliminations

### Scoring Logic

- **Winner** = participant whose castaway survived the most days
- **Payment** = `cost_per_day * (max_castaway_day - your_castaway_day)` — losers pay winners
- **Tie-breaker** = picking order (lower = better, i.e., drafted first)
- **Sole survivor bonus** = `+$5 per loser` if your pick wins the whole season
- Picking order for new seasons is auto-calculated (reverse of prior season standings)

### Google Sheets Auth

`gs_auth()` tries three methods in order:
1. `.secrets/gcp-service-account.json` (local file, gitignored)
2. Cached OAuth token
3. `GCP_SERVICE_ACCOUNT_KEY_BASE64` environment variable (used on Connect Cloud, where it's stored as a content secret)

### Global State

Three variables are initialized in `app.R` and used throughout:
- `season_picks` — main data frame: all picks with rankings and payment amounts
- `season_participants` — participant-level data by season
- `counter` — reactive value tracking refresh button clicks

### Historical Data

Pre-pool seasons are stored as an internal R dataset (`data/historical_castaways.rda`) and merged in via `add_historical_data()` in `data_init.R`. Raw processing script is in `data-raw/`.

## Claude Skills & Rules

- `.claude/skills/record-eliminations/` — record who was voted out (and finale results / payments) in the Google Sheet via `scripts/sheet.R` (dry-run by default, `--apply` to write)
- `.claude/skills/new-season/` — add a season's row, cast, new participants, and draft picks
- `.claude/skills/add-widget/` and `.claude/skills/add-page/` — recipes for new tiles/tables/plots/features and new sidebar tabs
- `.claude/rules/google-sheet-data.md` — sheet data contract (tie-breaker semantics, raw-facts-only, write safety)
- `.claude/rules/shiny-app.md` — app conventions (global state traps, reactivity, season states, finishing/deploying)
