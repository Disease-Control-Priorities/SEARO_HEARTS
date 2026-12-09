# SEARO_HEARTS
The SEAHEARTS Health Impact Explorer is an R Shiny app for exploring precomputed health benefits of hypertension and diabetes care, tobacco control, sodium reduction, and trans-fat elimination across WHO South-East Asia countries through interactive charts, scenario comparisons, and downloadable results.

## Pages

- **Introduction**: a short, plain-language overview of the SEAHEARTS project, the countries and interventions
  covered, and how to use the tool.
- **Results**: the precomputed scenario catalogue (Programme progress and Future milestones) for the region and the ten
  countries: KPI tiles, Over time, By cause, By country, Compare and Assumptions, with a CSV download.
- **Custom results**: build a Future-milestones configuration (HTN/DM care, MPOWER/SHAKE/REPLACE, achievement, timing,
  one country or the region). A configuration that matches a precomputed scenario shows its saved results at once.
  Any other configuration runs the same model code on demand, in a background R process. Results are labelled
  *not reviewed by WHO* and list the custom input values they used. Further edits mark them *Outdated* until the
  scenario is run again.
- **Inputs**: the model inputs behind the estimates, by country and intervention (prevalence, people treated and
  controlled, smoking, sodium and trans-fat intake, current policy levels, and model parameters), with units,
  sources and data status. Custom values entered here are validated, kept for the browser session only, and used by
  Custom results: the run recalculates the quantities that depend on them and re-projects the comparator where they
  change it. Reset to defaults clears them. Nothing is written to disk or shared between sessions.
- **Methods & downloads**: how to read the results, starting points and comparators, locked parameters, the
  catalogue, release provenance and the full downloads.

## Run locally

Requires R 4.4 or later and the packages `shiny`, `bslib`, `plotly`, `data.table`, `callr`, `digest`, `jsonlite`,
`markdown` and `htmltools`.

```r
shiny::runApp()            # from this folder
```

Tests (they need a published bundle):

```r
Rscript tests/testthat.R
```

## Generated folders: do not edit

`data/` and `model/` are **generated** by `scripts/app_artifacts.R --publish` in the modelling repository
(`uw-who-seahearts`). The script writes only into a folder that contains the `.seahearts-app` marker. It writes only
its allowlisted files. `data/manifest.json` records the sha256 checksum of every file. At start-up the app checks
these checksums. If any file is missing, partial or edited, the app shows an error page that names the file.

| Path | Content |
|---|---|
| `data/manifest.json` | release id, status, provenance, checksums, validation results |
| `data/catalogue.csv` | precomputed scenarios and their specifications (`spec_hash`) |
| `data/results.rds` | averted deaths, cases and DALYs, and 40q30 levels, by scenario × location × cause × year (2024–2050) |
| `data/coverage.rds`, `data/policy.csv` | clinical coverage paths and public-health policy applicability |
| `data/definitions.csv`, `data/population.csv` | labels, reason codes, methods text; person-years for crude rates |
| `data/inputs.rds` | model inputs from the two input workbooks (base values, bounds, units, sources, status) for the Inputs tab |
| `model/R/` | the shared model core (vendored copy) used by Custom results, including `custom_inputs.R` |
| `model/locked_inputs.rds`, `model/reference_runs.rds` | locked model inputs and reference runs for Custom results |

`model/locked_inputs.rds` and `model/reference_runs.rds` contain GBD-derived inputs. They are **gitignored** until
redistribution is cleared. Without them, the Results and Methods pages work and Custom results shows "not
available".

The app itself does no outcome arithmetic. Every number comes from the published results through the shared core's
window summary, or from a model run.

## Status

These are preliminary projections based on development inputs, some of them mock or provisional (see Methods). They
are subject to revision.
