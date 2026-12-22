
# openrbqm.github.io

OpenRBQM Homepage

## The component catalog

- The home page map and the Pipelines, Metrics and Reports pages are drawn from `data/catalog.json` by `assets/catalog.js`.
- `scripts/harvest_catalog.R` rebuilds that file from every public repo in the four organizations that ships YAML in `inst/workflow/`. New metrics, reports and packages appear on the next run, with no edit here.
- `scripts/report_shots.py` takes a picture of each new example report.
- The weekly "Refresh package data cache" workflow runs both. If the catalog cannot be rebuilt, or shrinks by more than a fifth, the last one is kept.
- To add a public package from outside those organizations, list it in `catalog_extra_repos` in `R/catalog.R`.
