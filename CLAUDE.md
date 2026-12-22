# CLAUDE.md — boxoffice

R package for scraping daily box office data from Box Office Mojo (BOM) and The Numbers, and building XGBoost/regression models to project full theatrical runs from opening performance. Includes TMDB integration for film discovery and metadata enrichment.

## Development Commands

Standard `devtools::load_all()` / `document()` / `check()` workflow (NAMESPACE is auto-generated — never edit manually).

Run `devtools::test()` for the offline testthat suite in `tests/testthat/` (data processing, features, inflation, causal prediction, utils, wiki buzz). The `data-raw/` scripts (e.g. `download_sample_data.R`) remain live-site smoke checks against BOM/Numbers.

## Pipeline

Batch historical builds (`build_historical_dataset()`, 1980 to present) and single-film projection (`project_theatrical_run()`). Wiki buzz features (`wiki_buzz.R`) are standalone and not yet called by `train_projection_model()`.

## Caching

`boxoffice_cache_dir()` defaults to `tools::R_user_dir("boxoffice", "cache")` (under `AppData/Local`, which OneDrive does not sync); override with `options(boxoffice.cache_dir = "path")`. Check `has_cached_daily()` / `has_cached_yearly()` before scraping.

## Key Conventions

- **Two sources, two ID systems** — BOM uses its own film IDs (alphanumeric), Numbers uses URL slugs. `match_films_across_sources()` joins by normalised title + year + lead actor. Always pass `source = "bom"` or `"numbers"` explicitly when calling per-source scrapers.
- **Daily data may have gaps** — wide weekends, holiday closures, missing weekdays for limited releases. `fill_missing_days()` interpolates with `validate_daily_data()` flagging suspicious zero-runs.
- **Per-day rate limiting**: `fetch_html()` sleeps a jittered 1 s before every request; do not call scrapers in parallel, or BOM will rate-limit.

## Data Locations

- `data-raw/data/` — downloaded historicals (gitignored, large)
- `data-raw/top_actors.parquet` — cached TMDB actor enrichment

