# Glasgow Archery League

This Quarto website publishes league results from the read-only DuckDB mirror in `data/data.db`. The master database is Postgres; see `WARP.md` and `web/README.md` for the data refresh and administration workflows.

## Human Comprehension Plan

1. Read `Events/2024-5/events.qmd` or `Events/2025-6/events.qmd` to see how a completed season selects its event scores and displays the handicap table.
2. Read `season_handicaps()` in `functions/utility_functions.R` for the calculation. Each archer database record is treated separately, and only the best score per event counts. At least three positive event scores are required; the three highest are converted to handicaps and their mean is rounded down.
3. Inspect `data/handicaps.csv`, a tab-separated file despite its extension. Portsmouth thresholds apply to non-compound bow styles and WA 18m thresholds apply to compound. Blank thresholds are skipped; each score receives the lowest numbered handicap whose minimum it meets. A score below all supplied thresholds stops rendering rather than producing an invented handicap.
4. Run `Rscript tests/test_season_handicaps.R` from the project root to check threshold boundaries, eligibility, surname sorting and season isolation. Other R regression tests are in `tests/`.
5. Run `quarto render Events/2024-5/events.qmd` and `quarto render Events/2025-6/events.qmd` to inspect the generated pages. The in-progress 2026–27 page intentionally has no handicap table.
