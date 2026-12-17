# combineR 0.2.0

## Bug fixes

* `benchmark_table()` and `pull_combine_data()` no longer fail with
  `cannot open the connection` (#1). Pro Football Reference now blocks
  automated requests, so both read the open nflverse combine data
  (<https://github.com/nflverse/nflverse-data/releases/tag/combine>) instead of
  scraping it.
* The 1999 Tennessee draft picks are listed as Titans, not Oilers, and the 2020
  Washington picks as Redskins.

## New data

* `combine_all` and `combine_data()` now cover the 2000-2026 combines
  (8,968 players, up from 7,679 for 2000-2022).
* `draft_all` and `draft_data()` now cover the 1936-2026 drafts (27,216 picks,
  up from 25,949 for 1936-2021). Picks from 1980 on come from nflverse; picks
  from 1936 to 1979 are kept from drafthistory.com.
* Player headshots are matched by Pro Football Reference ID, raising coverage
  for 1980-current draft picks from 51% to 87%.
* Draft team, round and pick are filled in from the nflverse draft data when
  the combine file lacks them, as it does for the 2026 class.
* `draft_team` in `draft_data()` uses the nickname at the time of the draft
  (Oilers, Redskins, Football Team, Commanders).

## Other changes

* `combine_data()`, `draft_data()` and `pull_combine_data()` default to the
  current year and fall back to the bundled data when GitHub can't be reached.
* Newer position codes (`EDGE`, `G`, `SAF`, `OL`, `DL`, `DB`) are mapped to the
  position groups used by `benchmark_table()`.
* Added `data-raw/build_nflverse_data.R` to rebuild the bundled data after each
  combine and draft.
* Added a testthat suite covering the bundled data, the jump power equations
  and the issue #1 fix.
* Documented the `combine_all` and `draft_all` datasets.
* Replaced deprecated `dplyr::funs()` and `gt::vars()` calls.
* Removed the `rvest`, `xml2` and `janitor` dependencies.
* Fixed a typo in the package title.

# combineR 0.1.2

* `combine_data()` and `draft_data()` with player headshots, team and
  conference logos, and jump power estimates.
* `benchmark_table()` percentile tables by position.
