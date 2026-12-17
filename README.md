
 <!-- badges: start -->
  [![License: MIT](https://img.shields.io/badge/License-MIT-green.svg)](https://opensource.org/licenses/MIT)
  [![Lifecycle: experimental](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://www.tidyverse.org/lifecycle/#experimental)
  ![version](https://img.shields.io/badge/version-0.2.0-blue)
  <!-- badges: end -->


# {combineR}
An R package for gathering and exploring NFL Draft and Combine data.

<img src="man/images/combineRsticker.png" align="right" width="300" />



## What is combineR

**{combineR}** gathers NFL Combine results (2000-current) and NFL Draft picks (1936-current) as tidy data, and builds position-specific percentile tables for benchmarking athletes against combine norms. It was written for sports scientists, performance practitioners and football fans who want to build their R skills and support athlete development and research.

The combine data and the 1980-current draft data come from the open [nflverse data releases](https://github.com/nflverse/nflverse-data), which are sourced from [Pro Football Reference](https://www.pro-football-reference.com/). Draft picks from 1936 to 1979 come from [drafthistory.com](https://drafthistory.com).


## Installation

``` r
# Not yet on CRAN

# Install the development version from GitHub
install.packages("devtools")
devtools::install_github("rmcurtis43/combineR")
```


## What's new in 0.2.0

* **Fixed `benchmark_table()` and `pull_combine_data()`** ([#1](https://github.com/rmcurtis43/combineR/issues/1)). Both failed with `cannot open the connection` because Pro Football Reference now blocks automated requests. They now read the nflverse combine data instead of scraping.
* **Data through 2026.** `combine_data()` now covers the 2000-2026 combines (8,968 players) and `draft_data()` covers the 1936-2026 drafts (27,216 picks). Both default to the current year.
* **Better headshots.** Player images are matched by Pro Football Reference ID. Draft picks from 1980 on with a headshot went from 51% to 87%.
* **Draft details for recent classes.** `pull_combine_data()` and `combine_data()` fill in draft team, round and pick from the nflverse draft data when the combine file has not caught up yet (e.g. the 2026 class).
* **Newer position codes** (`EDGE`, `G`, `SAF`, `OL`, `DL`, `DB`) are mapped to the position groups used by `benchmark_table()`.
* **Works offline.** If GitHub can't be reached, `combine_data()`, `draft_data()` and `pull_combine_data()` use the data bundled with the package.
* **Rebuild script.** `data-raw/build_nflverse_data.R` rebuilds the bundled data. Run it after each year's combine and draft.
* **Tests.** The package now has a testthat suite covering the data and the issue #1 fix.
* Removed the `rvest`, `xml2` and `janitor` dependencies, replaced deprecated `funs()` and `gt::vars()` calls, and documented the bundled `combine_all` and `draft_all` datasets.

See [NEWS.md](NEWS.md) for the full list of changes.


## `combine_data()`

Returns combine results with draft details, college conference and logo, player headshots, and lower body power estimates from the vertical jump (Sayers equation) and broad jump (Mann equation).

``` r
library(combineR)

combine_data(start_year = 2026, end_year = 2026)

# A tibble: 319 × 30
  player     combine_year draft_year team  conference draft_team designation position position2
  <chr>             <dbl>      <dbl> <chr> <chr>      <chr>      <chr>       <chr>    <chr>
1 Fernando …         2026       2026 Indi… Big Ten    Las Vegas… Skill       QB       QB
2 David Bai…         2026       2026 Texa… Big 12     New York … Big         EDGE     DL
3 Jeremiyah…         2026       2026 Notr… ACC        Arizona C… Skill       RB       RB
4 Carnell T…         2026       2026 Ohio… Big Ten    Tennessee… Skill       WR       WR
5 Arvell Re…         2026       2026 Ohio… Big Ten    New York … Big         EDGE     DL
# ℹ 314 more rows
# ℹ 21 more variables: draft_round <dbl>, draft_overall_pick <dbl>, height_in <dbl>,
#   height_ft_in <chr>, weight_lbs <dbl>, weight_kg <dbl>, vertical_in <dbl>,
#   vertical_cm <dbl>, vertical_jump_power_w <dbl>, broad_jump_in <dbl>, broad_jump_cm <dbl>,
#   broad_jump_power_w <dbl>, bench <dbl>, x3cone <dbl>, shuttle <dbl>, x40yd <dbl>,
#   team_color <chr>, team_color_secondary <chr>, player_image <chr>, team_image <chr>,
#   conference_image <chr>
```

Enter a start_year and end_year to gather data across several seasons. The earliest year available is `2000`.

``` r
combine_data(start_year = 2024, end_year = 2026)

# or

combine_data(2024, 2026)
```

**Note:** Calling `combine_data()` with no arguments returns all available data (2000-current).


## `draft_data()`

Returns NFL Draft picks from 1936-current. It takes the same start_year and end_year inputs as `combine_data()`.

``` r
draft_data(start_year = 2026, end_year = 2026)

# A tibble: 257 × 12
  draft_year draft_round draft_round_pick draft_overall_pick player   draft_team position team
       <dbl>       <dbl>            <dbl>              <dbl> <chr>    <chr>      <chr>    <chr>
1       2026           1                1                  1 Fernand… Raiders    QB       Indi…
2       2026           1                2                  2 David B… Jets       OLB      Texa…
3       2026           1                3                  3 Jeremiy… Cardinals  RB       Notr…
4       2026           1                4                  4 Carnell… Titans     WR       Ohio…
5       2026           1                5                  5 Arvell … Giants     LB       Ohio…
# ℹ 252 more rows
# ℹ 4 more variables: conference <chr>, player_image <chr>, team_image <chr>,
#   conference_image <chr>
```

`draft_team` uses the team's nickname at the time of the draft (e.g. Oilers before 1997, Redskins through 2020).

**Note:** Calling `draft_data()` with no arguments returns all available data (1936-current).


## `pull_combine_data()`

Reads the latest nflverse combine data directly, without images or logos. Use it if you want a new combine before the bundled data has been rebuilt.

``` r
pull_combine_data(start_year = 2026, end_year = 2026)

# A tibble: 319 × 21
  player combine_year draft_year school draft_team draft_round draft_overall_pick position position2
  <chr>         <dbl>      <dbl> <chr>  <chr>            <dbl>              <dbl> <chr>    <chr>
1 Ferna…         2026       2026 India… Las Vegas…           1                  1 QB       QB
2 David…         2026       2026 Texas… New York …           1                  2 EDGE     DL
3 Jerem…         2026       2026 Notre… Arizona C…           1                  3 RB       RB
# ℹ 316 more rows
# ℹ 12 more variables: height_in <dbl>, height_ft_in <chr>, weight_lbs <dbl>, weight_kg <dbl>,
#   vertical_in <dbl>, vertical_cm <dbl>, broad_jump_in <dbl>, broad_jump_cm <dbl>, bench <dbl>,
#   x3cone <dbl>, shuttle <dbl>, x40yd <dbl>
```

**Note:** Calling `pull_combine_data()` with no arguments returns all available data (2000-current).


## `combine_data()` dictionary

`combine_data()` returns 30 fields:

* player (Player name, character)
* combine_year (Combine year, numeric)
* draft_year (Draft year, numeric)
* team (College attended, character)
* conference (Conference of college, character)
* draft_team (NFL team that drafted the player, current name, character)
* designation ("Big", "Skill" or "Special Teams", character)
* position (Position supplied by Pro Football Reference, character)
  - "C", "CB", "DB", "DE", "DL", "DT", "EDGE", "FB", "G", "ILB", "K", "LB", "LS", "OG", "OL", "OLB", "OT", "P", "QB", "RB", "S", "SAF", "TE", "WR"
* position2 (Condensed position group, character)
  - "QB", "DL", "DB", "OL", "LB", "WR", "RB", "TE", "LS", "PK"
* draft_round (Round drafted, numeric)
* draft_overall_pick (Overall pick in draft year, numeric)
* height_in (Height in inches, numeric)
* height_ft_in (Height in feet and inches, character)
* weight_lbs (Weight in pounds, numeric)
* weight_kg (Weight in kilograms, numeric)
* vertical_in (Vertical jump height in inches, numeric)
* vertical_cm (Vertical jump height in centimeters, numeric)
* vertical_jump_power_w (Vertical jump power in watts [Sayers equation], numeric)
* broad_jump_in (Broad jump [standing long jump] in inches, numeric)
* broad_jump_cm (Broad jump [standing long jump] in centimeters, numeric)
* broad_jump_power_w (Broad jump power in watts [Mann equation], numeric)
* bench (Bench press reps @ 225 lbs, numeric)
* x3cone (3 cone agility drill in seconds, numeric)
* shuttle (Shuttle drill in seconds, numeric)
* x40yd (40 yard dash in seconds, numeric)
* team_color (Hex code, character)
* team_color_secondary (Hex code, character)
* player_image (URL of headshot, character)
* team_image (URL of college team logo, character)
* conference_image (URL of college conference logo, character)


## `pull_combine_data()` dictionary

`pull_combine_data()` returns 21 fields:

* player (Player name, character)
* combine_year (Combine year, numeric)
* draft_year (Draft year, numeric)
* school (School attended, character)
* draft_team (NFL team that drafted the player, current name, character)
* draft_round (Round drafted, numeric)
* draft_overall_pick (Overall pick in draft year, numeric)
* position (Position supplied by Pro Football Reference, character)
* position2 (Condensed position group, character)
  - "QB", "DL", "DB", "OL", "LB", "WR", "RB", "TE", "LS", "PK"
* height_in (Height in inches, numeric)
* height_ft_in (Height in feet and inches, character)
* weight_lbs (Weight in pounds, numeric)
* weight_kg (Weight in kilograms, numeric)
* vertical_in (Vertical jump height in inches, numeric)
* vertical_cm (Vertical jump height in centimeters, numeric)
* broad_jump_in (Broad jump [standing long jump] in inches, numeric)
* broad_jump_cm (Broad jump [standing long jump] in centimeters, numeric)
* bench (Bench press reps @ 225 lbs, numeric)
* x3cone (3 cone agility drill in seconds, numeric)
* shuttle (Shuttle drill in seconds, numeric)
* x40yd (40 yard dash in seconds, numeric)


## `benchmark_table()`

`benchmark_table()` gives practitioners practical scores for benchmarking an athlete's performance. Comparing an athlete's physical performance or anthropometrics with NFL Combine norms gives objective feedback during evaluation. The table uses every combine from 2000 to the most recent one.

The function takes a single test (e.g. `test = '40yd'`) and a vector of positions to include (e.g. `positions = c('DB', 'DL', 'LB', 'OL', 'QB', 'RB', 'TE', 'WR')`). Wrap the test and each position in quotes, and put the positions inside `c()`.

Accepted inputs for **test**:

* Height
* Weight
* Vertical Jump
* Broad Jump
* Bench
* 3cone
* Shuttle
* 40yd

Accepted inputs for **positions** (any combination):

* DB
* DL
* LB
* OL
* QB
* RB
* TE
* WR
* PK
* LS

For example:

```r
benchmark_table(test = '40yd', positions = c('DB', 'DL', 'LB', 'OL', 'QB', 'RB', 'TE', 'WR'))
```
<img src="man/images/percentile_table_example.png" align = center; width="500" />


You can also create a table for a single position:

```r
benchmark_table(test = 'Broad Jump', positions = c('LB'))
```
<img src="man/images/percentile_table_example_single.png" align = center; width="500" />

The example images were made with an earlier version of the data, so the values in your tables will differ slightly.


## Updating the data

The bundled data is rebuilt from nflverse with `data-raw/build_nflverse_data.R`. To add a new combine and draft class, run it from the package root and commit the updated files in `data/` and `data-raw/`:

```r
source("data-raw/build_nflverse_data.R")
```

`combine_data()` and `draft_data()` read the copies in `data-raw/` from the main branch on GitHub, so new data reaches users as soon as it is pushed, without reinstalling.


## Running the tests

```r
devtools::test()
```

The tests that download data are skipped on CRAN and when you are offline.


## Citation

```r
citation("combineR")

Curtis, RM. (2026). combineR: An R package to gather NFL Draft Combine data. R package version 0.2.0. https://github.com/rmcurtis43/combineR

A BibTeX entry for LaTeX users is

  @Manual{,
    title = {combineR: An R package to gather NFL Draft Combine data},
    author = {Ryan Curtis},
    note = {R package version 0.2.0},
    url = {https://github.com/rmcurtis43/combineR},
    year = {2026},
  }
```


**{combineR}** is under development and may change over time.


## Visualizations

You can find some **{combineR}** visualizations [here](https://github.com/rmcurtis43/combineR-visuals).
