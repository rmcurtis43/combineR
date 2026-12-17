#' NFL Combine data bundled with combineR (2000-2026)
#'
#' A snapshot of NFL Combine results with draft, team and image information.
#' Used by [combine_data()], and by [pull_combine_data()] as an offline
#' fallback. Rebuild with `data-raw/build_nflverse_data.R`.
#'
#' @format A data frame with 8,968 rows and 30 columns, including `player`,
#'   `combine_year`, `draft_year`, `team`, `conference`, `position`,
#'   `position2`, `height_in`, `weight_lbs`, `vertical_in`, `broad_jump_in`,
#'   `bench`, `x3cone`, `shuttle` and `x40yd`.
#' @source nflverse (<https://github.com/nflverse/nflverse-data>), from Pro Football Reference
"combine_all"

#' NFL Draft data bundled with combineR (1936-2026)
#'
#' A snapshot of NFL Draft picks with team and image information.
#'
#' @format A data frame with one row per draft pick, including `draft_year`,
#'   `draft_round`, `draft_round_pick`, `draft_overall_pick`, `player`,
#'   `draft_team`, `position` and `team`.
#' @source nflverse (1980-current) and drafthistory.com (1936-1979)
"draft_all"
