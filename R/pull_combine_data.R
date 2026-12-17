#' Pull NFL Combine Data
#'
#' Returns NFL Combine results from 2000 to the most recent combine. Data are
#' read from the open nflverse combine release
#' (<https://github.com/nflverse/nflverse-data/releases/tag/combine>), which is
#' sourced from Pro Football Reference. Pro Football Reference itself now blocks
#' automated requests, so it is no longer scraped directly. If the nflverse file
#' cannot be reached (e.g. offline), the data bundled with the package
#' (see [combine_all]) are used instead, with a warning.
#'
#' @param start_year Year. Start year of data gather (e.g. 2020). Data is only available starting from the year 2000.  If no start_year or end_year is specified, data from 2000-current is pulled.
#' @param end_year Year. End year of data gather (e.g. 2026). Defaults to the current year.
#' @return A data frame with one row per combine participant.
#' @import dplyr
#' @import tidyr
#' @import stringr
#' @export
#' @examples
#' \dontrun{
#' pull_combine_data(
#' start_year = 2019,
#' end_year = 2021
#' )
#' }


pull_combine_data <- function(start_year = 2000, end_year = as.numeric(format(Sys.Date(), "%Y"))) {

  url <- "https://github.com/nflverse/nflverse-data/releases/download/combine/combine.csv"

  raw <- tryCatch(
    utils::read.csv(url, stringsAsFactors = FALSE, na.strings = c("", "NA")),
    error = function(e) NULL,
    warning = function(w) NULL
  )

  if (is.null(raw)) {
    warning("Could not reach the nflverse combine data; using the data bundled with combineR.",
            call. = FALSE)
    return(
      combineR::combine_all %>%
        dplyr::filter(combine_year %in% c(start_year:end_year)) %>%
        dplyr::select(player, combine_year, draft_year, school = team, draft_team, draft_round,
                      draft_overall_pick, position, position2, height_in, height_ft_in,
                      weight_lbs, weight_kg, vertical_in, vertical_cm, broad_jump_in,
                      broad_jump_cm, bench, x3cone, shuttle, x40yd) %>%
        dplyr::arrange(desc(combine_year), draft_overall_pick)
    )
  }

  # nflverse draft picks fill in draft details the combine file has not caught up on
  picks <- tryCatch(
    utils::read.csv("https://github.com/nflverse/nflverse-data/releases/download/draft_picks/draft_picks.csv",
                    stringsAsFactors = FALSE, na.strings = c("", "NA")) %>%
      dplyr::filter(!is.na(pfr_player_id)) %>%
      dplyr::distinct(pfr_player_id, .keep_all = TRUE) %>%
      dplyr::transmute(pfr_id = pfr_player_id, dp_year = season, dp_round = round,
                       dp_pick = pick, dp_team = nfl_team(team, season)),
    error = function(e) NULL,
    warning = function(w) NULL
  )
  if (is.null(picks)) {
    picks <- data.frame(pfr_id = character(), dp_year = numeric(), dp_round = numeric(),
                        dp_pick = numeric(), dp_team = character())
  }

  data <- raw %>%
    dplyr::filter(season %in% c(start_year:end_year)) %>%
    dplyr::left_join(picks, by = "pfr_id") %>%
    dplyr::mutate(
      draft_year  = dplyr::coalesce(as.numeric(draft_year), as.numeric(dp_year)),
      draft_round = dplyr::coalesce(as.numeric(draft_round), as.numeric(dp_round)),
      draft_ovr   = dplyr::coalesce(as.numeric(draft_ovr), as.numeric(dp_pick)),
      draft_team  = dplyr::coalesce(draft_team, dp_team)
    ) %>%
    tidyr::separate(ht, c("ht_ft", "ht_in"), sep = "-", fill = "right", remove = FALSE) %>%
    dplyr::mutate(dplyr::across(c(ht_ft, ht_in), as.numeric)) %>%
    dplyr::mutate(
      combine_year = season,
      height_in = (ht_ft * 12) + ht_in,
      height_ft_in = dplyr::if_else(!is.na(ht_ft), paste0(ht_ft, "'", ht_in, '"'), NA_character_),
      weight_lbs = wt,
      weight_kg = wt * 0.45359237,
      vertical_in = vertical,
      vertical_cm = vertical * 2.54,
      broad_jump_in = broad_jump,
      broad_jump_cm = broad_jump * 2.54,
      x3cone = cone,
      x40yd = forty,
      school = stringr::str_replace(school, "St\\.", "State"),
      position2 = position_group(pos),
      # change past team names to current active team
      draft_team = dplyr::case_when(
        draft_team %in% c("Washington Redskins", "Washington Football Team") ~ "Washington Commanders",
        draft_team == "Oakland Raiders" ~ "Las Vegas Raiders",
        draft_team == "San Diego Chargers" ~ "Los Angeles Chargers",
        draft_team == "St. Louis Rams" ~ "Los Angeles Rams",
        TRUE ~ as.character(draft_team)
      )
    ) %>%
    dplyr::select(player = player_name, combine_year, draft_year, school, draft_team, draft_round,
                  draft_overall_pick = draft_ovr, position = pos, position2,
                  height_in, height_ft_in, weight_lbs, weight_kg,
                  vertical_in, vertical_cm, broad_jump_in, broad_jump_cm,
                  bench, x3cone, shuttle, x40yd) %>%
    dplyr::mutate(dplyr::across(dplyr::where(is.integer), as.numeric)) %>%
    dplyr::arrange(desc(combine_year), draft_overall_pick)

  return(dplyr::as_tibble(data))
}
