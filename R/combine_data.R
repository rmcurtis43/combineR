
#' Extract NFL Combine Data w/ Images
#'
#' Combine results (2000-current) with draft details, school conference and
#' logo, player headshot and lower body power estimates. Rebuilt from nflverse
#' data with `data-raw/build_nflverse_data.R`.
#' @param start_year Year. Start year of data gather (e.g. 2020). Data is only available starting from the year 2000.  If no start_year or end_year is specific, data from 2000-current is pulled.
#' @param end_year Year. End year of data gather (e.g. 2026). Defaults to the current year.
#' @return A data frame with descriptive statistics. If you are only interested in certain columns
#' you can add these columns.
#' @import dplyr
#' @export
#' @examples
#' \dontrun{
#' combine_data(
#' start_year = 2019,
#' end_year = 2021
#' )
#' }


combine_data <- function(start_year = 2000, end_year = as.numeric(format(Sys.Date(), "%Y"))) {

  #load("data/combine_all.rda")

  # latest snapshot from GitHub, so new combines arrive without reinstalling;
  # falls back to the copy bundled with the package
  data <- tryCatch(
    readRDS(url("https://github.com/rmcurtis43/combineR/blob/main/data-raw/combine_all.RDS?raw=true")),
    error = function(e) combineR::combine_all
  ) %>%
    dplyr::filter(combine_year %in% c(start_year:end_year)) %>%
    dplyr::arrange(desc(combine_year), draft_overall_pick)

return(data)

}


