# Internal helpers shared by pull_combine_data() and data-raw/build_nflverse_data.R

# PFR team code + year -> current full name (combine) and era nickname (draft)
nfl_team <- function(abbr, year) {
  dplyr::case_when(
    abbr == "ARI" | abbr == "PHO" | (abbr == "STL" & year <= 1987) ~ "Arizona Cardinals",
    abbr == "ATL" ~ "Atlanta Falcons",
    abbr == "BAL" & year <= 1983 ~ "Indianapolis Colts",
    abbr == "BAL" ~ "Baltimore Ravens",
    abbr == "BUF" ~ "Buffalo Bills",
    abbr == "CAR" ~ "Carolina Panthers",
    abbr == "CHI" ~ "Chicago Bears",
    abbr == "CIN" ~ "Cincinnati Bengals",
    abbr == "CLE" ~ "Cleveland Browns",
    abbr == "DAL" ~ "Dallas Cowboys",
    abbr == "DEN" ~ "Denver Broncos",
    abbr == "DET" ~ "Detroit Lions",
    abbr == "GNB" ~ "Green Bay Packers",
    abbr == "HOU" & year <= 1996 ~ "Tennessee Titans",
    abbr == "HOU" ~ "Houston Texans",
    abbr == "IND" ~ "Indianapolis Colts",
    abbr == "JAX" ~ "Jacksonville Jaguars",
    abbr == "KAN" ~ "Kansas City Chiefs",
    abbr %in% c("LAC", "SDG") ~ "Los Angeles Chargers",
    abbr %in% c("LAR", "RAM", "STL") ~ "Los Angeles Rams",
    abbr %in% c("LVR", "OAK", "RAI") ~ "Las Vegas Raiders",
    abbr == "MIA" ~ "Miami Dolphins",
    abbr == "MIN" ~ "Minnesota Vikings",
    abbr == "NOR" ~ "New Orleans Saints",
    abbr == "NWE" ~ "New England Patriots",
    abbr == "NYG" ~ "New York Giants",
    abbr == "NYJ" ~ "New York Jets",
    abbr == "PHI" ~ "Philadelphia Eagles",
    abbr == "PIT" ~ "Pittsburgh Steelers",
    abbr == "SEA" ~ "Seattle Seahawks",
    abbr == "SFO" ~ "San Francisco 49ers",
    abbr == "TAM" ~ "Tampa Bay Buccaneers",
    abbr == "TEN" ~ "Tennessee Titans",
    abbr == "WAS" ~ "Washington Commanders",
    TRUE ~ NA_character_
  )
}

# nickname used at the time of the draft (matches the old draft_all style)
nfl_nickname <- function(abbr, year) {
  full <- nfl_team(abbr, year)
  dplyr::case_when(
    abbr == "HOU" & year <= 1996 ~ "Oilers",
    abbr == "TEN" & year <= 1998 ~ "Oilers",
    abbr == "WAS" & year <= 2020 ~ "Redskins",
    abbr == "WAS" & year <= 2021 ~ "Football Team",
    TRUE ~ stringr::word(full, -1)
  )
}

position_group <- function(pos) {
  dplyr::case_when(
    pos %in% c("T", "OT", "OG", "G", "C", "OL") ~ "OL",
    pos %in% c("NT", "DE", "DT", "EDGE", "DL") ~ "DL",
    pos %in% c("ILB", "OLB", "LB") ~ "LB",
    pos %in% c("CB", "S", "SAF", "DB", "CB/WR") ~ "DB",
    pos %in% c("P", "K") ~ "PK",
    pos == "FB" ~ "RB",
    TRUE ~ as.character(pos)
  )
}
