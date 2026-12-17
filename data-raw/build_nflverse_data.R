# Rebuild combine_all and draft_all from nflverse data
#
# Run from the package root after each year's combine and draft:
#   source("data-raw/build_nflverse_data.R")
#
# Sources (all open, no scraping):
#   - nflverse combine:     combine results 2000-current (from Pro Football Reference)
#   - nflverse draft_picks: NFL draft 1980-current (from Pro Football Reference)
#   - nflverse players:     player headshots
#   - previous combine_all/draft_all snapshots: school logos, conferences and
#     colours, images for older players, and the 1936-1979 drafts

library(dplyr)
library(tidyr)
library(stringr)

nflverse <- function(tag) {
  utils::read.csv(
    paste0("https://github.com/nflverse/nflverse-data/releases/download/", tag, "/", tag, ".csv"),
    stringsAsFactors = FALSE, na.strings = c("", "NA")
  )
}

combine_raw <- nflverse("combine")
draft_raw   <- nflverse("draft_picks")
players_raw <- nflverse("players")

load("data/combine_all.rda")
load("data/draft_all.rda")
old_combine <- combine_all
old_draft   <- draft_all

default_player_image <- "http://static.nfl.com/static/content/public/static/img/fantasy/transparent/200x200/STA573574.png"
default_team_image   <- "https://www.freepnglogos.com/uploads/ncaa-png-logo/ncaa-png-logo-0.png"

clean_school <- function(x) str_replace(x, "St\\.", "State")

# ---- lookups -----------------------------------------------------------------

# school -> conference, logo, colours (from the old snapshots)
school_info <- old_combine %>%
  filter(!is.na(team)) %>%
  distinct(team, .keep_all = TRUE) %>%
  select(team, conference, team_color, team_color_secondary, team_image, conference_image) %>%
  bind_rows(
    old_draft %>%
      filter(!is.na(team), !team %in% old_combine$team) %>%
      distinct(team, .keep_all = TRUE) %>%
      select(team, conference, team_image, conference_image)
  )

# headshots by Pro Football Reference id
headshots <- players_raw %>%
  filter(!is.na(pfr_id), !is.na(headshot)) %>%
  distinct(pfr_id, .keep_all = TRUE) %>%
  select(pfr_id, headshot)

# PFR team code + year -> current full name (combine) and era nickname (draft)
nfl_team <- function(abbr, year) {
  case_when(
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
  case_when(
    abbr == "HOU" & year <= 1996 ~ "Oilers",
    abbr == "TEN" & year <= 1998 ~ "Oilers",
    abbr == "WAS" & year <= 2020 ~ "Redskins",
    abbr == "WAS" & year <= 2021 ~ "Football Team",
    TRUE ~ word(full, -1)
  )
}

position_group <- function(pos) {
  case_when(
    pos %in% c("T", "OT", "OG", "G", "C", "OL") ~ "OL",
    pos %in% c("NT", "DE", "DT", "EDGE", "DL") ~ "DL",
    pos %in% c("ILB", "OLB", "LB") ~ "LB",
    pos %in% c("CB", "S", "SAF", "DB", "CB/WR") ~ "DB",
    pos %in% c("P", "K") ~ "PK",
    pos == "FB" ~ "RB",
    TRUE ~ as.character(pos)
  )
}

# ---- combine_all ---------------------------------------------------------------

# draft details by PFR id, to fill in classes the combine file has not caught up on
draft_by_pfr <- draft_raw %>%
  filter(!is.na(pfr_player_id)) %>%
  distinct(pfr_player_id, .keep_all = TRUE) %>%
  transmute(pfr_id = pfr_player_id, dp_year = season, dp_round = round,
            dp_pick = pick, dp_team = nfl_team(team, season))

old_images <- old_combine %>%
  filter(!is.na(player_image), player_image != default_player_image) %>%
  distinct(player, combine_year, .keep_all = TRUE) %>%
  select(player, combine_year, old_image = player_image)

combine_all <- combine_raw %>%
  separate(ht, c("ht_ft", "ht_in"), sep = "-", fill = "right", remove = FALSE) %>%
  mutate(across(c(ht_ft, ht_in), as.numeric)) %>%
  left_join(draft_by_pfr, by = "pfr_id") %>%
  mutate(
    draft_year  = coalesce(as.numeric(draft_year), as.numeric(dp_year)),
    draft_round = coalesce(as.numeric(draft_round), as.numeric(dp_round)),
    draft_ovr   = coalesce(as.numeric(draft_ovr), as.numeric(dp_pick)),
    draft_team  = coalesce(draft_team, dp_team),
    draft_team = case_when(
      draft_team %in% c("Washington Redskins", "Washington Football Team") ~ "Washington Commanders",
      draft_team == "Oakland Raiders" ~ "Las Vegas Raiders",
      draft_team == "San Diego Chargers" ~ "Los Angeles Chargers",
      draft_team == "St. Louis Rams" ~ "Los Angeles Rams",
      TRUE ~ draft_team
    ),
    team = clean_school(school),
    position2 = position_group(pos),
    designation = case_when(
      position2 %in% c("OL", "DL") ~ "Big",
      position2 %in% c("PK", "LS") ~ "Special Teams",
      TRUE ~ "Skill"
    ),
    height_in = (ht_ft * 12) + ht_in,
    height_ft_in = if_else(!is.na(ht_ft), paste0(ht_ft, "'", ht_in, '"'), NA_character_),
    weight_lbs = wt,
    weight_kg = wt * 0.45359237,
    vertical_in = vertical,
    vertical_cm = vertical * 2.54,
    # Sayers et al. (1999): Power [W] = 60.7 * VJ [cm] + 45.3 * Wt [kg] - 2055
    vertical_jump_power_w = (60.7 * vertical_cm) + (45.3 * weight_kg) - 2055,
    broad_jump_in = broad_jump,
    broad_jump_cm = broad_jump * 2.54,
    # Mann et al. (2021): Power [W] = 32.49 * BJ [cm] + 39.69 * Wt [kg] - 7608
    broad_jump_power_w = (32.49 * broad_jump_cm) + (39.69 * weight_kg) - 7608,
    x3cone = cone,
    x40yd = forty
  ) %>%
  left_join(school_info, by = "team") %>%
  left_join(headshots, by = "pfr_id") %>%
  left_join(old_images, by = c("player_name" = "player", "season" = "combine_year")) %>%
  mutate(
    player_image = coalesce(headshot, old_image, default_player_image),
    team_image = coalesce(team_image, default_team_image)
  ) %>%
  select(
    player = player_name, combine_year = season, draft_year, team, conference, draft_team,
    designation, position = pos, position2, draft_round, draft_overall_pick = draft_ovr,
    height_in, height_ft_in, weight_lbs, weight_kg, vertical_in, vertical_cm,
    vertical_jump_power_w, broad_jump_in, broad_jump_cm, broad_jump_power_w,
    bench, x3cone, shuttle, x40yd, team_color, team_color_secondary,
    player_image, team_image, conference_image
  ) %>%
  arrange(desc(combine_year), draft_overall_pick) %>%
  as_tibble()

# ---- draft_all -----------------------------------------------------------------

old_draft_images <- old_draft %>%
  filter(!is.na(player_image), player_image != default_player_image) %>%
  distinct(player, draft_year, .keep_all = TRUE) %>%
  select(player, draft_year, old_image = player_image)

draft_new <- draft_raw %>%
  group_by(season, round) %>%
  mutate(draft_round_pick = rank(pick, ties.method = "first")) %>%
  ungroup() %>%
  mutate(
    draft_team = nfl_nickname(team, season),
    school = clean_school(college)
  ) %>%
  left_join(school_info %>% select(team, conference, team_image, conference_image),
            by = c("school" = "team")) %>%
  left_join(headshots, by = c("pfr_player_id" = "pfr_id")) %>%
  left_join(old_draft_images, by = c("pfr_player_name" = "player", "season" = "draft_year")) %>%
  mutate(
    player_image = coalesce(headshot, old_image, default_player_image),
    team_image = coalesce(team_image, default_team_image)
  ) %>%
  transmute(
    draft_year = as.numeric(season), draft_round = as.numeric(round),
    draft_round_pick = as.numeric(draft_round_pick), draft_overall_pick = as.numeric(pick),
    player = pfr_player_name, draft_team, position, team = school, conference,
    player_image, team_image, conference_image
  )

draft_all <- old_draft %>%
  filter(draft_year < 1980) %>%
  mutate(draft_team = if_else(draft_team == "redskins", "Redskins", draft_team)) %>%
  bind_rows(draft_new) %>%
  arrange(desc(draft_year), draft_overall_pick) %>%
  as_tibble()

# ---- write -----------------------------------------------------------------------

usethis_available <- requireNamespace("usethis", quietly = TRUE)
if (usethis_available) {
  usethis::use_data(combine_all, draft_all, overwrite = TRUE)
} else {
  save(combine_all, file = "data/combine_all.rda", compress = "bzip2")
  save(draft_all, file = "data/draft_all.rda", compress = "bzip2")
}

# RDS copies read by combine_data() and draft_data()
saveRDS(combine_all, "data-raw/combine_all.RDS")
saveRDS(draft_all, "data-raw/draft_all.RDS")
