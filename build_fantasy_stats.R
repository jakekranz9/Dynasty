# Run once: install.packages(c("nflreadr", "dplyr", "readr"))
# Data: nflverse and NFL Next Gen Stats. Credit both on your site.
library(nflreadr)
library(dplyr)

season <- 2026
r <- function(x) round(x, 2)

# Box score and usage totals, regular season
base <- load_player_stats(season, summary_level = "reg") |>
  filter(position %in% c("QB", "RB", "FB", "WR", "TE")) |>
  select(id = player_id, name = player_display_name, position, any_of(c(
    Team = "recent_team", G = "games",
    "PPR points" = "fantasy_points_ppr", "Std points" = "fantasy_points",
    Comp = "completions", "Pass att" = "attempts", "Pass yds" = "passing_yards",
    "Pass TD" = "passing_tds", INT = "passing_interceptions",
    Carries = "carries", "Rush yds" = "rushing_yards", "Rush TD" = "rushing_tds",
    Targets = "targets", Rec = "receptions", "Rec yds" = "receiving_yards",
    "Rec TD" = "receiving_tds", "Air yds" = "receiving_air_yards",
    YAC = "receiving_yards_after_catch", "Target share %" = "target_share",
    "Air yds share %" = "air_yards_share", WOPR = "wopr"))) |>
  mutate(position = if_else(position == "FB", "RB", position),
         `PPR PPG` = `PPR points` / G,
         `Comp %` = if_else(`Pass att` > 0, 100 * Comp / `Pass att`, NA),
         aDOT = if_else(Targets > 0, `Air yds` / Targets, NA),
         across(any_of(c("Target share %", "Air yds share %")), \(x) 100 * x))

# Efficiency from play-by-play
pbp <- load_pbp(season) |> filter(season_type == "REG", two_point_attempt == 0)
passes <- filter(pbp, pass_attempt == 1, sack == 0)
rushes <- filter(pbp, rush_attempt == 1, qb_kneel == 0)

qb <- passes |> group_by(id = passer_player_id) |>
  summarise(CPOE = mean(cpoe, na.rm = TRUE), `EPA per att` = mean(epa, na.rm = TRUE))
ru <- rushes |> group_by(id = rusher_player_id) |>
  summarise(`EPA per rush` = mean(epa, na.rm = TRUE),
            `Rush success %` = 100 * mean(success, na.rm = TRUE),
            `Explosive run %` = 100 * mean(yards_gained >= 10, na.rm = TRUE))
rec <- passes |> group_by(id = receiver_player_id) |>
  summarise(`EPA per target` = mean(epa, na.rm = TRUE),
            `Catch % over expected` = 100 * mean(complete_pass - cp, na.rm = TRUE))

# Next Gen Stats season totals (week 0); only players over NFL's minimums
ngs <- function(type) load_nextgen_stats(seasons = season, stat_type = type) |>
  filter(week == 0, season_type == "REG")
sep <- ngs("receiving") |>
  select(id = player_gsis_id, Separation = avg_separation, Cushion = avg_cushion)
ryoe <- ngs("rushing") |>
  select(id = player_gsis_id, `RYOE per att` = rush_yards_over_expected_per_att)

# Snap share, averaged over games played
ids <- load_players() |> select(id = gsis_id, pfr_id)
snaps <- load_snap_counts(season) |> filter(game_type == "REG", offense_snaps > 0) |>
  group_by(pfr_id = pfr_player_id) |>
  summarise(`Snap %` = 100 * mean(offense_pct)) |>
  inner_join(filter(ids, !is.na(pfr_id), !is.na(id)), by = "pfr_id") |>
  select(-pfr_id)

out <- base
for (t in list(snaps, qb, ru, rec, sep, ryoe)) {
  out <- left_join(out, filter(t, !is.na(id)), by = "id")
}
out <- out |> arrange(desc(`PPR points`)) |> select(-id) |>
  mutate(across(where(is.numeric), r))

readr::write_csv(out, "fantasy_stats.csv", na = "")
message("Wrote ", nrow(out), " players to fantasy_stats.csv")
