# Run once: install.packages(c("nflreadr", "dplyr", "readr", "jsonlite"))
# Data: nflverse and NFL Next Gen Stats. Credit both on your site.
library(nflreadr)
library(dplyr)

season <- 2026
first_season <- 2016   # Next Gen Stats start here
r <- function(x) round(x, 2)
ids_all <- load_players()

# Every stat for one season
season_stats <- function(season) {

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
    select(id = player_gsis_id, any_of(c("RYOE per att" = "rush_yards_over_expected_per_att")))

  # Snap share, averaged over games played
  ids <- ids_all |> select(id = gsis_id, pfr_id)
  snaps <- load_snap_counts(season) |> filter(game_type == "REG", offense_snaps > 0) |>
    group_by(pfr_id = pfr_player_id) |>
    summarise(Snaps = sum(offense_snaps), `Snap %` = 100 * mean(offense_pct)) |>
    inner_join(filter(ids, !is.na(pfr_id), !is.na(id)), by = "pfr_id") |>
    select(-pfr_id)

  out <- base
  for (t in list(snaps, qb, ru, rec, sep, ryoe)) {
    out <- left_join(out, filter(t, !is.na(id)), by = "id")
  }
  # Expected points from usage (ffopportunity) and touchdown luck by offense
  opp <- load_ff_opportunity(season) |> filter(week <= max(pbp$week), !is.na(player_id))
  expected <- opp |> group_by(id = player_id) |>
    summarise(`xPPR PPG` = sum(total_fantasy_points_exp, na.rm = TRUE) / n_distinct(week),
              `TD over expected` = sum(total_touchdown - total_touchdown_exp, na.rm = TRUE))
  luck <- opp |> group_by(Team = posteam) |>
    summarise(`Team TD luck` = sum(coalesce(rush_touchdown - rush_touchdown_exp, 0) +
                                   coalesce(rec_touchdown - rec_touchdown_exp, 0)) / n_distinct(week))
  out <- out |> left_join(expected, by = "id") |> left_join(luck, by = "Team")
  # Where the NFL drafted each player, for the career value chart
  draft <- ids_all |> filter(!is.na(gsis_id)) |>
    select(id = gsis_id, any_of(c("Draft year" = "draft_year", "Draft pick" = "draft_pick")))
  out <- out |> left_join(draft, by = "id")
  out <- out |> arrange(desc(`PPR points`)) |> rename(ID = id) |> relocate(ID, .after = position) |>
    mutate(across(where(is.numeric), r))
  out
}

out <- season_stats(season)
readr::write_csv(out, "fantasy_stats.csv", na = "")
message("Wrote ", nrow(out), " players to fantasy_stats.csv")

# Past seasons for the Season menu on the Stats page. Built once: delete stats_history.js to rebuild.
if (!file.exists("stats_history.js")) {
  past <- list()
  for (yr in (season - 1):first_season) {
    message("Building ", yr, " stats...")
    one <- tryCatch(season_stats(yr), error = function(e) {
      message("Skipped ", yr, ": ", conditionMessage(e))
      NULL
    })
    if (is.null(one)) next
    text <- mutate(one, across(everything(), \(x) coalesce(as.character(x), "")))
    past[[as.character(yr)]] <- list(head = names(text), rows = unname(as.matrix(text)))
  }
  writeLines(paste0("window.DYNASTY_HIST=", jsonlite::toJSON(list(current = season, seasons = past), auto_unbox = TRUE), ";"),
             "stats_history.js")
  message("Wrote ", length(past), " past seasons to stats_history.js")
}

# Weekly game logs, last five seasons
years <- (season - 4):season
ids <- ids_all |> select(id = gsis_id, pfr_id)
wk_snaps <- load_snap_counts(years) |> filter(game_type == "REG", offense_snaps > 0) |>
  inner_join(filter(ids, !is.na(pfr_id), !is.na(id)), by = c("pfr_player_id" = "pfr_id")) |>
  transmute(id, season, week, `Snap %` = 100 * offense_pct)

logs <- load_player_stats(years, summary_level = "week") |>
  filter(season_type == "REG", position %in% c("QB", "RB", "FB", "WR", "TE")) |>
  select(id = player_id, season, week, any_of(c(
    name = "player_display_name", position = "position", Opp = "opponent_team",
    "PPR points" = "fantasy_points_ppr", "Std points" = "fantasy_points",
    Comp = "completions", "Pass att" = "attempts", "Pass yds" = "passing_yards",
    "Pass TD" = "passing_tds", INT = "passing_interceptions",
    Carries = "carries", "Rush yds" = "rushing_yards", "Rush TD" = "rushing_tds",
    Targets = "targets", Rec = "receptions", "Rec yds" = "receiving_yards",
    "Rec TD" = "receiving_tds", "Air yds" = "receiving_air_yards",
    YAC = "receiving_yards_after_catch", "Target share %" = "target_share",
    "Air yds share %" = "air_yards_share", WOPR = "wopr"))) |>
  left_join(wk_snaps, by = c("id", "season", "week")) |>
  mutate(position = if_else(position == "FB", "RB", position),
         across(any_of(c("Target share %", "Air yds share %")), \(x) 100 * x),
         across(where(is.double), r)) |>
  rename(ID = id, Season = season, Week = week)

readr::write_csv(logs, "game_logs.csv", na = "")
message("Wrote ", nrow(logs), " games to game_logs.csv")

# Actual NFL draft picks for the rookie board. Empty until the draft has happened.
drafted <- tryCatch(load_draft_picks() |> filter(season == 2027, position %in% c("QB", "RB", "WR", "TE")),
                    error = function(e) data.frame())
pairs <- if (nrow(drafted)) sprintf('"%s":%d', gsub('["\\\\]', "", drafted$pfr_player_name), as.integer(drafted$pick)) else character(0)
writeLines(paste0("window.DYNASTY_DRAFT={", paste(pairs, collapse = ","), "};"), "draft_picks.js")
message("Wrote ", length(pairs), " drafted players to draft_picks.js")
