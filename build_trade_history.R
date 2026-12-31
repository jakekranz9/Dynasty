# Collects past dynasty trades from Sleeper into trade_history.js, which the site loads by itself.
# Visitors never have to press anything. Each run adds more leagues to what is already saved.

library(jsonlite)

username <- Sys.getenv("SLEEPER_USER", "PUT_YOUR_SLEEPER_USERNAME")  # where the search starts
season   <- 2026   # current Sleeper season
max_new  <- 50     # new leagues to read per run
max_old  <- 100    # leagues already saved whose current season gets checked again per run

if (startsWith(username, "PUT_")) {
  message("Skipping trade history: add your Sleeper username in build_trade_history.R")
} else local({
  api <- function(path) {
    Sys.sleep(0.15)  # stays well under Sleeper's limit of 1,000 calls a minute
    tryCatch(fromJSON(paste0("https://api.sleeper.app/v1/", path), simplifyVector = FALSE),
             error = function(e) NULL)
  }

  done <- character(0); trades <- list()
  if (file.exists("trade_history.js")) {
    old <- paste(readLines("trade_history.js", warn = FALSE), collapse = "")
    old <- fromJSON(sub(";\\s*$", "", sub("^window.DYNASTY_PAST=", "", old)), simplifyVector = FALSE)
    done <- unlist(old$done); trades <- old$trades
  }
  seen <- vapply(trades, function(t) t[[1]], character(1))

  save_all <- function() {
    if (length(trades) > 20000) {
      years <- vapply(trades, function(t) as.numeric(t[[2]]), numeric(1))
      trades <<- trades[order(-years)][1:20000]
      seen <<- vapply(trades, function(t) t[[1]], character(1))
    }
    json <- toJSON(list(done = as.list(done), trades = trades), auto_unbox = TRUE)
    writeLines(paste0("window.DYNASTY_PAST=", json, ";"), "trade_history.js")
  }

  # Read a league: this season, plus "earlier" seasons before it. Returns FALSE if any request failed.
  read_league <- function(id, earlier = 5) {
    prev <- id
    for (back in 0:earlier) {
      if (is.null(prev) || prev %in% c("", "0")) break
      league <- api(paste0("league/", prev))
      if (is.null(league)) return(FALSE)
      pos <- unlist(league$roster_positions)
      sf <- as.integer("SUPER_FLEX" %in% pos || sum(pos == "QB") > 1)
      for (week in 1:18) {
        moves <- api(paste0("league/", prev, "/transactions/", week))
        if (is.null(moves)) return(FALSE)
        for (t in moves) {
          if (!identical(t$type, "trade") || !identical(t$status, "complete")) next
          if (length(t$roster_ids) != 2 || length(t$waiver_budget) > 0) next
          at <- match(t$transaction_id, seen)
          if (!is.na(at)) {  # saved before dates were kept: add it now
            if (length(trades[[at]]) < 6) trades[[at]][[6]] <<- t$status_updated
            next
          }
          when <- as.POSIXlt(t$status_updated / 1000, origin = "1970-01-01", tz = "UTC")
          year <- when$year + 1900 - (when$mon < 8)  # September starts a new season
          sides <- lapply(t$roster_ids, function(rid) {
            players <- names(Filter(function(v) v == rid, as.list(t$adds)))
            picks <- vapply(Filter(function(k) k$owner_id == rid, t$draft_picks), function(k)
              paste0("k", max(0, as.numeric(k$season) - year - 1), ":", k$round), character(1))
            as.list(c(players, picks))
          })
          if (length(sides[[1]]) == 0 || length(sides[[2]]) == 0) next
          seen <<- c(seen, t$transaction_id)
          trades[[length(trades) + 1]] <<- list(t$transaction_id, year, sf, sides[[1]], sides[[2]], t$status_updated)
        }
      }
      prev <- league$previous_league_id
    }
    TRUE
  }

  me <- api(paste0("user/", username))
  if (is.null(me$user_id)) stop("Sleeper username not found: ", username)
  users <- me$user_id; looked <- character(0); tried <- 0; i <- 0
  old_leagues <- head(done, max_old)  # longest since their last check

  while (tried < max_new && i < length(users)) {
    i <- i + 1
    for (l in api(paste0("user/", users[i], "/leagues/nfl/", season))) {
      id <- l$league_id
      if (tried >= max_new) break
      if (!identical(as.numeric(l$settings$type), 2) || id %in% looked) next
      looked <- c(looked, id)
      users <- unique(c(users, unlist(lapply(api(paste0("league/", id, "/users")), function(u) u$user_id))))
      if (id %in% done) next
      tried <- tried + 1
      message("League ", tried, " of up to ", max_new, " (", length(trades), " trades so far)")
      if (read_league(id)) done <- c(done, id)
      save_all()
    }
  }
  # Leagues are only searched in full once, so look again for trades made since then
  if (length(old_leagues) > 0) message("Checking ", length(old_leagues), " saved leagues for new trades")
  for (id in old_leagues) {
    read_league(id, earlier = 0)
    done <- c(setdiff(done, id), id)  # back of the line
  }
  save_all()
  this_season <- sum(vapply(trades, function(t) as.numeric(t[[2]]) == season, logical(1)))
  message(this_season, " of them are from the ", season, " season")
  message("Saved ", length(trades), " past trades to trade_history.js")
})
