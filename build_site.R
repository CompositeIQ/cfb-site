# Runs on GitHub every morning: pulls CFBD data, builds the model,
# and writes the JSON/CSV files the website reads.

Sys.setenv(CFB_OUT_DIR = file.path(tempdir(), "cfb_cache"))
source("scripts/cfb_matchup.R")
suppressPackageStartupMessages(library(jsonlite))
dir.create("data", showWarnings = FALSE)

m <- refresh_data()
week_now  <- max(m$all_plays$week, na.rm = TRUE)
next_week <- week_now + 1

r4 <- function(df) df %>% mutate(across(where(is.numeric), ~ round(.x, 4)))
wj <- function(x, f) write_json(x, file.path("data", f), dataframe = "rows",
                                auto_unbox = TRUE, na = "null", digits = NA)

# Team rankings
off <- m$off_adj %>%
  left_join(m$pace %>% select(team, plays_pg, pace_rank), by = "team")
def <- m$def_adj %>%
  left_join(m$d_split %>% select(team, rush_d_rank, pass_d_rank), by = "team")
wj(r4(off), "offense.json")
wj(r4(def), "defense.json")

team_stats <- off %>% rename_with(~ paste0("off_", .x), -team) %>%
  left_join(def %>% rename_with(~ paste0("def_", .x), -team), by = "team")
write.csv(r4(team_stats), "team_stats_2026.csv", row.names = FALSE)

# Next week's slate with lines and both-way matchup tables
slate <- list()
lines <- safe(cfbd_betting_lines(year = m$year, week = next_week))
if (is.data.frame(lines) && nrow(lines) > 0) {
  g <- lines %>%
    filter(home_team %in% m$off_adj$team, away_team %in% m$off_adj$team) %>%
    group_by(game_id) %>% slice(1) %>% ungroup()
  slate <- lapply(seq_len(nrow(g)), function(i) {
    a <- g$away_team[i]; h <- g$home_team[i]
    list(away = a, home = h,
         start    = as.character(g$start_date[i]),
         provider = g$provider[i],
         spread   = g$formatted_spread[i],
         total    = g$over_under[i],
         away_off = r4(side_vs(m, a, h)),
         home_off = r4(side_vs(m, h, a)))
  })
}
wj(slate, "slate.json")

wj(list(updated      = format(Sys.time(), "%b %d, %Y %I:%M %p ET", tz = "America/New_York"),
        season       = m$year,
        through_week = week_now,
        slate_week   = next_week,
        teams        = nrow(off),
        games        = length(slate)),
   "meta.json")

message("Site data written: ", nrow(off), " teams, ", length(slate), " games in week ", next_week)
