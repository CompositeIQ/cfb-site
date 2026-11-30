# =====================================================================
# The Composite - CFB matchup pipeline (cfbfastR / CollegeFootballData)
#
# What it does:
#   refresh_data()              pulls the season (plays, advanced stats,
#                               rush direction, pass location) and caches it
#   matchup_report("A", "B")    builds every table we used for Georgia-Texas
#                               and saves CSVs + one report.txt
#   run_slate(week)             runs matchup_report for every FBS game that week
#
# Setup once: CFBD_API_KEY must be in your .Renviron (usethis::edit_r_environ())
# =====================================================================

suppressPackageStartupMessages({
  library(dplyr); library(tidyr); library(purrr); library(cfbfastR)
})

YEAR    <- 2026
OUT_DIR <- Sys.getenv("CFB_OUT_DIR", path.expand("~/cfb_composite"))
dir.create(OUT_DIR, showWarnings = FALSE, recursive = TRUE)

safe <- function(expr) tryCatch(expr, error = function(e) {
  message("Skipped: ", conditionMessage(e)); NULL })

# ---------------------------------------------------------------------
# 1. DATA PULL (run weekly)
# ---------------------------------------------------------------------
refresh_data <- function(year = YEAR, weeks = 1:16) {
  message("Pulling play-by-play...")
  plays <- map_dfr(weeks, function(w) {
    x <- tryCatch(cfbd_plays(year = year, week = w), error = function(e) NULL)
    if (is.data.frame(x) && nrow(x) > 0) mutate(x, week = w) else NULL
  })
  message("Pulling advanced stats, rush direction, pass location...")
  data <- list(
    year     = year,
    plays    = plays,
    adv      = safe(cfbd_stats_season_advanced(year = year)),
    rush_dir = safe(cfbd_rushing_teams_season(year = year)),
    pass_loc = safe(cfbd_passing_teams_season(year = year)),
    pulled   = Sys.time()
  )
  saveRDS(data, file.path(OUT_DIR, paste0("data_", year, ".rds")))
  model <- build_model(data)
  saveRDS(model, file.path(OUT_DIR, paste0("model_", year, ".rds")))
  message("Data + model saved to ", OUT_DIR)
  invisible(model)
}

load_model <- function(year = YEAR) {
  f <- file.path(OUT_DIR, paste0("model_", year, ".rds"))
  if (!file.exists(f)) stop("No saved model yet. Run refresh_data() first.")
  readRDS(f)
}

# ---------------------------------------------------------------------
# 2. MODEL BUILD (clean plays, garbage time, opponent adjustment, ranks)
# ---------------------------------------------------------------------
adjust <- function(df, stat, iters = 5) {
  df <- df %>% filter(!is.na(.data[[stat]]))
  lg <- mean(df[[stat]])
  off <- df %>% group_by(team = offense_play) %>%
    summarise(o = mean(.data[[stat]]), .groups = "drop")
  def <- df %>% group_by(team = defense_play) %>%
    summarise(d = mean(.data[[stat]]), .groups = "drop")
  for (i in seq_len(iters)) {
    o_new <- df %>% left_join(def, by = c("defense_play" = "team")) %>%
      group_by(team = offense_play) %>%
      summarise(o = mean(.data[[stat]] - d) + lg, .groups = "drop")
    d_new <- df %>% left_join(off, by = c("offense_play" = "team")) %>%
      group_by(team = defense_play) %>%
      summarise(d = mean(.data[[stat]] - o) + lg, .groups = "drop")
    off <- o_new; def <- d_new
  }
  list(off = off, def = def)
}

build_model <- function(data) {
  all_plays <- data$plays %>%
    rename(any_of(c(offense_play = "offense", defense_play = "defense"))) %>%
    mutate(
      run_or_pass = case_when(
        grepl("Rush", play_type) ~ "Run",
        grepl("Pass|Sack|Interception", play_type) ~ "Pass",
        TRUE ~ NA_character_),
      ppa = as.numeric(ppa),
      success = (down == 1 & yards_gained >= 0.5 * distance) |
                (down == 2 & yards_gained >= 0.7 * distance) |
                (down %in% c(3, 4) & yards_gained >= distance),
      explosive = (run_or_pass == "Run" & yards_gained >= 10) |
                  (run_or_pass == "Pass" & yards_gained >= 20),
      off_td = grepl("Rushing Touchdown|Passing Touchdown", play_type)
    ) %>%
    filter(!is.na(run_or_pass))

  # raw tables incl. 3rd down + red zone
  rz <- all_plays %>%
    group_by(drive_id, offense_play, defense_play) %>%
    summarise(in_rz = any(yards_to_goal <= 20), td = any(off_td), .groups = "drop") %>%
    filter(in_rz)

  make_table <- function(team_col) {
    all_plays %>%
      group_by(team = .data[[team_col]]) %>%
      summarise(plays = n(),
                third_down_conv = mean(yards_gained[down == 3] >= distance[down == 3]),
                .groups = "drop") %>%
      left_join(rz %>% group_by(team = .data[[team_col]]) %>%
                  summarise(rz_trips = n(), rz_td_rate = mean(td), .groups = "drop"),
                by = "team")
  }
  off_full <- make_table("offense_play")
  def_full <- make_table("defense_play")

  # garbage time removed
  gt <- all_plays %>%
    mutate(margin = abs(offense_score - defense_score),
           garbage = coalesce((period == 2 & margin > 38) |
                              (period == 3 & margin > 28) |
                              (period == 4 & margin > 22), FALSE),
           success = as.numeric(success),
           explosive = as.numeric(explosive)) %>%
    filter(!garbage)

  # opponent-adjusted overall
  stats <- c("ppa", "success", "explosive")
  res <- setNames(lapply(stats, function(s) adjust(gt, s)), stats)
  off_adj <- gt %>% group_by(team = offense_play) %>% summarise(plays = n(), .groups = "drop")
  def_adj <- gt %>% group_by(team = defense_play) %>% summarise(plays = n(), .groups = "drop")
  for (s in stats) {
    off_adj <- off_adj %>% left_join(res[[s]]$off %>% rename(!!paste0("adj_", s) := o), by = "team")
    def_adj <- def_adj %>% left_join(res[[s]]$def %>% rename(!!paste0("adj_", s) := d), by = "team")
  }
  rank_cols <- c("adj_ppa", "adj_success", "adj_explosive", "third_down_conv", "rz_td_rate")
  off_adj <- off_adj %>% filter(plays > 400) %>%
    left_join(off_full %>% select(team, third_down_conv, rz_td_rate), by = "team") %>%
    mutate(across(all_of(rank_cols), ~ min_rank(desc(.x)), .names = "{.col}_rank")) %>%
    arrange(adj_ppa_rank)
  def_adj <- def_adj %>% filter(plays > 400) %>%
    left_join(def_full %>% select(team, third_down_conv, rz_td_rate), by = "team") %>%
    mutate(across(all_of(rank_cols), ~ min_rank(.x), .names = "{.col}_rank")) %>%
    arrange(adj_ppa_rank)

  # separate run D / pass D tiers
  run_res  <- adjust(gt %>% filter(run_or_pass == "Run"),  "ppa")
  pass_res <- adjust(gt %>% filter(run_or_pass == "Pass"), "ppa")
  tiers <- c(0, 25, 60, 95, Inf)
  tier_names <- c("Elite (1-25)", "Good (26-60)", "Avg (61-95)", "Weak (96+)")
  d_split <- run_res$def %>% rename(rush_d = d) %>%
    inner_join(pass_res$def %>% rename(pass_d = d), by = "team") %>%
    filter(team %in% def_adj$team) %>%
    mutate(rush_d_rank = min_rank(rush_d), pass_d_rank = min_rank(pass_d),
           rush_tier = as.character(cut(rush_d_rank, tiers, labels = tier_names)),
           pass_tier = as.character(cut(pass_d_rank, tiers, labels = tier_names)))

  pace <- all_plays %>%
    group_by(team = offense_play) %>%
    summarise(games = n_distinct(game_id), plays_pg = round(n() / games, 1), .groups = "drop") %>%
    filter(team %in% def_adj$team) %>%
    mutate(pace_rank = min_rank(desc(plays_pg)))

  list(year = data$year, all_plays = all_plays, gt = gt, off_adj = off_adj,
       def_adj = def_adj, rank_cols = rank_cols, d_split = d_split, pace = pace,
       adv = data$adv, rush_dir = data$rush_dir, pass_loc = data$pass_loc,
       pulled = data$pulled)
}

# ---------------------------------------------------------------------
# 3. REPORT PIECES (each returns a tibble)
# ---------------------------------------------------------------------
side_vs <- function(m, o, d) {
  ot <- m$off_adj %>% filter(team == o); dt <- m$def_adj %>% filter(team == d)
  if (nrow(ot) == 0 || nrow(dt) == 0) return(tibble(note = paste("Not found:", o, "or", d)))
  tibble(stat = c("Adj PPA", "Adj Success", "Adj Explosive", "3rd Down Conv", "Red Zone TD%"),
         offense  = round(as.numeric(ot[m$rank_cols]), 3),
         off_rank = as.numeric(ot[paste0(m$rank_cols, "_rank")]),
         defense  = round(as.numeric(dt[m$rank_cols]), 3),
         def_rank = as.numeric(dt[paste0(m$rank_cols, "_rank")])) %>%
    mutate(edge = case_when(off_rank < def_rank - 15 ~ paste(o, "O"),
                            def_rank < off_rank - 15 ~ paste(d, "D"),
                            TRUE ~ "Even"))
}

tendency <- function(m, tm, top_n = 25) {
  m$gt %>% filter(offense_play == tm) %>%
    left_join(m$def_adj %>% select(team, def_rank = adj_ppa_rank),
              by = c("defense_play" = "team")) %>%
    mutate(opp = if_else(!is.na(def_rank) & def_rank <= top_n,
                         paste0("vs Top ", top_n, " D"), "vs everyone else"),
           neutral = down %in% c(1, 2) & abs(offense_score - defense_score) <= 14) %>%
    group_by(opp) %>%
    summarise(games = n_distinct(game_id),
              opponents = paste(unique(defense_play), collapse = ", "),
              pass_rate = round(mean(run_or_pass == "Pass"), 3),
              neutral_pass_rate = round(mean(run_or_pass[neutral] == "Pass"), 3),
              pass_ppa = round(mean(ppa[run_or_pass == "Pass"], na.rm = TRUE), 3),
              run_ppa  = round(mean(ppa[run_or_pass == "Run"],  na.rm = TRUE), 3),
              .groups = "drop")
}

split_vs <- function(m, tm, opp, tier_col) {
  o <- m$d_split %>% filter(team == opp)
  if (nrow(o) == 0) return(tibble(note = paste("Not found:", opp)))
  m$gt %>% filter(offense_play == tm) %>%
    inner_join(m$d_split %>% select(team, rush_tier, pass_tier),
               by = c("defense_play" = "team")) %>%
    mutate(neutral = down %in% c(1, 2) & abs(offense_score - defense_score) <= 14) %>%
    group_by(tier = .data[[tier_col]]) %>%
    summarise(games = n_distinct(game_id),
              opponents = paste(unique(defense_play), collapse = ", "),
              neutral_pass_rate = round(mean(run_or_pass[neutral] == "Pass"), 3),
              run_ppa  = round(mean(ppa[run_or_pass == "Run"],  na.rm = TRUE), 3),
              pass_ppa = round(mean(ppa[run_or_pass == "Pass"], na.rm = TRUE), 3),
              .groups = "drop") %>%
    mutate(like_opp = if_else(tier == o[[tier_col]], "<-- THIS GAME", ""))
}

zones <- function(df) {
  df %>%
    select(team, matches("^(offense|defense)_.*_(attempts|carries|rushes|ppa|success_rate)$")) %>%
    pivot_longer(-team, names_to = "col", values_to = "value") %>%
    filter(!grepl("total_|successful", col)) %>%
    mutate(side   = sub("_.*", "", col),
           metric = sub(".*_(attempts|carries|rushes|ppa|success_rate)$", "\\1", col),
           zone   = sub("^(offense|defense)_(.*)_(attempts|carries|rushes|ppa|success_rate)$", "\\2", col),
           value  = as.numeric(value)) %>%
    select(-col) %>%
    pivot_wider(names_from = metric, values_from = value) %>%
    group_by(side, zone) %>%
    mutate(ppa_rank = if_else(side == "offense", min_rank(desc(ppa)), min_rank(ppa))) %>%
    ungroup()
}

zone_matchup <- function(df, off_team, def_team) {
  if (!is.data.frame(df)) return(tibble(note = "Zone data not available"))
  z <- zones(df)
  o <- z %>% filter(team == off_team, side == "offense") %>% select(-team, -side)
  d <- z %>% filter(team == def_team, side == "defense") %>% select(-team, -side)
  inner_join(o, d, by = "zone", suffix = c("_off", "_def")) %>%
    filter(!is.na(ppa_off) | !is.na(ppa_def)) %>%
    mutate(across(where(is.numeric), ~ round(.x, 3)))
}

# Advanced stats with national ranks (#1 = best on either side of the ball)
rank_view <- function(m, teams, pattern) {
  if (!is.data.frame(m$adv)) return(tibble(note = "Advanced stats not available"))
  m$adv %>%
    select(team, matches(pattern)) %>%
    pivot_longer(-team, names_to = "stat", values_to = "value") %>%
    mutate(value = as.numeric(value)) %>%
    group_by(stat) %>%
    mutate(high_good = xor(startsWith(stat, "off"),
                           grepl("passing_downs_rate|havoc|stuff_rate", stat)),
           rank = if_else(high_good, min_rank(desc(value)), min_rank(value))) %>%
    ungroup() %>%
    filter(team %in% teams) %>%
    select(team, stat, value, rank) %>%
    mutate(value = round(value, 3)) %>%
    pivot_wider(names_from = team, values_from = c(value, rank))
}

get_line <- function(year, team_a, team_b) {
  l <- safe(cfbd_betting_lines(year = year, team = team_a))
  if (!is.data.frame(l) || nrow(l) == 0) return(tibble(note = "No line found"))
  l %>% filter(if_any(contains("team"), ~ .x == team_b)) %>%
    select(any_of(c("week", "start_date", "home_team", "away_team", "provider",
                    "formatted_spread", "spread", "spread_open",
                    "over_under", "over_under_open", "home_moneyline", "away_moneyline")))
}

# ---------------------------------------------------------------------
# 4. FULL MATCHUP REPORT -> folder with CSVs + report.txt
# ---------------------------------------------------------------------
matchup_report <- function(team_a, team_b, m = load_model()) {
  two <- c(team_a, team_b)
  sections <- list(
    "01_line"                     = get_line(m$year, team_a, team_b),
    "02_A_off_vs_B_def"           = side_vs(m, team_a, team_b),
    "03_B_off_vs_A_def"           = side_vs(m, team_b, team_a),
    "04_downs"                    = rank_view(m, two, "(standard|passing)_downs_(rate|ppa|success_rate|explosiveness)$"),
    "05_line_havoc_finishing"     = rank_view(m, two, "(havoc_(total|front_seven|db)$|line_yds$|stuff_rate$|pts_per_opp$|power_success$|second_lvl_yds$|open_field_yds$)"),
    "06_pace"                     = m$pace %>% filter(team %in% two),
    "07_A_tendency_vs_top25"      = tendency(m, team_a),
    "08_B_tendency_vs_top25"      = tendency(m, team_b),
    "09_A_off_by_B_run_D_tier"    = split_vs(m, team_a, team_b, "rush_tier"),
    "10_A_off_by_B_pass_D_tier"   = split_vs(m, team_a, team_b, "pass_tier"),
    "11_B_off_by_A_run_D_tier"    = split_vs(m, team_b, team_a, "rush_tier"),
    "12_B_off_by_A_pass_D_tier"   = split_vs(m, team_b, team_a, "pass_tier"),
    "13_A_rush_zones_vs_B"        = zone_matchup(m$rush_dir, team_a, team_b),
    "14_A_pass_zones_vs_B"        = zone_matchup(m$pass_loc, team_a, team_b),
    "15_B_rush_zones_vs_A"        = zone_matchup(m$rush_dir, team_b, team_a),
    "16_B_pass_zones_vs_A"        = zone_matchup(m$pass_loc, team_b, team_a)
  )
  dir <- file.path(OUT_DIR, paste0(gsub(" ", "_", team_a), "_vs_",
                                   gsub(" ", "_", team_b), "_", Sys.Date()))
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  for (nm in names(sections)) {
    write.csv(sections[[nm]], file.path(dir, paste0(nm, ".csv")), row.names = FALSE)
  }
  txt <- file.path(dir, "report.txt")
  sink(txt)
  cat("MATCHUP REPORT:", team_a, "(A) vs", team_b, "(B) -", m$year,
      "\nData pulled:", format(m$pulled), "\n")
  for (nm in names(sections)) {
    cat("\n=====", nm, "=====\n")
    print(as.data.frame(sections[[nm]]), row.names = FALSE)
  }
  sink()
  message("Saved: ", dir)
  invisible(sections)
}

# ---------------------------------------------------------------------
# 5. WHOLE SLATE for a week
# ---------------------------------------------------------------------
run_slate <- function(week, m = load_model()) {
  games <- safe(cfbd_game_info(year = m$year, week = week))
  if (!is.data.frame(games) || nrow(games) == 0) stop("No games found for week ", week)
  games <- games %>% filter(home_team %in% m$off_adj$team, away_team %in% m$off_adj$team)
  message(nrow(games), " FBS games in week ", week)
  for (i in seq_len(nrow(games))) {
    safe(matchup_report(games$away_team[i], games$home_team[i], m))
  }
  invisible(games)
}
