# Runs on GitHub every morning: pulls CFBD data, builds the model,
# and writes the JSON/CSV files the website reads.

Sys.setenv(CFB_OUT_DIR = file.path(tempdir(), "cfb_cache"))
source("scripts/cfb_matchup.R")
suppressPackageStartupMessages(library(jsonlite))
dir.create("data", showWarnings = FALSE)

m <- refresh_data()
week_now  <- max(m$all_plays$week, na.rm = TRUE)
next_week <- week_now + 1

r4 <- function(df) df %>% mutate(across(where(is.numeric), ~ ifelse(is.finite(.x), round(.x, 4), NA_real_)))
wj <- function(x, f) write_json(x, file.path("data", f), dataframe = "rows",
                                auto_unbox = TRUE, na = "null", digits = NA)


# ---- Template writeups (free, built only from the numbers) ----
LABELS <- c("Adj PPA" = "adjusted PPA", "Adj Success" = "success rate",
            "Adj Explosive" = "explosive-play rate", "3rd Down Conv" = "third-down conversion",
            "Red Zone TD%" = "red-zone TD rate")
fmtv <- function(stat, v) {
  if (is.na(v)) return("n/a")
  if (stat == "Adj PPA") sprintf("%.3f", v) else sprintf("%.1f%%", 100 * v)
}
oxford <- function(x) {
  n <- length(x)
  if (n == 0) return("")
  if (n == 1) return(x)
  if (n == 2) return(paste(x, collapse = " and "))
  paste0(paste(x[-n], collapse = ", "), ", and ", x[n])
}
edge_items <- function(rows, suffix) {
  r <- rows[!is.na(rows$edge) & endsWith(rows$edge, suffix) & rows$stat != "Adj PPA", ]
  if (nrow(r) == 0) return(character(0))
  sprintf("%s (#%d vs #%d)", LABELS[r$stat], as.integer(r$off_rank), as.integer(r$def_rank))
}
side_text <- function(rows, o, d) {
  if (!"stat" %in% names(rows)) return("")
  p <- rows[rows$stat == "Adj PPA", ]
  if (nrow(p) == 0 || is.na(p$off_rank) || is.na(p$def_rank)) return("")
  gap <- p$def_rank - p$off_rank
  verdict <- if (gap >= 15) "a clear edge for the offense" else
             if (gap <= -15) "a clear edge for the defense" else "close to even"
  out <- sprintf("%s's offense ranks #%d in adjusted PPA (%s) against a %s defense ranked #%d (%s allowed), %s.",
                 o, as.integer(p$off_rank), fmtv("Adj PPA", p$offense),
                 d, as.integer(p$def_rank), fmtv("Adj PPA", p$defense), verdict)
  oe <- edge_items(rows, " O"); de <- edge_items(rows, " D")
  if (length(oe)) out <- paste(out, sprintf("The offense wins %s.", oxford(oe)))
  if (length(de)) out <- paste(out, sprintf("%s's defense wins %s.", d, oxford(de)))
  if (!length(oe) && !length(de)) out <- paste(out, "No other category separates by 15 or more spots.")
  out
}
count_edges <- function(rows, suffix) {
  if (!"edge" %in% names(rows)) return(0L)
  sum(!is.na(rows$edge) & endsWith(rows$edge, suffix))
}
overall_text <- function(a, h, away_rows, home_rows) {
  na <- count_edges(away_rows, " O") + count_edges(home_rows, " D")
  nh <- count_edges(home_rows, " O") + count_edges(away_rows, " D")
  if (na == nh) return(sprintf("Overall, the category edges split evenly (%d each).", na))
  lead <- if (na > nh) a else h
  sprintf("Overall, %s holds more of the category edges (%d to %d).", lead, max(na, nh), min(na, nh))
}

# ---- Run game and pass game: offense vs defense by category ----
fbs <- m$off_adj$team
unit_adj <- function(kind) {
  df <- m$gt %>% filter(run_or_pass == kind)
  st <- c("ppa", "success", "explosive")
  r <- setNames(lapply(st, function(x) adjust(df, x)), st)
  off <- tibble(team = fbs); def <- tibble(team = fbs)
  for (x in st) {
    off <- off %>% left_join(r[[x]]$off %>% rename(!!x := o), by = "team")
    def <- def %>% left_join(r[[x]]$def %>% rename(!!x := d), by = "team")
  }
  lab <- setNames(c("ppa", "success", "explosive"),
                  paste(kind, c("PPA", "success", "explosive")))
  list(off = off %>% rename(all_of(lab)), def = def %>% rename(all_of(lab)))
}
line_cols <- c(line_yds = "Line yards", stuff_rate = "Stuff rate", power_success = "Power success",
               second_lvl_yds = "2nd-level yards", open_field_yds = "Open-field yards")
pick_line <- function(prefix) {
  if (!is.data.frame(m$adv)) return(tibble(team = fbs))
  x <- m$adv %>% filter(team %in% fbs) %>% select(team, any_of(paste0(prefix, names(line_cols))))
  keys <- sub(prefix, "", names(x)[-1], fixed = TRUE)
  names(x) <- c("team", unname(line_cols[keys]))
  x
}
hg_off <- c("Run PPA" = TRUE, "Run success" = TRUE, "Run explosive" = TRUE,
            "Line yards" = TRUE, "Stuff rate" = FALSE, "Power success" = TRUE,
            "2nd-level yards" = TRUE, "Open-field yards" = TRUE,
            "Pass PPA" = TRUE, "Pass success" = TRUE, "Pass explosive" = TRUE,
            "Havoc" = FALSE, "Front-seven havoc" = FALSE, "DB havoc" = FALSE)
hg_def <- !hg_off
rank_long <- function(df, hg) {
  df %>% filter(team %in% fbs) %>%
    pivot_longer(-team, names_to = "stat", values_to = "value") %>%
    mutate(value = as.numeric(value)) %>%
    group_by(stat) %>%
    mutate(rank = if_else(hg[stat], min_rank(desc(value)), min_rank(value))) %>%
    ungroup()
}
run_u <- unit_adj("Run"); pass_u <- unit_adj("Pass")
RO <- rank_long(run_u$off %>% left_join(pick_line("off_"), by = "team"), hg_off)
RD <- rank_long(run_u$def %>% left_join(pick_line("def_"), by = "team"), hg_def)
PO <- rank_long(pass_u$off, hg_off)
PD <- rank_long(pass_u$def, hg_def)

unit_rows <- function(OL, DL, o, d) {
  a <- OL %>% filter(team == o) %>% select(stat, offense = value, off_rank = rank)
  b <- DL %>% filter(team == d) %>% select(stat, defense = value, def_rank = rank)
  inner_join(a, b, by = "stat") %>%
    mutate(edge = case_when(off_rank < def_rank - 15 ~ paste(o, "O"),
                            def_rank < off_rank - 15 ~ paste(d, "D"),
                            TRUE ~ "Even"))
}
unit_items <- function(rows, suffix, lead) {
  r <- rows[!is.na(rows$edge) & endsWith(rows$edge, suffix) & rows$stat != lead &
            !is.na(rows$off_rank) & !is.na(rows$def_rank), ]
  if (nrow(r) == 0) return(character(0))
  sprintf("%s (#%d vs #%d)", tolower(r$stat), as.integer(r$off_rank), as.integer(r$def_rank))
}
unit_text <- function(rows, o, d, kind) {
  lead <- paste(kind, "PPA")
  p <- rows[rows$stat == lead, ]
  if (nrow(p) == 0 || is.na(p$off_rank) || is.na(p$def_rank)) return("")
  gap <- p$def_rank - p$off_rank
  verdict <- if (gap >= 15) "an edge for the offense" else
             if (gap <= -15) "an edge for the defense" else "close to even"
  k <- tolower(kind)
  out <- sprintf("%s game: %s's %s offense ranks #%d in adjusted %s PPA (%.3f) against a %s %s defense ranked #%d (%.3f allowed), %s.",
                 kind, o, k, as.integer(p$off_rank), k, p$offense, d, k,
                 as.integer(p$def_rank), p$defense, verdict)
  oe <- unit_items(rows, " O", lead); de <- unit_items(rows, " D", lead)
  if (length(oe)) out <- paste(out, sprintf("%s wins %s.", o, oxford(oe)))
  if (length(de)) out <- paste(out, sprintf("%s wins %s.", d, oxford(de)))
  out
}

# ---- Havoc (season, from CFBD advanced stats - no extra API calls) ----
hv_cols <- c(havoc_total = "Havoc", havoc_front_seven = "Front-seven havoc", havoc_db = "DB havoc")
pick_cols <- function(prefix, cols) {
  if (!is.data.frame(m$adv)) return(tibble(team = fbs))
  x <- m$adv %>% filter(team %in% fbs) %>% select(team, any_of(paste0(prefix, names(cols))))
  keys <- sub(prefix, "", names(x)[-1], fixed = TRUE)
  names(x) <- c("team", unname(cols[keys]))
  x
}
HO <- rank_long(pick_cols("off_", hv_cols), hg_off)
HD <- rank_long(pick_cols("def_", hv_cols), hg_def)
havoc_text <- function(rows, o, d) {
  r <- rows[rows$stat == "Havoc", ]
  if (nrow(r) == 0 || is.na(r$off_rank) || is.na(r$def_rank)) return("")
  gap <- r$def_rank - r$off_rank
  verdict <- if (gap >= 15) "an edge for the offense" else
             if (gap <= -15) "an edge for the defense" else "close to even"
  sprintf("Havoc (TFLs, sacks, forced fumbles, pass breakups): %s's offense allows it on %.1f%% of plays (#%d), and %s's defense creates it on %.1f%% (#%d), %s.",
          o, 100 * r$offense, as.integer(r$off_rank), d, 100 * r$defense, as.integer(r$def_rank), verdict)
}

# ---- Kicking (from the season's play-by-play already pulled) ----
raw_plays <- tryCatch(readRDS(file.path(OUT_DIR, paste0("data_", m$year, ".rds")))$plays,
                      error = function(e) NULL)
kick <- tibble(team = character(), fg_att = integer(), fg_made = integer(),
               fg40_att = integer(), fg40_made = integer())
if (is.data.frame(raw_plays) && all(c("play_type", "yards_to_goal") %in% names(raw_plays))) {
  kick <- raw_plays %>%
    rename(any_of(c(offense_play = "offense"))) %>%
    filter(grepl("Field Goal", play_type)) %>%
    mutate(made = grepl("Good", play_type), dist = as.numeric(yards_to_goal) + 17) %>%
    group_by(team = offense_play) %>%
    summarise(fg_att = n(), fg_made = sum(made),
              fg40_att = sum(dist >= 40, na.rm = TRUE),
              fg40_made = sum(made & dist >= 40, na.rm = TRUE), .groups = "drop")
}
kick_one <- function(t) {
  k <- kick[kick$team == t, ]
  if (nrow(k) == 0 || k$fg_att == 0) return(sprintf("%s has no field-goal attempts logged", t))
  sprintf("%s is %d of %d on field goals (%.0f%%), %d of %d from 40+",
          t, k$fg_made, k$fg_att, 100 * k$fg_made / k$fg_att, k$fg40_made, k$fg40_att)
}
kick_text <- function(a, h) paste0("Kicking: ", kick_one(a), "; ", kick_one(h), ".")

# ---- Weather for next week's games (skipped quietly if CFBD doesn't return it) ----
wx <- safe(cfbd_game_weather(year = m$year, week = next_week))
wx_text <- function(gid) {
  if (!is.data.frame(wx) || nrow(wx) == 0) return("")
  idcol <- intersect(c("game_id", "id"), names(wx))[1]
  if (is.na(idcol)) return("")
  w <- wx[wx[[idcol]] == gid, ]
  if (nrow(w) == 0) return("")
  getn <- function(col) if (col %in% names(w)) suppressWarnings(as.numeric(w[[col]][1])) else NA_real_
  if ("game_indoors" %in% names(w) && isTRUE(as.logical(w$game_indoors[1])))
    return("Weather: indoors, so no weather factor.")
  temp <- getn("temperature"); wind <- getn("wind_speed"); rain <- getn("precipitation")
  cond <- if ("weather_condition" %in% names(w)) as.character(w$weather_condition[1]) else NA
  parts <- c(if (!is.na(cond) && nzchar(cond)) cond,
             if (!is.na(temp)) sprintf("%.0f°F", temp),
             if (!is.na(wind)) sprintf("wind %.0f mph", wind),
             if (!is.na(rain) && rain > 0) sprintf("%.2f in. precipitation", rain))
  if (!length(parts)) return("")
  out <- paste0("Weather: ", paste(parts, collapse = ", "), ".")
  if (!is.na(wind) && wind >= 15)
    out <- paste(out, "Wind at this level hurts deep passing and longer kicks most, and short passing and the run game least.")
  out
}

# =====================================================================
# Full team stats (offense + defense, overall / passing / rushing / drives)
# Built only from data already pulled - no extra API calls.
# =====================================================================
tm_side <- function(df, tc) {
  df %>%
    mutate(.s = as.numeric(success), .x = as.numeric(explosive)) %>%
    group_by(team = .data[[tc]]) %>%
    summarise(
      games = n_distinct(game_id),
      plays = n(),
      plays_pg = n() / n_distinct(game_id),
      pass_rate = mean(run_or_pass == "Pass"),
      epa_play = mean(ppa, na.rm = TRUE),
      total_epa = sum(ppa, na.rm = TRUE),
      epa_game = sum(ppa, na.rm = TRUE) / n_distinct(game_id),
      yds_play = mean(yards_gained, na.rm = TRUE),
      yds_game = sum(yards_gained, na.rm = TRUE) / n_distinct(game_id),
      success = mean(.s, na.rm = TRUE),
      explosive = mean(.x, na.rm = TRUE),
      early_epa = mean(ppa[down %in% c(1, 2)], na.rm = TRUE),
      early_success = mean(.s[down %in% c(1, 2)], na.rm = TRUE),
      third_success = mean(.s[down %in% 3], na.rm = TRUE),
      late_success = mean(.s[down %in% c(3, 4)], na.rm = TRUE),
      third_dist = mean(distance[down %in% 3], na.rm = TRUE),
      rz_success = mean(.s[yards_to_goal <= 20], na.rm = TRUE),
      nonexpl_epa = mean(ppa[.x %in% 0], na.rm = TRUE),
      drives = n_distinct(drive_id),
      epa_drive = sum(ppa, na.rm = TRUE) / n_distinct(drive_id),
      yds_drive = sum(yards_gained, na.rm = TRUE) / n_distinct(drive_id),
      plays_drive = n() / n_distinct(drive_id),
      .groups = "drop")
}

# Drive-level table from the raw play-by-play
drv <- NULL
if (is.data.frame(raw_plays) && all(c("drive_id", "play_type", "yards_to_goal", "game_id") %in% names(raw_plays))) {
  has_pn <- "play_number" %in% names(raw_plays)
  drv <- raw_plays %>%
    rename(any_of(c(offense_play = "offense", defense_play = "defense"))) %>%
    filter(!grepl("Kickoff", play_type),
           grepl("Rush|Pass|Sack|Interception|Field Goal|Punt|Fumble|Safety|Touchdown", play_type)) %>%
    mutate(ytg = suppressWarnings(as.numeric(yards_to_goal)),
           pn = if (has_pn) suppressWarnings(as.numeric(play_number)) else seq_along(ytg)) %>%
    filter(!is.na(ytg)) %>%
    group_by(game_id, drive_id, offense_play, defense_play) %>%
    summarise(start = first(ytg, order_by = pn),
              minytg = min(ytg),
              td = any(grepl("Passing Touchdown|Rushing Touchdown", play_type)),
              fg = any(play_type == "Field Goal Good"),
              to = any(grepl("Interception|Fumble Recovery \\(Opponent\\)|Fumble Return Touchdown", play_type)),
              .groups = "drop") %>%
    filter(start > 0) %>%
    mutate(pts = 7 * td + 3 * (fg & !td),
           opp = minytg <= 40 | td,
           gained = pmax(0, ifelse(td, start, start - minytg)))
}
drive_side <- function(tc) {
  if (is.null(drv)) return(tibble(team = character()))
  drv %>% group_by(team = .data[[tc]]) %>%
    summarise(.g = n_distinct(game_id),
              drives_pg = n() / n_distinct(game_id),
              pts_drive = mean(pts),
              opps_pg = sum(opp) / n_distinct(game_id),
              pts_opp = if (sum(opp) > 0) sum(pts[opp]) / sum(opp) else NA_real_,
              td_opp = if (sum(opp) > 0) mean(td[opp]) else NA_real_,
              to_pg = sum(to) / n_distinct(game_id),
              start_pos = mean(100 - start),
              avail_pct = sum(gained) / sum(start),
              .groups = "drop") %>%
    select(-.g)
}

pick_raw <- function(prefix, keys) {
  if (!is.data.frame(m$adv)) return(tibble(team = fbs))
  x <- m$adv %>% filter(team %in% fbs) %>% select(team, any_of(paste0(prefix, keys)))
  names(x) <- c("team", sub(prefix, "", names(x)[-1], fixed = TRUE))
  x %>% mutate(across(-team, ~ suppressWarnings(as.numeric(.x))))
}
adv_keys <- c("line_yds", "stuff_rate", "power_success", "second_lvl_yds", "open_field_yds",
              "havoc_total", "havoc_front_seven", "havoc_db")

opp_pairs <- m$all_plays %>% distinct(game_id, offense_play, defense_play)

side_table <- function(tc, other, adj_tbl, u_run, u_pass, adv_prefix, opp_tbl) {
  ap <- m$all_plays
  base <- tm_side(ap, tc)
  rush <- tm_side(ap %>% filter(run_or_pass == "Run"), tc) %>%
    select(-pass_rate, -games) %>% rename_with(~ paste0("rush_", .x), -team)
  pass <- tm_side(ap %>% filter(run_or_pass == "Pass"), tc) %>%
    select(-pass_rate, -games) %>% rename_with(~ paste0("pass_", .x), -team)
  rx <- ap %>% filter(run_or_pass == "Run") %>% group_by(team = .data[[tc]]) %>%
    summarise(stuffed = mean(yards_gained <= 0, na.rm = TRUE),
              rush_opp = mean(yards_gained >= 4, na.rm = TRUE), .groups = "drop")
  px <- ap %>% filter(run_or_pass == "Pass") %>% group_by(team = .data[[tc]]) %>%
    summarise(sack_rate = mean(grepl("Sack", play_type)),
              int_rate = mean(grepl("Interception", play_type)),
              comp_rate = mean(grepl("Reception|Completion|Passing Touchdown", play_type[!grepl("Sack", play_type)]) &
                               !grepl("Interception", play_type[!grepl("Sack", play_type)])),
              .groups = "drop")
  adj <- adj_tbl %>% select(team, adj_epa = adj_ppa, adj_success, adj_explosive)
  ru <- u_run %>% select(team, adj_rush_epa = `Run PPA`, adj_rush_success = `Run success`, adj_rush_explosive = `Run explosive`)
  pu <- u_pass %>% select(team, adj_pass_epa = `Pass PPA`, adj_pass_success = `Pass success`, adj_pass_explosive = `Pass explosive`)
  sos <- opp_pairs %>%
    left_join(opp_tbl %>% select(team, .o = adj_ppa), by = setNames("team", other)) %>%
    group_by(team = .data[[tc]]) %>% summarise(sos = mean(.o, na.rm = TRUE), .groups = "drop")
  tibble(team = fbs) %>%
    left_join(base, by = "team") %>% left_join(pass, by = "team") %>% left_join(rush, by = "team") %>%
    left_join(rx, by = "team") %>% left_join(px, by = "team") %>%
    left_join(drive_side(tc), by = "team") %>%
    left_join(adj, by = "team") %>% left_join(ru, by = "team") %>% left_join(pu, by = "team") %>%
    left_join(pick_raw(adv_prefix, adv_keys), by = "team") %>%
    left_join(sos, by = "team")
}
stats_off <- side_table("offense_play", "defense_play", m$off_adj, run_u$off, pass_u$off, "off_", m$def_adj)
stats_def <- side_table("defense_play", "offense_play", m$def_adj, run_u$def, pass_u$def, "def_", m$off_adj)

# Catalog: label, group, format and which direction is good (for the offense side)
cat_rows <- list(
  c("plays_pg","Plays/Game","Overall","num1","none"), c("pass_rate","Pass %","Overall","pct","none"),
  c("epa_play","EPA/Play","Overall","epa","high"), c("total_epa","Total EPA","Overall","num1","high"),
  c("epa_game","EPA/Game","Overall","num2","high"), c("yds_play","Yards/Play","Overall","num2","high"),
  c("yds_game","Yards/Game","Overall","num1","high"), c("success","Success %","Overall","pct","high"),
  c("explosive","Explosive %","Overall","pct","high"), c("nonexpl_epa","Non-Explosive EPA/Play","Overall","epa","high"),
  c("early_epa","Early Down EPA/Play","Overall","epa","high"), c("early_success","Early Down SR%","Overall","pct","high"),
  c("third_success","3rd Down SR%","Overall","pct","high"), c("late_success","Late Down SR%","Overall","pct","high"),
  c("third_dist","Avg Distance on 3rd","Overall","num1","low"), c("rz_success","Red Zone SR%","Overall","pct","high"),
  c("epa_drive","EPA/Drive","Overall","num2","high"), c("yds_drive","Yards/Drive","Overall","num1","high"),
  c("plays_drive","Plays/Drive","Overall","num1","none"),
  c("pass_plays_pg","Dropbacks/Game","Passing","num1","none"), c("pass_epa_play","EPA/Dropback","Passing","epa","high"),
  c("pass_total_epa","Pass Total EPA","Passing","num1","high"), c("pass_epa_game","Pass EPA/Game","Passing","num2","high"),
  c("pass_yds_play","Yards/Dropback","Passing","num2","high"), c("pass_yds_game","Pass Yards/Game","Passing","num1","high"),
  c("pass_success","Pass Success %","Passing","pct","high"), c("pass_explosive","Pass Explosive %","Passing","pct","high"),
  c("pass_nonexpl_epa","Non-Explosive EPA/Dropback","Passing","epa","high"),
  c("pass_early_epa","Early Down EPA/Dropback","Passing","epa","high"),
  c("pass_third_success","Pass 3rd Down SR%","Passing","pct","high"), c("pass_late_success","Pass Late Down SR%","Passing","pct","high"),
  c("pass_rz_success","Pass Red Zone SR%","Passing","pct","high"), c("pass_epa_drive","Pass EPA/Drive","Passing","num2","high"),
  c("comp_rate","Completion %","Passing","pct","high"), c("sack_rate","Sack Rate","Passing","pct","low"),
  c("int_rate","Interception Rate","Passing","pct","low"),
  c("rush_plays_pg","Rushes/Game","Rushing","num1","none"), c("rush_epa_play","EPA/Rush","Rushing","epa","high"),
  c("rush_total_epa","Rush Total EPA","Rushing","num1","high"), c("rush_epa_game","Rush EPA/Game","Rushing","num2","high"),
  c("rush_yds_play","Yards/Rush","Rushing","num2","high"), c("rush_yds_game","Rush Yards/Game","Rushing","num1","high"),
  c("rush_success","Rush Success %","Rushing","pct","high"), c("rush_explosive","Rush Explosive % (10+)","Rushing","pct","high"),
  c("rush_nonexpl_epa","Non-Explosive EPA/Rush","Rushing","epa","high"),
  c("rush_early_epa","Early Down EPA/Rush","Rushing","epa","high"),
  c("rush_third_success","Rush 3rd Down SR%","Rushing","pct","high"), c("rush_late_success","Rush Late Down SR%","Rushing","pct","high"),
  c("rush_rz_success","Rush Red Zone SR%","Rushing","pct","high"), c("stuffed","Stuffed % (0 or less)","Rushing","pct","low"),
  c("rush_opp","Rush Opportunity % (4+)","Rushing","pct","high"),
  c("drives_pg","Drives/Game","Drives","num1","none"), c("pts_drive","Points/Drive","Drives","num2","high"),
  c("opps_pg","Scoring Opps/Game (inside 40)","Drives","num1","high"), c("pts_opp","Points/Opp","Drives","num2","high"),
  c("td_opp","TD % on Opps","Drives","pct","high"), c("to_pg","Turnovers/Game","Drives","num2","low"),
  c("start_pos","Avg Start (yds from own goal)","Drives","num1","high"), c("avail_pct","Available Yards %","Drives","pct","high"),
  c("adj_epa","Adj EPA/Play","Adjusted","epa","high"), c("adj_success","Adj Success %","Adjusted","pct","high"),
  c("adj_explosive","Adj Explosive %","Adjusted","pct","high"),
  c("adj_pass_epa","Adj EPA/Dropback","Adjusted","epa","high"), c("adj_pass_success","Adj Pass Success %","Adjusted","pct","high"),
  c("adj_pass_explosive","Adj Pass Explosive %","Adjusted","pct","high"),
  c("adj_rush_epa","Adj EPA/Rush","Adjusted","epa","high"), c("adj_rush_success","Adj Rush Success %","Adjusted","pct","high"),
  c("adj_rush_explosive","Adj Rush Explosive %","Adjusted","pct","high"),
  c("line_yds","Line Yards/Rush","Trenches","num2","high"), c("stuff_rate","Stuff Rate (CFBD)","Trenches","pct","low"),
  c("power_success","Power Success %","Trenches","pct","high"), c("second_lvl_yds","2nd-Level Yards/Rush","Trenches","num2","high"),
  c("open_field_yds","Open-Field Yards/Rush","Trenches","num2","high"), c("havoc_total","Havoc %","Trenches","pct","low"),
  c("havoc_front_seven","Front-Seven Havoc %","Trenches","pct","low"), c("havoc_db","DB Havoc %","Trenches","pct","low"),
  c("sos","Strength Faced (#1 = toughest)","Schedule","epa","low")
)
catalog <- do.call(rbind, lapply(cat_rows, function(r)
  data.frame(key = r[1], label = r[2], group = r[3], fmt = r[4], good_off = r[5], stringsAsFactors = FALSE)))
catalog$good_def <- ifelse(catalog$good_off == "high", "low", ifelse(catalog$good_off == "low", "high", "none"))
catalog$good_def[catalog$key == "sos"] <- "high"
catalog <- catalog[catalog$key %in% union(names(stats_off), names(stats_def)), ]

wj(catalog, "stats_catalog.json")
wj(r4(stats_off), "stats_off.json")
wj(r4(stats_def), "stats_def.json")
message("Team stats written: ", nrow(catalog), " stats for ", nrow(stats_off), " teams")

# =====================================================================
# Projections: similar-opponent method (rebuilt from the Composite CFB model)
#  - Offense side: what this offense scored (points per drive) against
#    defenses whose profile is close to this week's defense.
#  - Defense side: what this week's defense allowed to offenses whose
#    profile is close to this offense.
#  - Profile = Adj EPA/Play, EPA/Play, Yards/Play, Success %, Available Yards %
#    (z-scored). "Close" = profile distance <= 0.85; at least the 3 closest.
#  - Points/drive x expected drives (pace); +-1.25 home field unless neutral.
# Current season only. No Vegas input.
# =====================================================================
prof_keys <- c("adj_epa", "epa_play", "yds_play", "success", "avail_pct")
zprof <- function(tbl) {
  x <- tbl %>% filter(team %in% fbs) %>% select(team, any_of(prof_keys))
  for (k in setdiff(names(x), "team")) {
    v <- x[[k]]; x[[k]] <- (v - mean(v, na.rm = TRUE)) / sd(v, na.rm = TRUE)
  }
  x
}
OFFZ <- zprof(stats_off); DEFZ <- zprof(stats_def)
pdist <- function(Z, a, b) {
  ra <- Z[Z$team == a, -1]; rb <- Z[Z$team == b, -1]
  if (nrow(ra) == 0 || nrow(rb) == 0) return(NA_real_)
  d <- as.numeric(unlist(ra)) - as.numeric(unlist(rb))
  sqrt(mean(d^2, na.rm = TRUE))
}

gi <- safe(cfbd_game_info(year = m$year))
glog <- tibble(game_id = character(), team = character(), opp = character(), pts = numeric())
neutral_ids <- character()
if (is.data.frame(gi) && all(c("game_id", "home_team", "away_team", "home_points", "away_points") %in% names(gi))) {
  gi <- gi %>% mutate(game_id = as.character(game_id))
  done <- gi %>% filter(!is.na(home_points), !is.na(away_points))
  glog <- bind_rows(
    done %>% transmute(game_id, team = home_team, opp = away_team, pts = as.numeric(home_points)),
    done %>% transmute(game_id, team = away_team, opp = home_team, pts = as.numeric(away_points)))
  if ("neutral_site" %in% names(gi)) neutral_ids <- gi$game_id[gi$neutral_site %in% TRUE]
}
gdrv <- if (!is.null(drv)) {
  drv %>% mutate(game_id = as.character(game_id)) %>% count(game_id, team = offense_play, name = "drives")
} else tibble(game_id = character(), team = character(), drives = integer())
glog <- glog %>% left_join(gdrv, by = c("game_id", "team")) %>%
  mutate(ppd = ifelse(!is.na(drives) & drives >= 6, pts / drives, NA_real_))

similar <- function(rows, Z, target, key_col) {
  if (nrow(rows) == 0) return(rows %>% mutate(dist = numeric()))
  rows$dist <- vapply(rows[[key_col]], function(t) pdist(Z, t, target), numeric(1))
  rows <- rows %>% filter(!is.na(dist), !is.na(ppd)) %>% arrange(dist)
  pick <- rows %>% filter(dist <= 0.85)
  if (nrow(pick) < 3) pick <- head(rows, 3)
  pick
}
dpg <- function(t) {
  v <- stats_off$drives_pg[stats_off$team == t]
  if (length(v) && !is.na(v[1])) v[1] else NA_real_
}
side_proj <- function(o, d) {
  og <- similar(glog %>% filter(team == o, opp %in% fbs), DEFZ, d, "opp")
  dg <- similar(glog %>% filter(opp == d, team %in% fbs), OFFZ, o, "team")
  vals <- c(if (nrow(og)) mean(og$ppd), if (nrow(dg)) mean(dg$ppd))
  list(ppd = if (length(vals)) mean(vals) else NA_real_, og = og, dg = dg)
}
ev_list <- function(df, col) {
  if (nrow(df) == 0) return("no comparable games")
  paste(sprintf("%d (%s)", as.integer(round(df$pts)), df[[col]]), collapse = ", ")
}
project_game <- function(a, h, gid, spread, ou) {
  pa <- side_proj(a, h); ph <- side_proj(h, a)
  drives <- mean(c(dpg(a), dpg(h)), na.rm = TRUE)
  if (is.na(pa$ppd) || is.na(ph$ppd) || is.na(drives)) return(NULL)
  hfa <- if (as.character(gid) %in% neutral_ids) 0 else 1.25
  ap <- pa$ppd * drives - hfa; hp <- ph$ppd * drives + hfa
  margin <- hp - ap; total <- ap + hp
  sp <- suppressWarnings(as.numeric(spread)); tl <- suppressWarnings(as.numeric(ou))
  fav <- if (margin >= 0) h else a
  txt <- sprintf("Projection: %s %.1f, %s %.1f (%s by %.1f, total %.1f). Built from %.1f expected drives each%s.",
                 a, ap, h, hp, fav, abs(margin), total, drives,
                 if (hfa == 0) ", neutral site" else ", with home field")
  ev <- sprintf("%s against defenses like %s's: %s. %s's defense against offenses like %s's allowed: %s. %s against defenses like %s's: %s. %s's defense against offenses like %s's allowed: %s.",
                a, h, ev_list(pa$og, "opp"), h, a, ev_list(pa$dg, "team"),
                h, a, ev_list(ph$og, "opp"), a, h, ev_list(ph$dg, "team"))
  mkt <- ""
  sp_edge <- NA_real_; tot_edge <- NA_real_
  if (!is.na(sp)) {
    sp_edge <- margin + sp          # >0 = model likes home vs the line
    side <- if (sp_edge > 0) h else a
    mkt <- sprintf("Against the line (%s %+.1f), the model is %.1f points stronger on %s", h, sp, abs(sp_edge), side)
  }
  if (!is.na(tl)) {
    tot_edge <- total - tl
    mkt <- paste0(mkt, if (nzchar(mkt)) "; " else "",
                  sprintf("against the total (%.1f), it is %.1f %s", tl, abs(tot_edge), if (tot_edge > 0) "over" else "under"))
  }
  if (nzchar(mkt)) mkt <- paste0(mkt, ". Unproven model: treat as a lean until the tracker builds a record.")
  list(away_pts = ap, home_pts = hp, margin = margin, total = total, drives = drives,
       spread = sp, total_line = tl, sp_edge = sp_edge, tot_edge = tot_edge,
       n_games = nrow(pa$og) + nrow(pa$dg) + nrow(ph$og) + nrow(ph$dg),
       text = txt, evidence = ev, market = mkt)
}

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
    ao <- side_vs(m, a, h); ho <- side_vs(m, h, a)
    ar <- unit_rows(RO, RD, a, h); ap <- unit_rows(PO, PD, a, h)
    hr <- unit_rows(RO, RD, h, a); hp <- unit_rows(PO, PD, h, a)
    ah <- unit_rows(HO, HD, a, h); hh <- unit_rows(HO, HD, h, a)
    pj <- tryCatch(project_game(a, h, g$game_id[i],
                                if ("spread" %in% names(g)) g$spread[i] else NA,
                                if ("over_under" %in% names(g)) g$over_under[i] else NA),
                   error = function(e) { message("Projection skipped for ", a, " at ", h, ": ", conditionMessage(e)); NULL })
    list(away = a, home = h, game_id = as.character(g$game_id[i]),
         projection = if (is.null(pj)) NULL else lapply(pj, function(v) if (is.numeric(v)) round(v, 2) else v),
         writeup  = list(away = side_text(ao, a, h),
                         home = side_text(ho, h, a),
                         away_run  = unit_text(ar, a, h, "Run"),
                         away_pass = unit_text(ap, a, h, "Pass"),
                         home_run  = unit_text(hr, h, a, "Run"),
                         home_pass = unit_text(hp, h, a, "Pass"),
                         away_havoc = havoc_text(ah, a, h),
                         home_havoc = havoc_text(hh, h, a),
                         kicking = kick_text(a, h),
                         weather = wx_text(g$game_id[i]),
                         overall = overall_text(a, h, ao, ho)),
         start    = as.character(g$start_date[i]),
         provider = g$provider[i],
         spread   = g$formatted_spread[i],
         total    = g$over_under[i],
         away_off = r4(ao),
         home_off = r4(ho),
         away_run = r4(ar), away_pass = r4(ap),
         home_run = r4(hr), home_pass = r4(hp),
         away_havoc = r4(ah), home_havoc = r4(hh))
  })
}
wj(slate, "slate.json")

# ---- Pick tracker: log each projection once before kickoff, grade after ----
log_path <- "data/projections_log.csv"
log_cols <- c("game_id", "week", "start", "away", "home", "proj_away", "proj_home",
              "proj_margin", "proj_total", "spread", "total_line", "logged_at")
plog <- if (file.exists(log_path)) read.csv(log_path, stringsAsFactors = FALSE, colClasses = c(game_id = "character")) else
  setNames(data.frame(matrix(ncol = length(log_cols), nrow = 0)), log_cols)
parse_t <- function(x) as.POSIXct(substr(as.character(x), 1, 19), format = "%Y-%m-%dT%H:%M:%S", tz = "UTC")
for (gm in slate) {
  pj <- gm$projection
  if (is.null(pj) || is.na(pj$spread) || gm$game_id %in% plog$game_id) next
  st <- parse_t(gm$start)
  if (is.na(st) || st <= Sys.time()) next
  plog <- rbind(plog, data.frame(game_id = gm$game_id, week = next_week, start = gm$start,
    away = gm$away, home = gm$home, proj_away = pj$away_pts, proj_home = pj$home_pts,
    proj_margin = pj$margin, proj_total = pj$total, spread = pj$spread,
    total_line = ifelse(is.na(pj$total_line), NA, pj$total_line),
    logged_at = format(Sys.time(), "%Y-%m-%d %H:%M UTC", tz = "UTC"), stringsAsFactors = FALSE))
}
write.csv(plog, log_path, row.names = FALSE)

graded <- data.frame()
if (nrow(plog) > 0 && is.data.frame(gi) && "home_points" %in% names(gi)) {
  graded <- plog %>% mutate(game_id = as.character(game_id)) %>%
    inner_join(gi %>% filter(!is.na(home_points), !is.na(away_points)) %>%
                 select(game_id, home_points, away_points), by = "game_id") %>%
    mutate(actual_margin = home_points - away_points,
           actual_total = home_points + away_points,
           ats_val = actual_margin + spread,
           pick_home = proj_margin + spread > 0,
           sp_edge = abs(proj_margin + spread),
           ats = ifelse(ats_val == 0, "P", ifelse((ats_val > 0) == pick_home, "W", "L")),
           pick_over = proj_total > total_line,
           tot_edge = abs(proj_total - total_line),
           tot = ifelse(is.na(total_line), NA, ifelse(actual_total == total_line, "P",
                        ifelse((actual_total > total_line) == pick_over, "W", "L"))),
           ats_pick = ifelse(pick_home, home, away),
           tot_pick = ifelse(pick_over, "Over", "Under"))
}
rec <- function(x) {
  x <- x[!is.na(x)]
  sprintf("%d-%d-%d", sum(x == "W"), sum(x == "L"), sum(x == "P"))
}
tracker <- list(
  logged = nrow(plog), graded = nrow(graded),
  ats_all = if (nrow(graded)) rec(graded$ats) else "0-0-0",
  ats_3plus = if (nrow(graded)) rec(graded$ats[graded$sp_edge >= 3]) else "0-0-0",
  tot_all = if (nrow(graded)) rec(graded$tot) else "0-0-0",
  tot_4plus = if (nrow(graded)) rec(graded$tot[graded$tot_edge >= 4]) else "0-0-0",
  games = if (nrow(graded)) r4(graded %>% arrange(desc(start)) %>%
            select(start, away, home, proj_away, proj_home, spread, total_line,
                   away_points, home_points, ats_pick, ats, sp_edge, tot_pick, tot, tot_edge)) else list())
wj(tracker, "tracker.json")

# ---- Team logos and colors (one CFBD call) ----
ti <- safe(cfbd_team_info(year = m$year))
if (is.data.frame(ti) && "school" %in% names(ti)) {
  logo_col <- intersect(c("logo", "logos", "logo_1"), names(ti))[1]
  teams_out <- ti %>% filter(school %in% fbs) %>%
    transmute(team = school,
              abbr = if ("abbreviation" %in% names(ti)) abbreviation else NA_character_,
              color = if ("color" %in% names(ti)) color else NA_character_,
              alt_color = if ("alt_color" %in% names(ti)) alt_color else NA_character_,
              logo = if (!is.na(logo_col)) as.character(.data[[logo_col]]) else NA_character_)
  teams_out$logo <- sub("^c\\(\"|\".*$", "", teams_out$logo)
  wj(teams_out, "teams.json")
}

wj(list(updated      = format(Sys.time(), "%b %d, %Y %I:%M %p ET", tz = "America/New_York"),
        season       = m$year,
        through_week = week_now,
        slate_week   = next_week,
        teams        = nrow(off),
        games        = length(slate)),
   "meta.json")

message("Site data written: ", nrow(off), " teams, ", length(slate), " games in week ", next_week)
