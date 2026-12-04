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

# ---- Pressure: sacks + QB hurries per dropback (hurries from CFBD defensive box scores) ----
# CFBD has no blitz or charted-pressure data; hurries are the closest thing it records.
pr_box <- bind_rows(lapply(seq_len(week_now), function(w) {
  x <- safe(cfbd_game_player_stats(year = m$year, week = w, category = "defensive"))
  if (!is.data.frame(x) || !nrow(x)) return(NULL)
  hc <- grep("qb_hur|hurr", names(x), ignore.case = TRUE, value = TRUE)[1]
  gc <- intersect(c("game_id", "id"), names(x))[1]; tc <- intersect(c("team", "school"), names(x))[1]
  if (is.na(hc) || is.na(gc) || is.na(tc)) return(NULL)
  tibble(game_id = as.character(x[[gc]]), team = as.character(x[[tc]]), hur = suppressWarnings(as.numeric(x[[hc]])))
}))
press_ok <- is.data.frame(pr_box) && nrow(pr_box) > 0
lgpr <- NA_real_; epa_per5 <- NA_real_
press_off <- tibble(team = fbs); press_def <- tibble(team = fbs)
if (press_ok) {
  pg_h <- pr_box %>% group_by(game_id, defense_play = team) %>% summarise(hur = sum(hur, na.rm = TRUE), .groups = "drop")
  pgm <- m$all_plays %>% filter(run_or_pass == "Pass") %>% mutate(game_id = as.character(game_id)) %>%
    group_by(game_id, offense_play, defense_play) %>%
    summarise(dropbacks = n(), sacks = sum(grepl("Sack", play_type)),
              pass_epa = mean(suppressWarnings(as.numeric(ppa)), na.rm = TRUE), .groups = "drop") %>%
    inner_join(pg_h, by = c("game_id", "defense_play")) %>%
    filter(offense_play %in% fbs, defense_play %in% fbs, dropbacks >= 10) %>%
    mutate(press = hur + sacks, pr = press / dropbacks)
  press_ok <- nrow(pgm) > 50
  if (press_ok) {
    lgpr <- sum(pgm$press) / sum(pgm$dropbacks)
    adjp <- adjust(pgm, "pr")
    side_p <- function(tc, adjtab, adjcol) pgm %>% group_by(team = .data[[tc]]) %>%
      summarise(pressure_rate = sum(press) / sum(dropbacks), hurry_rate = sum(hur) / sum(dropbacks),
                sack_per_pressure = ifelse(sum(press) > 0, sum(sacks) / sum(press), NA_real_), .groups = "drop") %>%
      left_join(adjtab %>% rename(adj_pressure = all_of(adjcol)), by = "team")
    press_off <- side_p("offense_play", adjp$off, "o"); press_def <- side_p("defense_play", adjp$def, "d")
    epa_per5 <- 0.05 * coef(lm(pass_epa ~ pr, data = pgm, weights = dropbacks))[["pr"]]
    message(sprintf("Pressure: %d games, FBS pressure rate %.1f%%, +5 pts of pressure = %+.3f EPA/dropback",
                    nrow(pgm), 100 * lgpr, epa_per5))
  }
}
if (!press_ok) message("Pressure skipped: no QB hurry data returned")
PR_LBL <- c(adj_pressure = "Pressure rate (adj)", pressure_rate = "Pressure rate", hurry_rate = "QB hurry rate",
            sack_per_pressure = "Pressures that become sacks")
lbl_p <- function(x) { k <- intersect(names(PR_LBL), names(x)); x <- x[, c("team", k)]; names(x) <- c("team", unname(PR_LBL[k])); x }
hg_po <- setNames(rep(FALSE, length(PR_LBL)), unname(PR_LBL)); hg_pd <- !hg_po
PRO <- if (press_ok) rank_long(lbl_p(press_off), hg_po) else NULL
PRD <- if (press_ok) rank_long(lbl_p(press_def), hg_pd) else NULL
press_rows <- function(o, d) if (press_ok) unit_rows(PRO, PRD, o, d) else data.frame()
press_proj <- function(rows) {
  r <- rows[rows$stat == "Pressure rate (adj)", ]
  if (!nrow(r) || is.na(r$offense) || is.na(r$defense)) return(NA_real_)
  max(0, r$offense + r$defense - lgpr)
}
pressure_text <- function(rows, o, d) {
  if (!is.data.frame(rows) || !nrow(rows)) return("")
  r <- rows[rows$stat == "Pressure rate (adj)", ]; pj <- press_proj(rows)
  if (!nrow(r) || is.na(pj)) return("")
  verdict <- if (pj >= lgpr + 0.03) sprintf("%s's quarterback should face more pressure than usual", o) else
             if (pj <= lgpr - 0.03) sprintf("%s's quarterback should have a cleaner pocket than usual", o) else
             "about an average amount of pressure"
  out <- sprintf("Pressure (sacks + QB hurries per dropback, opponent-adjusted): %s's offense allows %.1f%% (#%d), and %s's defense creates %.1f%% (#%d). Projected against each other: %.1f%% (FBS average %.1f%%), so %s.",
                 o, 100 * r$offense, as.integer(r$off_rank), d, 100 * r$defense, as.integer(r$def_rank), 100 * pj, 100 * lgpr, verdict)
  if (!is.na(epa_per5)) out <- paste(out, sprintf("Across FBS this season, each extra 5 points of pressure rate in a game goes with %+.3f EPA per dropback, so that works out to about %+.3f for %s.",
                                                  epa_per5, epa_per5 * (pj - lgpr) / 0.05, o))
  sc <- rows[rows$stat == "Pressures that become sacks", ]
  if (nrow(sc) && !is.na(sc$offense) && !is.na(sc$defense))
    out <- paste(out, sprintf("%.0f%% of the pressure %s allows becomes a sack (#%d), and %.0f%% of %s's pressure does (#%d).",
                              100 * sc$offense, o, as.integer(sc$off_rank), 100 * sc$defense, d, as.integer(sc$def_rank)))
  paste(out, "Hurries come from box scores; CFBD has no blitz data.")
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

# =====================================================================
# Drive stalls: why offenses stall (run and pass) and what defenses force
#  Series = a set of downs starting with a 1st down. It converts if the
#  drive reaches another 1st down or scores; otherwise it stalled, and we
#  tag the first cause found: turnover > negative play > behind schedule
#  (failed 1st down -> 3rd & 7+) > short-yardage fail > 3rd/4th-down fail.
#  Garbage time removed. Conversion rate is opponent-adjusted.
# =====================================================================
stall_off <- tibble(team = fbs); stall_def <- tibble(team = fbs); sr <- NULL; lg_stall <- list()
if (is.data.frame(raw_plays) && all(c("down", "distance", "yards_gained", "drive_id") %in% names(raw_plays))) {
  has_pn2 <- "play_number" %in% names(raw_plays)
  pp <- raw_plays %>%
    rename(any_of(c(offense_play = "offense", defense_play = "defense"))) %>%
    mutate(pn = if (has_pn2) suppressWarnings(as.numeric(play_number)) else seq_len(n()),
           down = suppressWarnings(as.numeric(down)),
           distance = suppressWarnings(as.numeric(distance)),
           yg = suppressWarnings(as.numeric(yards_gained)),
           mg = abs(as.numeric(offense_score) - as.numeric(defense_score)),
           garb = coalesce((period == 2 & mg > 38) | (period == 3 & mg > 28) | (period == 4 & mg > 22), FALSE)) %>%
    filter(down %in% 1:4, grepl("Rush|Pass|Sack|Interception|Fumble", play_type),
           !grepl("Kickoff|Punt|Field Goal", play_type)) %>%
    mutate(rp = case_when(grepl("Rush", play_type) ~ "Run",
                          grepl("Pass|Sack|Interception", play_type) ~ "Pass", TRUE ~ "Other"),
           to = grepl("Interception|Fumble Recovery \\(Opponent\\)|Fumble Return Touchdown", play_type),
           td = grepl("Passing Touchdown|Rushing Touchdown", play_type),
           neg = !is.na(yg) & yg < 0 & !to) %>%
    group_by(game_id, drive_id) %>% arrange(pn, .by_group = TRUE) %>%
    mutate(series = cumsum(down == 1 | row_number() == 1), last_series = max(series)) %>%
    ungroup()

  sr <- pp %>%
    group_by(game_id, drive_id, series, offense_play, defense_play) %>%
    summarise(converted = any(td) | first(series) < first(last_series),
              gb = any(garb),
              first_rp = first(rp),
              first_ok = if (any(down == 1)) yg[down == 1][1] >= 0.5 * distance[down == 1][1] else NA,
              had_to = any(to), to_rp = if (any(to)) rp[to][1] else NA_character_,
              had_neg = any(neg), neg_rp = if (any(neg)) rp[neg][1] else NA_character_,
              third_dist = if (any(down == 3)) distance[down == 3][1] else NA_real_,
              last_rp = last(rp), last_dist = last(distance),
              .groups = "drop") %>%
    filter(!gb) %>%
    mutate(stall = !converted,
           behind = stall & !had_to & !had_neg & first_ok %in% FALSE & !is.na(third_dist) & third_dist >= 7,
           shortf = stall & !had_to & !had_neg & !behind & !is.na(last_dist) & last_dist <= 3,
           latef  = stall & !had_to & !had_neg & !behind & !shortf,
           stall_to_pass    = as.numeric(stall & had_to & to_rp %in% "Pass"),
           stall_to_run     = as.numeric(stall & had_to & !(to_rp %in% "Pass")),
           stall_neg_pass   = as.numeric(stall & !had_to & had_neg & neg_rp %in% "Pass"),
           stall_neg_run    = as.numeric(stall & !had_to & had_neg & !(neg_rp %in% "Pass")),
           stall_behind_pass = as.numeric(behind & first_rp %in% "Pass"),
           stall_behind_run  = as.numeric(behind & !(first_rp %in% "Pass")),
           stall_short      = as.numeric(shortf),
           stall_late_pass  = as.numeric(latef & last_rp %in% "Pass"),
           stall_late_run   = as.numeric(latef & !(last_rp %in% "Pass")),
           conv = as.numeric(converted))

  stall_keys <- c("stall_to_pass", "stall_to_run", "stall_neg_pass", "stall_neg_run",
                  "stall_behind_pass", "stall_behind_run", "stall_short", "stall_late_pass", "stall_late_run")
  raw_side <- function(tc) sr %>% group_by(team = .data[[tc]]) %>%
    summarise(series_n = n(), series_conv = mean(conv),
              across(all_of(stall_keys), mean), .groups = "drop")
  adj_conv <- adjust(sr, "conv")

  # play-level components
  pc <- pp %>% filter(!garb)
  comp <- function(tc) pc %>% group_by(team = .data[[tc]]) %>%
    summarise(run_neg_rate = mean(neg[rp == "Run"]),
              first_run_sr = mean((yg >= 0.5 * distance)[down == 1 & rp == "Run"], na.rm = TRUE),
              first_pass_sr = mean((yg >= 0.5 * distance)[down == 1 & rp == "Pass"], na.rm = TRUE),
              third_short_conv = mean((yg >= distance | td)[down == 3 & distance <= 3], na.rm = TRUE),
              third_med_conv = mean((yg >= distance | td)[down == 3 & distance >= 4 & distance <= 6], na.rm = TRUE),
              third_long_conv = mean((yg >= distance | td)[down == 3 & distance >= 7], na.rm = TRUE),
              .groups = "drop")
  stall_off <- tibble(team = fbs) %>% left_join(raw_side("offense_play"), by = "team") %>%
    left_join(adj_conv$off %>% rename(adj_series_conv = o), by = "team") %>%
    left_join(comp("offense_play"), by = "team")
  stall_def <- tibble(team = fbs) %>% left_join(raw_side("defense_play"), by = "team") %>%
    left_join(adj_conv$def %>% rename(adj_series_conv = d), by = "team") %>%
    left_join(comp("defense_play"), by = "team")
  lg_stall <- as.list(colMeans(sr[, c("conv", stall_keys)]))
}

STALL_LBL <- c(adj_series_conv = "Series conversion (adj)",
               stall_neg_run = "Stall: run stuffed for loss", stall_neg_pass = "Stall: sack / negative pass",
               stall_behind_run = "Stall: failed 1st-down run", stall_behind_pass = "Stall: failed 1st-down pass",
               stall_short = "Stall: short-yardage fail",
               stall_late_run = "Stall: 3rd/4th-down run fail", stall_late_pass = "Stall: 3rd/4th-down pass fail",
               stall_to_run = "Stall: run turnover", stall_to_pass = "Stall: pass turnover")
sustain_rows <- function(o, d) {
  if (!"adj_series_conv" %in% names(stall_off)) return(data.frame(note = "Stall data not available"))
  keys <- names(STALL_LBL)
  out <- lapply(keys, function(k) {
    hi_off <- k == "adj_series_conv"
    ro <- rank(if (hi_off) -stall_off[[k]] else stall_off[[k]], na.last = "keep", ties.method = "min")
    rd <- rank(if (hi_off) stall_def[[k]] else -stall_def[[k]], na.last = "keep", ties.method = "min")
    io <- match(o, stall_off$team); id <- match(d, stall_def$team)
    if (is.na(io) || is.na(id)) return(NULL)
    data.frame(stat = STALL_LBL[[k]], key = k, offense = stall_off[[k]][io], off_rank = ro[io],
               defense = stall_def[[k]][id], def_rank = rd[id], stringsAsFactors = FALSE)
  })
  x <- do.call(rbind, out)
  if (is.null(x)) return(data.frame(note = "Stall data not available"))
  x$edge <- ifelse(x$off_rank < x$def_rank - 15, paste(o, "O"), ifelse(x$def_rank < x$off_rank - 15, paste(d, "D"), "Even"))
  x
}
sustain_text <- function(rows, o, d) {
  if (!"key" %in% names(rows) || !length(lg_stall)) return("")
  g <- function(k, col) rows[[col]][rows$key == k]
  oc <- g("adj_series_conv", "offense"); dc <- g("adj_series_conv", "defense"); lg <- lg_stall$conv
  if (!length(oc) || is.na(oc) || is.na(dc)) return("")
  pr <- min(0.98, max(0.2, oc + dc - lg))
  call <- if (pr >= lg + 0.03) "should move the ball" else if (pr <= lg - 0.03) "is likely to stall" else "projects about average at sustaining drives"
  out <- sprintf("Moving the ball: %s's offense converts %.0f%% of its series (adjusted, #%d), and %s's defense allows %.0f%% (#%d). Projected against this defense: %.0f%% (FBS average %.0f%%), so %s %s.",
                 o, 100 * oc, as.integer(g("adj_series_conv", "off_rank")), d, 100 * dc,
                 as.integer(g("adj_series_conv", "def_rank")), 100 * pr, 100 * lg, o, call)
  ks <- setdiff(rows$key, "adj_series_conv")
  proj <- sapply(ks, function(k) max(0, g(k, "offense") + g(k, "defense") - lg_stall[[k]]))
  diff <- sapply(ks, function(k) proj[[k]] - lg_stall[[k]])
  top <- names(sort(diff[diff > 0.005], decreasing = TRUE))[seq_len(min(2, sum(diff > 0.005)))]
  if (length(top)) {
    out <- paste(out, sprintf("Biggest stall risks: %s.", oxford(sprintf("%s (projected %.1f%% of series vs %.1f%% FBS average)",
      tolower(sub("^Stall: ", "", STALL_LBL[top])), 100 * proj[top], 100 * unlist(lg_stall[top])))))
  } else out <- paste(out, "No stall type projects above the FBS average.")
  run_k <- grep("_run$", ks, value = TRUE); pass_k <- grep("_pass$", ks, value = TRUE)
  out <- paste(out, sprintf("Run-game stalls project at %.1f%% of series and passing-game stalls at %.1f%%.",
                            100 * sum(proj[run_k]), 100 * sum(proj[pass_k])))
  out
}

# ---------- play-by-play situational splits (down & distance, field zone) ----------
SIT_DD <- c(d1_10 = "1st & 10+", d1_sh = "1st & short/goal", d2_s = "2nd & 1-3", d2_m = "2nd & 4-6",
            d2_l = "2nd & 7-10", d2_xl = "2nd & 11+", d3_s = "3rd/4th & 1-3", d3_m = "3rd/4th & 4-6",
            d3_l = "3rd/4th & 7-10", d3_xl = "3rd/4th & 11+")
SIT_ZN <- c(z1 = "Own 1-24", z2 = "Own 25-49", z3 = "Midfield 50-41", z4 = "Opp 40-21", z5 = "Red zone 20-11", z6 = "Inside 10")
SIT_SD <- c(sd_std = "Standard downs", sd_pass = "Passing downs")   # passing downs = 2nd & 8+, 3rd/4th & 5+
SIT_SUB <- c(runrate = "Run Rate", passrate = "Pass Rate", run_sr = "Run SR%", pass_sr = "Pass SR%", run_epa = "EPA/Rush", pass_epa = "EPA/Dropback")
sitp <- m$gt %>% filter(down %in% 1:4, !is.na(distance), !is.na(yards_to_goal), yards_to_goal > 0) %>%
  mutate(type = ifelse(run_or_pass == "Run", "run", "pass"), run = as.numeric(type == "run"),
         epa = suppressWarnings(as.numeric(ppa)), sr = as.numeric(success), expl = as.numeric(coalesce(as.logical(explosive), FALSE)),
         sd = ifelse((down == 2 & distance >= 8) | (down >= 3 & distance >= 5), "sd_pass", "sd_std"),
         dd = case_when(down == 1 & distance >= 10 ~ "d1_10", down == 1 ~ "d1_sh",
                        down == 2 & distance <= 3 ~ "d2_s", down == 2 & distance <= 6 ~ "d2_m",
                        down == 2 & distance <= 10 ~ "d2_l", down == 2 ~ "d2_xl",
                        distance <= 3 ~ "d3_s", distance <= 6 ~ "d3_m", distance <= 10 ~ "d3_l", TRUE ~ "d3_xl"),
         zn = case_when(yards_to_goal > 75 ~ "z1", yards_to_goal > 50 ~ "z2", yards_to_goal > 40 ~ "z3",
                        yards_to_goal > 20 ~ "z4", yards_to_goal > 10 ~ "z5", TRUE ~ "z6"))
sit_lg <- sitp %>% group_by(type) %>% summarise(l_sr = mean(sr), l_epa = mean(epa, na.rm = TRUE), .groups = "drop")
sit_oq <- sitp %>% group_by(offense_play, type) %>% summarise(o_sr = mean(sr), o_epa = mean(epa, na.rm = TRUE), .groups = "drop")
sit_dq <- sitp %>% group_by(defense_play, type) %>% summarise(d_sr = mean(sr), d_epa = mean(epa, na.rm = TRUE), .groups = "drop")
sitp <- sitp %>% left_join(sit_lg, by = "type") %>% left_join(sit_oq, by = c("offense_play", "type")) %>%
  left_join(sit_dq, by = c("defense_play", "type")) %>%
  mutate(sr_o = sr - (d_sr - l_sr), sr_d = sr - (o_sr - l_sr),       # schedule removed
         epa_o = epa - (d_epa - l_epa), epa_d = epa - (o_epa - l_epa))
SIT_K <- 25   # plays of league average blended into small samples
sit_side <- function(tc, sfx) {
  out <- tibble(team = fbs)
  for (v in c("dd", "zn", "sd")) {
    L <- sitp %>% group_by(k = .data[[v]], type) %>% summarise(ls = mean(sr), le = mean(epa, na.rm = TRUE), .groups = "drop")
    LR <- sitp %>% group_by(k = .data[[v]]) %>% summarise(lr = mean(run), .groups = "drop")
    x <- sitp %>% group_by(team = .data[[tc]], k = .data[[v]], type) %>%
      summarise(n = n(), s = sum(.data[[paste0("sr_", sfx)]]), e = sum(.data[[paste0("epa_", sfx)]], na.rm = TRUE),
                ne = sum(!is.na(.data[[paste0("epa_", sfx)]])), .groups = "drop") %>%
      left_join(L, by = c("k", "type")) %>%
      mutate(sr = (s + SIT_K * ls) / (n + SIT_K), epa = (e + SIT_K * le) / (ne + SIT_K))
    w <- bind_rows(x %>% transmute(team, col = paste0("s_", k, "_", type, "_sr"), value = sr),
                   x %>% transmute(team, col = paste0("s_", k, "_", type, "_epa"), value = epa),
                   sitp %>% group_by(team = .data[[tc]], k = .data[[v]]) %>%
                     summarise(n = n(), r = sum(run), .groups = "drop") %>% left_join(LR, by = "k") %>%
                     transmute(team, col = paste0("s_", k, "_runrate"), value = (r + SIT_K * lr) / (n + SIT_K))) %>%
      tidyr::pivot_wider(names_from = col, values_from = value)
    out <- out %>% left_join(w, by = "team")
  }
  # standard / passing downs: all plays together too (success, EPA, explosive)
  Ls <- sitp %>% group_by(k = sd) %>% summarise(ls = mean(sr), le = mean(epa, na.rm = TRUE), lx = mean(expl), .groups = "drop")
  y <- sitp %>% group_by(team = .data[[tc]], k = sd) %>%
    summarise(n = n(), s = sum(.data[[paste0("sr_", sfx)]]), e = sum(.data[[paste0("epa_", sfx)]], na.rm = TRUE),
              ne = sum(!is.na(.data[[paste0("epa_", sfx)]])), x = sum(expl), .groups = "drop") %>% left_join(Ls, by = "k")
  w2 <- bind_rows(y %>% transmute(team, col = paste0("s_", k, "_all_sr"), value = (s + SIT_K * ls) / (n + SIT_K)),
                  y %>% transmute(team, col = paste0("s_", k, "_all_epa"), value = (e + SIT_K * le) / (ne + SIT_K)),
                  y %>% transmute(team, col = paste0("s_", k, "_all_expl"), value = (x + SIT_K * lx) / (n + SIT_K))) %>%
    tidyr::pivot_wider(names_from = col, values_from = value)
  out %>% left_join(w2, by = "team")
}
sit_off <- sit_side("offense_play", "o"); sit_def <- sit_side("defense_play", "d")
add_passrate <- function(x) { for (cn in grep("_runrate$", names(x), value = TRUE)) x[[sub("_runrate$", "_passrate", cn)]] <- 1 - x[[cn]]; x }
sit_off <- add_passrate(sit_off); sit_def <- add_passrate(sit_def)
# field map: offense vs defense success in each field zone (run, pass, blended by the offense's run rate)
SIT_ZLG <- sitp %>% group_by(k = zn, type) %>% summarise(l = mean(sr), .groups = "drop")
SIT_ZRR <- sitp %>% group_by(k = zn) %>% summarise(lr = mean(run), .groups = "drop")
# zone x down detail from the play-by-play: how each offense does, and what each defense allows, on each down in each zone
zd_p <- sitp %>% mutate(dg = ifelse(down == 1, "1st", ifelse(down == 2, "2nd", "3rd/4th")),
                        yg = suppressWarnings(as.numeric(yards_gained)),
                        tdp = as.numeric(play_type %in% c("Rushing Touchdown", "Passing Touchdown")),
                        conv = as.numeric((!is.na(yg) & yg >= distance) | tdp == 1))
zd_sum <- function(df) df %>% summarise(n = n(), sr = mean(sr), ypp = mean(yg, na.rm = TRUE), conv = mean(conv), td = mean(tdp), .groups = "drop")
ZD_O <- zd_p %>% group_by(team = offense_play, zn, dg, type) %>% zd_sum()
ZD_D <- zd_p %>% group_by(team = defense_play, zn, dg, type) %>% zd_sum()
ZD_L <- zd_p %>% group_by(zn, dg, type) %>% zd_sum()
ZR_O <- zd_p %>% group_by(team = offense_play, zn, dg) %>% summarise(rr = mean(run), n = n(), .groups = "drop")
ZR_D <- zd_p %>% group_by(team = defense_play, zn, dg) %>% summarise(rr = mean(run), n = n(), .groups = "drop")
ZR_L <- zd_p %>% group_by(zn, dg) %>% summarise(rr = mean(run), .groups = "drop")
ZD_K <- 8   # plays of FBS average blended into small samples for the "likely" numbers
zone_downs <- function(o, d, z) lapply(c("1st", "2nd", "3rd/4th"), function(dg) {
  pick <- function(tab, tm, ty) { r <- tab[tab$team == tm & tab$zn == z & tab$dg == dg & tab$type == ty, ]; if (nrow(r)) r[1, ] else NULL }
  one <- function(ty) {
    L <- ZD_L[ZD_L$zn == z & ZD_L$dg == dg & ZD_L$type == ty, ]; if (!nrow(L)) return(NULL)
    O <- pick(ZD_O, o, ty); D <- pick(ZD_D, d, ty)
    sh <- function(x, col) if (is.null(x)) L[[col]] else (x[[col]] * x$n + L[[col]] * ZD_K) / (x$n + ZD_K)
    lk <- function(col) max(0, min(1, sh(O, col) + sh(D, col) - L[[col]]))
    pk <- function(x) if (is.null(x)) list(n = 0L) else list(n = as.integer(x$n), sr = round(x$sr, 3), ypp = round(x$ypp, 1), conv = round(x$conv, 3), td = round(x$td, 3))
    list(o = pk(O), d = pk(D), lg = pk(L), likely = list(sr = round(lk("sr"), 3), conv = round(lk("conv"), 3), td = round(lk("td"), 3)))
  }
  ro <- ZR_O[ZR_O$team == o & ZR_O$zn == z & ZR_O$dg == dg, ]; rd <- ZR_D[ZR_D$team == d & ZR_D$zn == z & ZR_D$dg == dg, ]
  list(down = dg, rr_o = if (nrow(ro)) round(ro$rr, 3) else NA, n_o = if (nrow(ro)) as.integer(ro$n) else 0L,
       rr_d = if (nrow(rd)) round(rd$rr, 3) else NA, rr_l = round(ZR_L$rr[ZR_L$zn == z & ZR_L$dg == dg], 3),
       run = one("run"), pass = one("pass"))
})
fieldmap <- function(o, d) {
  so <- sit_off[sit_off$team == o, ]; sdf <- sit_def[sit_def$team == d, ]
  if (!nrow(so) || !nrow(sdf)) return(NULL)
  lapply(names(SIT_ZN), function(z) {
    one <- function(ty) {
      k <- paste0("s_", z, "_", ty, "_sr"); lg <- SIT_ZLG$l[SIT_ZLG$k == z & SIT_ZLG$type == ty]
      ov <- so[[k]]; dv <- sdf[[k]]
      list(o = round(ov, 4), d = round(dv, 4), exp = round(ov + dv - lg, 4), lg = round(lg, 4),
           orank = as.integer(rank(-sit_off[[k]], ties.method = "min")[sit_off$team == o]),
           drank = as.integer(rank(sit_def[[k]], ties.method = "min")[sit_def$team == d]))
    }
    ru <- one("run"); pa <- one("pass"); rr <- so[[paste0("s_", z, "_runrate")]]; lrr <- SIT_ZRR$lr[SIT_ZRR$k == z]
    ex <- rr * ru$exp + (1 - rr) * pa$exp; lgc <- lrr * ru$lg + (1 - lrr) * pa$lg
    list(zone = unname(SIT_ZN[[z]]), downs = tryCatch(zone_downs(o, d, z), error = function(e) NULL), run_rate = round(rr, 4), d_run_rate = round(sdf[[paste0("s_", z, "_runrate")]], 4), lg_run_rate = round(lrr, 4), exp = round(ex, 4), lg = round(lgc, 4), edge = round(ex - lgc, 4), run = ru, pass = pa)
  })
}

stats_off <- side_table("offense_play", "defense_play", m$off_adj, run_u$off, pass_u$off, "off_", m$def_adj) %>%
  left_join(stall_off %>% select(-any_of("series_n")), by = "team") %>% left_join(sit_off, by = "team") %>% left_join(press_off, by = "team")
stats_def <- side_table("defense_play", "offense_play", m$def_adj, run_u$def, pass_u$def, "def_", m$off_adj) %>%
  left_join(stall_def %>% select(-any_of("series_n")), by = "team") %>% left_join(sit_def, by = "team") %>% left_join(press_def, by = "team")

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
  c("adj_series_conv","Series Conversion % (adj)","Sustain","pct","high"), c("series_conv","Series Conversion %","Sustain","pct","high"),
  c("stall_neg_run","Stalls: Run Stuffed for Loss","Sustain","pct","low"), c("stall_neg_pass","Stalls: Sack / Negative Pass","Sustain","pct","low"),
  c("stall_behind_run","Stalls: Failed 1st-Down Run","Sustain","pct","low"), c("stall_behind_pass","Stalls: Failed 1st-Down Pass","Sustain","pct","low"),
  c("stall_short","Stalls: Short-Yardage Fail","Sustain","pct","low"),
  c("stall_late_run","Stalls: 3rd/4th-Down Run Fail","Sustain","pct","low"), c("stall_late_pass","Stalls: 3rd/4th-Down Pass Fail","Sustain","pct","low"),
  c("stall_to_run","Stalls: Run Turnover","Sustain","pct","low"), c("stall_to_pass","Stalls: Pass Turnover","Sustain","pct","low"),
  c("run_neg_rate","Runs for Loss %","Sustain","pct","low"), c("first_run_sr","1st-Down Run SR%","Sustain","pct","high"),
  c("first_pass_sr","1st-Down Pass SR%","Sustain","pct","high"), c("third_short_conv","3rd & Short Conv % (1-3)","Sustain","pct","high"),
  c("third_med_conv","3rd & Medium Conv % (4-6)","Sustain","pct","high"), c("third_long_conv","3rd & Long Conv % (7+)","Sustain","pct","high"),
  c("adj_pressure","Pressure Rate (adj, sacks + hurries)","Pressure","pct","low"), c("pressure_rate","Pressure Rate","Pressure","pct","low"),
  c("hurry_rate","QB Hurry Rate","Pressure","pct","low"), c("sack_per_pressure","Pressures That Become Sacks","Pressure","pct","low"),
  c("sos","Strength Faced (#1 = toughest)","Schedule","epa","low")
)
catalog <- do.call(rbind, lapply(cat_rows, function(r)
  data.frame(key = r[1], label = r[2], group = r[3], fmt = r[4], good_off = r[5], stringsAsFactors = FALSE)))
catalog$sit <- NA_character_; catalog$sub <- NA_character_
SIT_SUB_SD <- c(all_sr = "SR%", all_epa = "EPA/Play", all_expl = "Explosive %", SIT_SUB)
sit_cat <- do.call(rbind, lapply(list(list(SIT_SD, "Standard / passing downs", SIT_SUB_SD), list(SIT_DD, "Down & distance", SIT_SUB),
                                      list(SIT_ZN, "Field zone", SIT_SUB)), function(v)
  do.call(rbind, lapply(names(v[[1]]), function(k) do.call(rbind, lapply(names(v[[3]]), function(su)
    data.frame(key = paste0("s_", k, "_", su), label = paste0(v[[1]][[k]], ": ", v[[3]][[su]]), group = v[[2]],
               fmt = ifelse(grepl("epa", su), "epa", "pct"), good_off = ifelse(su %in% c("runrate", "passrate"), "none", "high"),
               sit = v[[1]][[k]], sub = v[[3]][[su]], stringsAsFactors = FALSE)))))))
catalog <- rbind(catalog, sit_cat)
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

# =====================================================================
# Team trends: what opponents a team struggles against, and what breaks
# down in its bad games. Current season only.
#  - Each game is graded vs EXPECTATION (team rating + opponent rating),
#    so "played a better team" is removed; what's left is the pattern.
#  - Opponent traits are correlated with that over/under-performance.
#  - Small samples (~10-12 games): shown as patterns, not proof.
# =====================================================================
DEF_TRAITS <- list(  # key, sign (+1 = higher value is a tougher defense), phrase, opposite phrase
  list("adj_rush_epa", -1, "stop the run", "are soft against the run"),
  list("adj_pass_epa", -1, "defend the pass well", "are weak against the pass"),
  list("havoc_total", 1, "create a lot of havoc", "create little havoc"),
  list("stuff_rate", 1, "stuff runs at the line", "rarely stuff runs"),
  list("sack_rate", 1, "get sacks", "rarely get sacks"),
  list("explosive", -1, "limit explosive plays", "give up explosive plays"),
  list("adj_series_conv", -1, "get off the field", "let offenses sustain drives"),
  list("third_long_conv", -1, "stop 3rd and long", "allow 3rd-and-long conversions"),
  list("line_yds", -1, "win at the line of scrimmage", "lose at the line of scrimmage"))
OFF_TRAITS <- list(  # +1 = higher value is a tougher offense to face
  list("adj_rush_epa", 1, "run the ball well", "struggle to run"),
  list("adj_pass_epa", 1, "pass efficiently", "pass poorly"),
  list("explosive", 1, "hit explosive plays", "rarely hit big plays"),
  list("adj_series_conv", 1, "sustain drives", "stall often"),
  list("pass_rate", 1, "throw a lot", "run a lot"),
  list("sack_rate", -1, "protect the quarterback", "give up sacks"),
  list("havoc_total", -1, "avoid negative plays", "allow lots of negative plays"),
  list("plays_pg", 1, "play fast", "play slow"))
trait_z <- function(tbl, traits) {
  out <- tibble(team = tbl$team)
  for (t in traits) {
    k <- t[[1]]
    if (!k %in% names(tbl)) next
    v <- as.numeric(tbl[[k]]); z <- (v - mean(v, na.rm = TRUE)) / sd(v, na.rm = TRUE)
    out[[paste0("z_", k)]] <- t[[2]] * z
  }
  out
}
TZ_DEF <- trait_z(stats_def %>% filter(team %in% fbs), DEF_TRAITS)
TZ_OFF <- trait_z(stats_off %>% filter(team %in% fbs), OFF_TRAITS)

gperf <- m$gt %>%
  mutate(game_id = as.character(game_id)) %>%
  group_by(game_id, offense_play, defense_play) %>%
  summarise(plays = n(), epa = mean(ppa, na.rm = TRUE), sr = mean(success, na.rm = TRUE),
            expl = mean(explosive, na.rm = TRUE),
            run_sr = mean(success[run_or_pass == "Run"], na.rm = TRUE),
            pass_sr = mean(success[run_or_pass == "Pass"], na.rm = TRUE),
            pass_rate = mean(run_or_pass == "Pass"),
            sack = mean(grepl("Sack", play_type)[run_or_pass == "Pass"]),
            stuff = mean((yards_gained <= 0)[run_or_pass == "Run"], na.rm = TRUE),
            tos = sum(grepl("Interception|Fumble Recovery \\(Opponent\\)|Fumble Return Touchdown", play_type)),
            third_dist = mean(distance[down == 3], na.rm = TRUE),
            .groups = "drop") %>%
  filter(plays >= 25, offense_play %in% fbs, defense_play %in% fbs)
if (!is.null(sr)) {
  gperf <- gperf %>% left_join(
    sr %>% mutate(game_id = as.character(game_id)) %>%
      group_by(game_id, offense_play) %>% summarise(conv = mean(conv), .groups = "drop"),
    by = c("game_id", "offense_play"))
}
lg_epa <- mean(m$gt$ppa, na.rm = TRUE)
oadj <- setNames(m$off_adj$adj_ppa, m$off_adj$team); dadj <- setNames(m$def_adj$adj_ppa, m$def_adj$team)
gperf <- gperf %>%
  mutate(expected = oadj[offense_play] + dadj[defense_play] - lg_epa,
         resid = epa - expected) %>%
  left_join(glog %>% select(game_id, offense_play = team, pts), by = c("game_id", "offense_play"))

MARKERS <- list(c("conv", "series conversion", "pct"), c("sr", "success rate", "pct"),
                c("run_sr", "run success rate", "pct"), c("pass_sr", "pass success rate", "pct"),
                c("sack", "sack rate", "pct"), c("stuff", "runs stuffed at or behind the line", "pct"),
                c("expl", "explosive-play rate", "pct"), c("tos", "turnovers per game", "num"),
                c("third_dist", "average 3rd-down distance", "num"), c("pass_rate", "pass rate", "pct"))
mk_sd <- sapply(MARKERS, function(x) if (x[1] %in% names(gperf)) sd(gperf[[x[1]]], na.rm = TRUE) else NA)
fmt_m <- function(v, f) if (is.na(v)) "n/a" else if (f == "pct") sprintf("%.0f%%", 100 * v) else sprintf("%.1f", v)

team_trend <- function(t, side) {
  if (side == "off") { g <- gperf %>% filter(offense_play == t) %>% mutate(opp = defense_play, y = resid); TZ <- TZ_DEF; TR <- DEF_TRAITS }
  else { g <- gperf %>% filter(defense_play == t) %>% mutate(opp = offense_play, y = -resid); TZ <- TZ_OFF; TR <- OFF_TRAITS }
  g <- g %>% filter(!is.na(y))
  if (nrow(g) < 5) return(NULL)
  g <- g %>% left_join(TZ, by = c("opp" = "team"))
  traits <- do.call(rbind, lapply(TR, function(tr) {
    k <- tr[[1]]; zk <- paste0("z_", k)
    if (!zk %in% names(g)) return(NULL)
    ok <- !is.na(g[[zk]]) & !is.na(g$y)
    if (sum(ok) < 6 || sd(g[[zk]][ok]) == 0) return(NULL)
    r <- suppressWarnings(cor(g[[zk]][ok], g$y[ok]))
    slope <- unname(coef(lm(g$y[ok] ~ g[[zk]][ok]))[2])
    data.frame(key = k, r = r, slope = slope, n = sum(ok),
               phrase = if (r < 0) tr[[3]] else tr[[4]], stringsAsFactors = FALSE)
  }))
  sig <- if (is.null(traits)) NULL else traits[abs(traits$r) >= 0.45, , drop = FALSE]
  if (!is.null(sig) && nrow(sig)) sig <- sig[order(-abs(sig$r)), , drop = FALSE]
  better <- g %>% filter(y > 0); worse <- g %>% filter(y <= 0)
  markers <- NULL
  if (nrow(better) >= 2 && nrow(worse) >= 2) {
    markers <- do.call(rbind, lapply(seq_along(MARKERS), function(i) {
      k <- MARKERS[[i]][1]; if (!k %in% names(g)) return(NULL)
      b <- mean(better[[k]], na.rm = TRUE); w <- mean(worse[[k]], na.rm = TRUE)
      if (!is.finite(b) || !is.finite(w) || !is.finite(mk_sd[i]) || mk_sd[i] == 0) return(NULL)
      data.frame(key = k, label = MARKERS[[i]][2], fmt = MARKERS[[i]][3], better = b, worse = w,
                 d = abs(w - b) / mk_sd[i], stringsAsFactors = FALSE)
    }))
    if (!is.null(markers)) markers <- head(markers[order(-markers$d), ], 3)
  }
  list(g = g, traits = traits, sig = sig, markers = markers)
}
game_list <- function(g, n = 3, top = TRUE) {
  g <- g[order(if (top) -g$y else g$y), ][seq_len(min(n, nrow(g))), ]
  paste(sprintf("%s (%s pts, %+.2f EPA/play vs expected)", g$opp,
                ifelse(is.na(g$pts), "?", as.character(as.integer(g$pts))), g$y), collapse = ", ")
}
trend_text <- function(t, side, opp = NULL) {
  tr <- team_trend(t, side)
  if (is.null(tr)) return("")
  unit <- if (side == "off") "offense" else "defense"
  vs <- if (side == "off") "defenses" else "offenses"
  out <- sprintf("%s's %s (%d FBS games, graded against what the ratings expected). Best games: %s. Worst games: %s.",
                 t, unit, nrow(tr$g), game_list(tr$g, top = TRUE), game_list(tr$g, top = FALSE))
  if (!is.null(tr$sig) && nrow(tr$sig)) {
    out <- paste(out, sprintf("It has played worst against %s that %s.", vs,
      oxford(sprintf("%s (r = %.2f)", tr$sig$phrase, -abs(tr$sig$r)))))
  } else out <- paste(out, sprintf("No single trait of opposing %s separates its good and bad games clearly yet.", vs))
  if (!is.null(tr$markers) && nrow(tr$markers)) {
    who <- if (side == "off") "" else " opponents'"
    out <- paste(out, sprintf("In its worse games,%s %s.", who, oxford(sprintf("%s was %s vs %s in its better games",
      tr$markers$label, mapply(fmt_m, tr$markers$worse, tr$markers$fmt), mapply(fmt_m, tr$markers$better, tr$markers$fmt)))))
  }
  if (!is.null(opp)) {
    TZ <- if (side == "off") TZ_DEF else TZ_OFF
    oz <- TZ[TZ$team == opp, ]
    if (nrow(oz) && !is.null(tr$sig) && nrow(tr$sig)) {
      zs <- sapply(tr$sig$key, function(k) oz[[paste0("z_", k)]])
      shift <- mean(tr$sig$slope * zs, na.rm = TRUE)
      hits <- sum((tr$sig$r < 0 & zs > 0.5) | (tr$sig$r > 0 & zs < -0.5), na.rm = TRUE)
      fit <- if (shift <= -0.03) sprintf("%s matches its struggle profile", opp) else
             if (shift >= 0.03) sprintf("%s does not match its struggle profile (it tends to play well against this type)", opp) else
             sprintf("%s is a neutral fit for these patterns", opp)
      out <- paste(out, sprintf("This week: %s, fitting %d of %d struggle traits (about %+.2f EPA/play vs what the ratings expect).",
                                fit, hits, nrow(tr$sig), if (side == "off") shift else -shift))
    }
    Z <- if (side == "off") DEFZ else OFFZ
    g <- tr$g
    g$dist <- vapply(g$opp, function(x) pdist(Z, x, opp), numeric(1))
    g <- g[!is.na(g$dist) & g$opp != opp, ]
    if (nrow(g)) {
      g <- g[order(g$dist), ][seq_len(min(3, nrow(g))), ]
      out <- paste(out, sprintf("Most similar %s it has faced: %s.", if (side == "off") "defenses" else "offenses",
        paste(sprintf("%s (%s pts, %+.2f vs expected)", g$opp,
                      ifelse(is.na(g$pts), "?", as.character(as.integer(g$pts))), g$y), collapse = ", ")))
    }
  }
  out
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
    apr <- tryCatch(press_rows(a, h), error = function(e) data.frame()); hpr <- tryCatch(press_rows(h, a), error = function(e) data.frame())
    as_ <- tryCatch(sustain_rows(a, h), error = function(e) data.frame(note = "Stall data not available"))
    hs_ <- tryCatch(sustain_rows(h, a), error = function(e) data.frame(note = "Stall data not available"))
    pj <- tryCatch(project_game(a, h, g$game_id[i],
                                if ("spread" %in% names(g)) g$spread[i] else NA,
                                if ("over_under" %in% names(g)) g$over_under[i] else NA),
                   error = function(e) { message("Projection skipped for ", a, " at ", h, ": ", conditionMessage(e)); NULL })
    list(away = a, home = h, game_id = as.character(g$game_id[i]),
         projection = if (is.null(pj)) NULL else lapply(pj, function(v) if (is.numeric(v)) round(v, 2) else v),
         pressure = list(away_proj = round(tryCatch(press_proj(apr), error = function(e) NA_real_), 4),
                         home_proj = round(tryCatch(press_proj(hpr), error = function(e) NA_real_), 4),
                         fbs_avg = round(lgpr, 4)),
         writeup  = list(away = side_text(ao, a, h),
                         home = side_text(ho, h, a),
                         away_run  = unit_text(ar, a, h, "Run"),
                         away_pass = unit_text(ap, a, h, "Pass"),
                         home_run  = unit_text(hr, h, a, "Run"),
                         home_pass = unit_text(hp, h, a, "Pass"),
                         away_pressure = tryCatch(pressure_text(apr, a, h), error = function(e) ""),
                         home_pressure = tryCatch(pressure_text(hpr, h, a), error = function(e) ""),
                         away_havoc = havoc_text(ah, a, h),
                         home_havoc = havoc_text(hh, h, a),
                         away_sustain = tryCatch(sustain_text(as_, a, h), error = function(e) ""),
                         home_sustain = tryCatch(sustain_text(hs_, h, a), error = function(e) ""),
                         away_off_trend = tryCatch(trend_text(a, "off", h), error = function(e) ""),
                         home_def_trend = tryCatch(trend_text(h, "def", a), error = function(e) ""),
                         home_off_trend = tryCatch(trend_text(h, "off", a), error = function(e) ""),
                         away_def_trend = tryCatch(trend_text(a, "def", h), error = function(e) ""),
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
         away_havoc = r4(ah), home_havoc = r4(hh),
         away_pressure = if (nrow(apr)) r4(apr) else NULL, home_pressure = if (nrow(hpr)) r4(hpr) else NULL,
         away_sustain = r4(as_), home_sustain = r4(hs_),
         fieldmap = list(away = tryCatch(fieldmap(a, h), error = function(e) NULL), home = tryCatch(fieldmap(h, a), error = function(e) NULL)))
  })
}
wj(slate, "slate.json")

# Team-profile trends for every FBS team
trends <- lapply(fbs, function(t) list(team = t,
  off = tryCatch(trend_text(t, "off"), error = function(e) ""),
  def = tryCatch(trend_text(t, "def"), error = function(e) "")))
wj(trends, "trends.json")

# ---- Play-calling tendencies (neutral = 1st/2nd down, within 14, Q1-3) ----
tdp <- m$gt %>%
  filter(offense_play %in% fbs, defense_play %in% fbs) %>%
  left_join(m$d_split %>% select(team, rush_d_rank, pass_d_rank), by = c("defense_play" = "team")) %>%
  mutate(margin = offense_score - defense_score,
         neutral = down %in% 1:2 & abs(margin) <= 14 & period <= 3,
         pass = run_or_pass == "Pass",
         strong_run = rush_d_rank <= 60, strong_pass = pass_d_rank <= 60)
tsum <- function(d) list(
  games = n_distinct(d$game_id),
  neutral_pass = mean(d$pass[d$neutral]),
  run_epa = mean(d$ppa[!d$pass], na.rm = TRUE),
  pass_epa = mean(d$ppa[d$pass], na.rm = TRUE))
nz <- function(v) if (length(v) && is.finite(v)) round(v, 3) else NULL
tend <- lapply(fbs, function(t) {
  d <- tdp[tdp$offense_play == t, ]
  if (nrow(d) < 100) return(list(team = t))
  sr <- tsum(d[d$strong_run %in% TRUE, ]); wr <- tsum(d[d$strong_run %in% FALSE, ])
  sp <- tsum(d[d$strong_pass %in% TRUE, ]); wp <- tsum(d[d$strong_pass %in% FALSE, ])
  r <- function(x) lapply(x, nz)
  list(team = t,
       neutral_pass = nz(mean(d$pass[d$neutral])),
       trailing = nz(mean(d$pass[d$margin <= -8 & d$down %in% 1:2])),
       leading = nz(mean(d$pass[d$margin >= 8 & d$down %in% 1:2])),
       second_long = nz(mean(d$pass[d$down == 2 & d$distance >= 7])),
       third_short_run = nz(mean(!d$pass[d$down == 3 & d$distance <= 2])),
       strong_run = r(sr), weak_run = r(wr), strong_pass = r(sp), weak_pass = r(wp))
})
wj(tend, "tendencies.json")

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
              logo = if (!is.na(logo_col)) as.character(.data[[logo_col]]) else NA_character_,
              conf = if ("conference" %in% names(ti)) as.character(conference) else NA_character_)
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

# ---- Player props (RB rushing yards, QB passing yards) ----
props_file <- c("props_site.R", "scripts/props_site.R"); props_file <- props_file[file.exists(props_file)][1]
if (!is.na(props_file)) tryCatch(source(props_file), error = function(e) message("Props skipped: ", conditionMessage(e))) else message("Props skipped: props_site.R not found")

# ---- Full game breakdowns (NFL-breakdown format) ----
bd_file <- c("breakdown_site.R", "scripts/breakdown_site.R"); bd_file <- bd_file[file.exists(bd_file)][1]
if (!is.na(bd_file)) tryCatch(source(bd_file), error = function(e) message("Breakdowns skipped: ", conditionMessage(e))) else message("Breakdowns skipped: breakdown_site.R not found")
