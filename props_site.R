# =====================================================================
# The Composite - PLAYER PROPS for the website (sourced at the end of build_site.R)
# RB rushing yards + QB passing yards, the model that won this season's tests:
#   projection = player's season average + what the opponent's key stats add
#   RB stats: Rush Yards/Game, Early-Down EPA/Rush, Standard-Downs EPA/Rush,
#             Yards/Carry, Adj EPA/Rush, Adj Rush Success % (all allowed)
#   QB stats: Pass Yards/Game, Adj Pass Success %, Adj EPA/Dropback (allowed)
# Weights are fit on this season's games, using each opponent's stats as of
# that week. Writes data/props.json. Book lines (optional): prop_lines.csv
# in the repo with columns player, prop (rush/pass), line.
# =====================================================================
suppressPackageStartupMessages({ library(dplyr); library(tidyr) })
pnum <- function(x) suppressWarnings(as.numeric(x))
PYR <- m$year; PNW <- next_week
pweeks <- sort(unique(m$gt$week)); pweeks <- pweeks[pweeks < PNW]

# ---------- 1) player box scores ----------
pull_box <- function(cat) bind_rows(lapply(pweeks, function(w) {
  x <- safe(cfbd_game_player_stats(year = PYR, week = w, category = cat))
  if (is.data.frame(x) && nrow(x)) { x$week <- w; x } else NULL
}))
B_r <- pull_box("rushing"); B_p <- pull_box("passing")
pcol <- function(x, pats) { for (p in pats) { k <- grep(p, names(x), ignore.case = TRUE, value = TRUE); if (length(k)) return(k[1]) }; NA_character_ }
pneed <- function(x, pats, what) { k <- pcol(x, pats); if (is.na(k)) stop("props: can't find ", what); x[[k]] }
pbase <- function(x) tibble(game_id = as.character(pneed(x, c("^game_id$", "^id$", "game"), "game id")), week = x$week,
                            team = as.character(pneed(x, c("^team$", "^school$"), "team")),
                            player = as.character(pneed(x, c("athlete_name", "^name$", "player"), "player")),
                            pid = as.character(pneed(x, c("athlete_id", "player_id"), "player id")))
RB0 <- pbase(B_r) %>% mutate(vol = pnum(pneed(B_r, c("rush.*car", "car"), "carries")), yds = pnum(pneed(B_r, c("rush.*yds", "yds", "yards"), "rush yards")))
ca_k <- pcol(B_p, c("c_att", "completions.*att", "c/att", "catt", "comp.*att"))
if (is.na(ca_k)) for (nm in names(B_p)) { v <- head(na.omit(as.character(B_p[[nm]])), 50); if (length(v) && mean(grepl("^[0-9]+/[0-9]+$", v)) > 0.8) { ca_k <- nm; break } }
att_v <- if (!is.na(ca_k)) pnum(sub(".*/", "", as.character(B_p[[ca_k]]))) else pnum(pneed(B_p, c("pass.*att", "^attempts$", "att$"), "attempts"))
QB0 <- pbase(B_p) %>% mutate(vol = att_v, yds = pnum(pneed(B_p, c("pass.*yds", "yds", "yards"), "pass yards")))
clean <- function(d) d %>% filter(!grepl("^team$", player, ignore.case = TRUE), !is.na(pid), !grepl("^-", pid), !is.na(yds), vol >= 1)
RB0 <- clean(RB0); QB0 <- clean(QB0)
gt_ <- bind_rows(RB0 %>% distinct(game_id, team), QB0 %>% distinct(game_id, team)) %>% distinct()
opp_ <- gt_ %>% inner_join(gt_, by = "game_id", suffix = c("", "_o"), relationship = "many-to-many") %>% filter(team != team_o) %>% distinct(game_id, team, opp = team_o)
RB0 <- RB0 %>% inner_join(opp_, by = c("game_id", "team")) %>% filter(team %in% fbs)
QB0 <- QB0 %>% inner_join(opp_, by = c("game_id", "team")) %>% filter(team %in% fbs)
qb_ids <- unique(QB0$pid[QB0$vol >= 10])
RBX <- RB0 %>% filter(!pid %in% qb_ids)
dgr_ <- RB0 %>% group_by(week, offense_play = team, defense_play = opp, game_id) %>% summarise(car = sum(vol), yds = sum(yds), .groups = "drop") %>% filter(defense_play %in% fbs)
dgp_ <- QB0 %>% group_by(week, offense_play = team, defense_play = opp, game_id) %>% summarise(att = sum(vol), yds = sum(yds), .groups = "drop") %>% filter(defense_play %in% fbs)
message("Props: ", nrow(RBX), " RB games, ", nrow(QB0), " QB games")

# ---------- 2) opponent stats as of any week ----------
SPL <- m$gt %>% filter(offense_play %in% fbs, defense_play %in% fbs, down %in% 1:4, !is.na(run_or_pass)) %>%
  transmute(week, offense_play, defense_play, run = run_or_pass == "Run", dn = down, dist = distance,
            epa = pnum(ppa), succ = as.numeric(success), std = !((down == 2 & distance >= 8) | (down >= 3 & distance >= 5)))
RK <- c(r_yds_g = "Rush yards/game allowed", r_early_epa = "Early-down EPA/rush allowed", r_std_epa = "Standard-downs EPA/rush allowed",
        r_ypc = "Yards/carry allowed", r_adj_epa = "Adj EPA/rush allowed", r_adj_sr = "Adj rush success allowed")
PK <- c(p_yds_g = "Pass yards/game allowed", p_adj_sr = "Adj pass success allowed", p_adj_epa = "Adj EPA/dropback allowed")
FMT <- c(r_yds_g = "num1", r_early_epa = "epa", r_std_epa = "epa", r_ypc = "num2", r_adj_epa = "epa", r_adj_sr = "pct",
         p_yds_g = "num1", p_adj_sr = "pct", p_adj_epa = "epa")
pfeat <- function(W) {
  P <- SPL[SPL$week < W, ]; pr <- P[P$run, ]; ps <- P[!P$run, ]
  gr <- dgr_[dgr_$week < W, ]; gp <- dgp_[dgp_$week < W, ]
  mn <- function(d, v, nm) d %>% group_by(team = defense_play) %>% summarise(!!nm := mean(.data[[v]], na.rm = TRUE), .groups = "drop")
  ad <- function(d, v, nm) { x <- adjust(d, v)$def; names(x)[names(x) == "d"] <- nm; x[, c("team", nm)] }
  tibble(team = fbs) %>%
    left_join(mn(gr, "yds", "r_yds_g"), by = "team") %>% left_join(mn(pr[pr$dn <= 2, ], "epa", "r_early_epa"), by = "team") %>%
    left_join(mn(pr[pr$std, ], "epa", "r_std_epa"), by = "team") %>%
    left_join(gr %>% group_by(team = defense_play) %>% summarise(r_ypc = sum(yds) / sum(car), .groups = "drop"), by = "team") %>%
    left_join(ad(pr, "epa", "r_adj_epa"), by = "team") %>% left_join(ad(pr, "succ", "r_adj_sr"), by = "team") %>%
    left_join(mn(gp, "yds", "p_yds_g"), by = "team") %>% left_join(ad(ps, "succ", "p_adj_sr"), by = "team") %>%
    left_join(ad(ps, "epa", "p_adj_epa"), by = "team")
}
zf <- function(Fw) { for (k in c(names(RK), names(PK))) { v <- Fw[[k]]; z <- (v - mean(v, na.rm = TRUE)) / sd(v, na.rm = TRUE); z[is.na(z)] <- 0; Fw[[paste0("z_", k)]] <- z }; Fw }

# ---------- 3) training rows, walk-forward check, final fit ----------
SETS_ <- list(rush = list(L = RBX, thr = 8, z = paste0("z_", names(RK))), pass = list(L = QB0, thr = 15, z = paste0("z_", names(PK))))
TRN <- list(rush = list(), pass = list())
for (W in pweeks[pweeks >= 4]) {
  Fz <- zf(pfeat(W))
  for (kind in names(SETS_)) {
    S <- SETS_[[kind]]; L <- S$L
    pri <- L[L$week < W, ] %>% group_by(pid) %>% summarise(n = n(), v = mean(vol), avg = mean(yds), .groups = "drop") %>% filter(n >= 3, v >= S$thr)
    nw <- L[L$week == W & L$pid %in% pri$pid & L$opp %in% fbs, ]; if (kind == "pass") nw <- nw[nw$vol >= 5, ]
    if (!nrow(nw)) next
    nw$avg <- pri$avg[match(nw$pid, pri$pid)]; nw$over <- nw$yds - nw$avg
    TRN[[kind]][[length(TRN[[kind]]) + 1]] <- cbind(nw, as.data.frame(Fz[match(nw$opp, Fz$team), S$z]))
  }
}
BT_ <- list(); FIT_ <- list()
for (kind in names(SETS_)) {
  D <- bind_rows(TRN[[kind]]); z <- SETS_[[kind]]$z; fo <- reformulate(z, "over")
  e_m <- c(); e_a <- c(); e_r <- c()
  for (W in sort(unique(D$week))) {
    tr <- D[D$week < W, ]; te <- D[D$week == W, ]; if (nrow(tr) < 150 || !nrow(te)) next
    rr_ <- te$yds - (te$avg + predict(lm(fo, data = tr), newdata = te))
    e_m <- c(e_m, abs(rr_)); e_a <- c(e_a, abs(te$avg - te$yds)); e_r <- c(e_r, rr_)
  }
  BT_[[kind]] <- list(games = length(e_m), model_miss = round(mean(e_m), 1), avg_miss = round(mean(e_a), 1), sd = round(sd(e_r), 1))
  FIT_[[kind]] <- lm(fo, data = D)
}

# ---------- 4) optional enriched context (run direction, air yards, YAC) ----------
ENR <- tryCatch({
  key <- Sys.getenv("CFBD_API_KEY")
  get1 <- function(path, w) {
    r <- httr::GET(paste0("https://api.collegefootballdata.com", path), query = list(year = PYR, week = w, seasonType = "regular"),
                   httr::add_headers(Authorization = paste("Bearer", key)))
    if (httr::status_code(r) != 200) return(NULL)
    x <- jsonlite::fromJSON(httr::content(r, "text", encoding = "UTF-8"), flatten = TRUE); if (is.data.frame(x) && nrow(x)) x else NULL
  }
  list(pass = bind_rows(lapply(pweeks, function(w) get1("/passing/plays", w))), rush = bind_rows(lapply(pweeks, function(w) get1("/rushing/plays", w))))
}, error = function(e) { message("Props: enriched data skipped: ", conditionMessage(e)); NULL })
eg <- function(d, nm) if (!is.null(d) && nm %in% names(d)) d[[nm]] else rep(NA, if (is.null(d)) 0 else nrow(d))
ERU <- if (!is.null(ENR) && NROW(ENR$rush)) tibble(off = eg(ENR$rush, "offense"), def = eg(ENR$rush, "defense"), pid = as.character(eg(ENR$rush, "rusherId")),
  name = eg(ENR$rush, "rusher"), dir = tolower(as.character(eg(ENR$rush, "rushDirection"))),
  yds = pnum(coalesce(pnum(eg(ENR$rush, "rusherYards")), pnum(eg(ENR$rush, "rushingYards")))), succ = pnum(eg(ENR$rush, "success")),
  drop = eg(ENR$rush, "isSack") %in% TRUE | eg(ENR$rush, "isKneel") %in% TRUE | eg(ENR$rush, "isTeamRush") %in% TRUE) %>%
  filter(!drop, dir %in% c("left", "middle", "right"), !is.na(yds)) %>% mutate(inside = dir == "middle") else NULL
EPA_ <- if (!is.null(ENR) && NROW(ENR$pass)) tibble(off = eg(ENR$pass, "offense"), def = eg(ENR$pass, "defense"), pid = as.character(eg(ENR$pass, "passerId")),
  name = eg(ENR$pass, "passer"), air = pnum(eg(ENR$pass, "airYards")), yac = pnum(eg(ENR$pass, "yardsAfterCatch")), tot = pnum(eg(ENR$pass, "totalYards")),
  out = tolower(as.character(eg(ENR$pass, "outcome")))) %>% mutate(comp = grepl("complet", out) & !grepl("incomplet", out)) else NULL
rk1 <- function(v, t, teams) { r <- rank(v, na.last = "keep", ties.method = "min"); r[match(t, teams)] }
def_ctx <- function(kind, t) {
  if (kind == "rush" && !is.null(ERU)) {
    d <- ERU %>% filter(def %in% fbs) %>% group_by(team = def) %>%
      summarise(i_y = mean(yds[inside]), o_y = mean(yds[!inside]), i_s = mean(succ[inside], na.rm = TRUE), o_s = mean(succ[!inside], na.rm = TRUE), .groups = "drop")
    x <- d[d$team == t, ]; if (!nrow(x)) return(NULL)
    sprintf("%s allows %.1f yards a carry inside (#%d) with %.0f%% success (#%d), and %.1f outside (#%d) with %.0f%% success (#%d).",
            t, x$i_y, rk1(d$i_y, t, d$team), 100 * x$i_s, rk1(d$i_s, t, d$team), x$o_y, rk1(d$o_y, t, d$team), 100 * x$o_s, rk1(d$o_s, t, d$team))
  } else if (kind == "pass" && !is.null(EPA_)) {
    d <- EPA_ %>% filter(def %in% fbs) %>% group_by(team = def) %>%
      summarise(yac = mean(yac[comp], na.rm = TRUE), air = mean(air, na.rm = TRUE), .groups = "drop")
    x <- d[d$team == t, ]; if (!nrow(x)) return(NULL)
    sprintf("%s allows %.1f yards after the catch per completion (#%d) and %.1f air yards per attempt (#%d).",
            t, x$yac, rk1(d$yac, t, d$team), x$air, rk1(d$air, t, d$team))
  } else NULL
}
ply_ctx <- function(kind, pid, name, team) {
  if (kind == "rush" && !is.null(ERU)) {
    r <- ERU[ERU$off == team & (ERU$pid == pid | ERU$name == name), ]; if (nrow(r) < 15) return(NULL)
    sprintf("%s runs outside on %.0f%% of carries: %.1f yards a carry inside (%d carries), %.1f outside (%d).",
            name, 100 * mean(!r$inside), mean(r$yds[r$inside]), sum(r$inside), mean(r$yds[!r$inside]), sum(!r$inside))
  } else if (kind == "pass" && !is.null(EPA_)) {
    q <- EPA_[EPA_$off == team & (EPA_$pid == pid | EPA_$name == name), ]; if (nrow(q) < 30) return(NULL)
    sprintf("%.0f%% of %s's completion yards come after the catch; average throw travels %.1f yards in the air.",
            100 * sum(q$yac[q$comp], na.rm = TRUE) / sum(q$tot[q$comp & !is.na(q$yac)], na.rm = TRUE), name, mean(q$air, na.rm = TRUE))
  } else NULL
}

# ---------- 5) this week's players ----------
# ---- book lines: The Odds API (secret ODDS_API_KEY), then prop_lines.csv overrides ----
nkey <- function(x) gsub("[^a-z]", "", tolower(sub(" (Jr\\.?|Sr\\.?|II|III|IV|V)$", "", x)))
odds_lines <- function(games) {
  key <- Sys.getenv("ODDS_API_KEY"); if (!nzchar(key) || !nrow(games)) return(NULL)
  base <- "https://api.the-odds-api.com/v4/sports/americanfootball_ncaaf"
  r <- httr::GET(paste0(base, "/events"), query = list(apiKey = key))
  if (httr::status_code(r) != 200) { message("Odds API events: HTTP ", httr::status_code(r)); return(NULL) }
  E <- jsonlite::fromJSON(httr::content(r, "text", encoding = "UTF-8"), simplifyVector = FALSE)
  to_cfbd <- function(nm) { c_ <- fbs[nm == fbs | startsWith(nm, paste0(fbs, " "))]; if (length(c_)) c_[which.max(nchar(c_))] else NA }
  out <- list()
  for (e in E) {
    hrs <- as.numeric(difftime(as.POSIXct(e$commence_time, format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"), Sys.time(), units = "hours"))
    if (is.na(hrs) || hrs < 0 || hrs > 24 * as.numeric(Sys.getenv("ODDS_DAYS_AHEAD", "4"))) next   # saves credits: only games in the next 4 days
    h <- to_cfbd(e$home_team); a <- to_cfbd(e$away_team)
    if (is.na(h) || is.na(a) || !any((games$home == h & games$away == a) | (games$home == a & games$away == h))) next
    rr <- httr::GET(paste0(base, "/events/", e$id, "/odds"),
                    query = list(apiKey = key, regions = "us", markets = "player_rush_yds,player_pass_yds", oddsFormat = "american"))
    if (httr::status_code(rr) != 200) { message("Odds API ", a, " at ", h, ": HTTP ", httr::status_code(rr)); next }
    message("Odds API ", a, " at ", h, " | credits left: ", httr::headers(rr)[["x-requests-remaining"]])
    O <- jsonlite::fromJSON(httr::content(rr, "text", encoding = "UTF-8"), simplifyVector = FALSE)
    for (bk in O$bookmakers) for (mk in bk$markets) for (oc in mk$outcomes) {
      if (is.null(oc$point) || is.null(oc$description)) next
      out[[length(out) + 1]] <- data.frame(player = oc$description, prop = ifelse(mk$key == "player_rush_yds", "rush", "pass"),
                                           side = oc$name, line = as.numeric(oc$point), price = as.numeric(oc$price), book = bk$title)
    }
  }
  if (!length(out)) return(NULL)
  X <- bind_rows(out)
  X %>% group_by(k = nkey(player), prop) %>%
    summarise(player = first(player), line = median(line[side == "Over"]), books = n_distinct(book),
              over = { i <- which(side == "Over" & line == median(line[side == "Over"])); if (length(i)) price[i[1]] else NA_real_ },
              under = { i <- which(side == "Under" & line == median(line[side == "Over"])); if (length(i)) price[i[1]] else NA_real_ },
              .groups = "drop") %>% filter(!is.na(line)) %>% mutate(src = sprintf("%d book%s", books, ifelse(books == 1, "", "s")))
}
games0 <- if (length(slate)) do.call(rbind, lapply(slate, function(s) data.frame(away = s$away, home = s$home))) else data.frame(away = character(), home = character())
OL <- tryCatch(odds_lines(games0), error = function(e) { message("Odds API skipped: ", conditionMessage(e)); NULL })
LNS <- if (is.null(OL)) data.frame(k = character(), prop = character(), line = numeric(), over = numeric(), under = numeric(), src = character()) else OL[, c("k", "prop", "line", "over", "under", "src")]
CSV <- tryCatch(read.csv("prop_lines.csv", stringsAsFactors = FALSE), error = function(e) NULL)
if (is.data.frame(CSV) && nrow(CSV) && all(c("player", "prop", "line") %in% names(CSV))) {
  CSV <- CSV %>% filter(!is.na(suppressWarnings(as.numeric(line)))) %>% transmute(k = nkey(player), prop, line = as.numeric(line), over = NA_real_, under = NA_real_, src = "entered")
  LNS <- bind_rows(LNS %>% filter(!paste(k, prop) %in% paste(CSV$k, CSV$prop)), CSV)
}
message("Prop lines: ", nrow(LNS), " (", if (is.null(OL)) 0 else nrow(OL), " from the Odds API)")
FN_ <- pfeat(PNW); FZ_ <- zf(FN_)
games_ <- games0
out_ <- list()
for (i in seq_len(nrow(games_))) for (sd in 1:2) {
  t <- if (sd == 1) games_$away[i] else games_$home[i]; o <- if (sd == 1) games_$home[i] else games_$away[i]
  rbs <- RBX %>% filter(team == t) %>% arrange(week) %>% group_by(pid) %>% filter(n() >= 3) %>%
    summarise(player = last(player), rec = mean(tail(vol, 3)), .groups = "drop") %>% filter(rec >= 7) %>% slice_max(rec, n = 2, with_ties = FALSE)
  lw <- suppressWarnings(max(QB0$week[QB0$team == t]))
  qbs_ <- QB0 %>% filter(team == t, week == lw, vol >= 10) %>% slice_max(vol, n = 1, with_ties = FALSE) %>% select(pid, player)
  who <- bind_rows(rbs %>% transmute(pid, player, kind = "rush"), qbs_ %>% transmute(pid, player, kind = "pass"))
  for (j in seq_len(nrow(who))) {
    kind <- who$kind[j]; L <- if (kind == "rush") RBX else QB0
    gl <- L[L$pid == who$pid[j], ] %>% arrange(week); if (nrow(gl) < 3) next
    zs_ <- SETS_[[kind]]$z; nd <- as.data.frame(FZ_[FZ_$team == o, zs_]); if (!nrow(nd)) next
    avg <- mean(gl$yds); pj <- avg + as.numeric(predict(FIT_[[kind]], newdata = nd))
    sdv <- sqrt((nrow(gl) * sd(gl$yds)^2 + 6 * BT_[[kind]]$sd^2) / (nrow(gl) + 6))
    keys <- if (kind == "rush") RK else PK
    kv <- lapply(names(keys), function(k) list(label = unname(keys[[k]]), value = FN_[[k]][FN_$team == o], fmt = unname(FMT[[k]]),
                                                 rank = rk1(FN_[[k]], o, FN_$team), of = sum(!is.na(FN_[[k]]))))
    li <- which(LNS$k == nkey(who$player[j]) & LNS$prop == kind)[1]
    ln <- if (!is.na(li)) LNS$line[li] else NA
    out_[[length(out_) + 1]] <- list(
      game = paste(games_$away[i], "at", games_$home[i]), team = t, opp = o, player = who$player[j],
      pos = ifelse(kind == "rush", "RB", "QB"), prop = ifelse(kind == "rush", "Rushing yards", "Passing yards"), kind = kind,
      proj = round(pj, 1), avg = round(avg, 1), games = nrow(gl), vol = round(mean(tail(gl$vol, 4)), 1),
      line = ln, lean = if (is.na(ln)) NA else ifelse(pj > ln, "Over", "Under"), edge = if (is.na(ln)) NA else round(pj - ln, 1),
      cleared = if (is.na(ln)) NA else sprintf("%d of %d", sum(gl$yds > ln), nrow(gl)),
      sd = round(sdv, 1), p_over = if (is.na(ln)) NA else round(1 - pnorm(ln, pj, sdv), 3),
      over = if (is.na(li)) NA else LNS$over[li], under = if (is.na(li)) NA else LNS$under[li], src = if (is.na(li)) NA else LNS$src[li],
      log = lapply(seq_len(nrow(gl)), function(r) list(wk = gl$week[r], opp = gl$opp[r], yds = gl$yds[r])),
      keys = kv, context = I(c(character(0), def_ctx(kind, o), ply_ctx(kind, who$pid[j], who$player[j], t))))
  }
}
wj(list(week = PNW, generated = format(Sys.time(), "%Y-%m-%d %H:%M UTC", tz = "UTC"), backtest = BT_, players = out_), "props.json")
message("Props written: ", length(out_), " players for week ", PNW,
        sprintf(" | test miss RB %.1f vs avg %.1f, QB %.1f vs avg %.1f", BT_$rush$model_miss, BT_$rush$avg_miss, BT_$pass$model_miss, BT_$pass$avg_miss))
