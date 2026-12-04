# =====================================================================
# The Composite - PLAYER PROPS v3 (sourced at the end of build_site.R)
# RB rushing yards + QB passing yards. Models picked by this season's
# walk-forward tests (holdout weeks 11-13):
#   RB = every factor that helped in BOTH test periods + the forward-selected
#        set (plain regression). Holdout miss 31.6 vs 33.3 season average.
#   QB = every factor that helped at all, with ridge to dampen overlap.
#        Holdout miss 62.7 vs 64.8 season average.
# Core idea: projection = player's average + what volume x rate, comparable
# games, the opponent's defense and Vegas say, each weighted by the data.
# Volume = his recent share x projected team carries/attempts, where team
# volume depends on both offenses vs the defenses and the run rate.
# Everything is rebuilt from earlier weeks only; the log prints the live
# walk-forward miss vs season average every morning.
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
dgr_ <- RB0 %>% group_by(week, offense_play = team, defense_play = opp, game_id) %>% summarise(car = sum(vol), yds = sum(yds), .groups = "drop") %>% filter(defense_play %in% fbs, car > 0) %>% mutate(ypc = yds / car)
dgp_ <- QB0 %>% group_by(week, offense_play = team, defense_play = opp, game_id) %>% summarise(att = sum(vol), yds = sum(yds), .groups = "drop") %>% filter(defense_play %in% fbs, att > 0) %>% mutate(ypa = yds / att)
message("Props: ", nrow(RBX), " RB games, ", nrow(QB0), " QB games")


# ---------- 2) plays, betting lines ----------
SPL <- m$gt %>% filter(offense_play %in% fbs, defense_play %in% fbs, down %in% 1:4, !is.na(run_or_pass)) %>%
  transmute(week, offense_play, defense_play, run = run_or_pass == "Run", dn = down, ytg = pnum(yards_to_goal), yg = pnum(yards_gained),
            epa = pnum(ppa), succ = as.numeric(success), std = !((down == 2 & distance >= 8) | (down >= 3 & distance >= 5))) %>%
  mutate(expl = as.numeric((run & !is.na(yg) & yg >= 10) | (!run & !is.na(yg) & yg >= 20)))
LINES <- bind_rows(lapply(c(pweeks, PNW), function(w) {
  x <- safe(cfbd_betting_lines(year = PYR, week = w)); if (!is.data.frame(x) || !nrow(x)) return(NULL)
  sc <- intersect(c("spread", "spread_open"), names(x))[1]; oc <- intersect(c("over_under", "over_under_open"), names(x))[1]
  if (is.na(sc) && is.na(oc)) return(NULL)
  tibble(game_id = as.character(x$game_id), home_team = x$home_team, spread = if (is.na(sc)) NA_real_ else pnum(x[[sc]]),
         ou = if (is.na(oc)) NA_real_ else pnum(x[[oc]])) %>%
    group_by(game_id) %>% summarise(home_team = first(home_team), spread = median(spread, na.rm = TRUE), ou = median(ou, na.rm = TRUE), .groups = "drop")
}))
vegas <- function(t, gid) {
  r <- if (is.data.frame(LINES) && nrow(LINES)) LINES[LINES$game_id == as.character(gid), ] else NULL
  if (is.null(r) || !nrow(r)) return(list(home = NA_real_, imp = NA_real_, marg = NA_real_))
  h <- t == r$home_team[1]; sp <- r$spread[1]; ou <- r$ou[1]
  list(home = as.numeric(h), imp = if (is.na(ou) || is.na(sp)) NA_real_ else if (h) (ou - sp) / 2 else (ou + sp) / 2,
       marg = if (is.na(sp)) NA_real_ else if (h) -sp else sp)
}
message("Props: ", nrow(LINES), " games with betting lines")

# ---------- 3) defense + team features as of any week ----------
wf <- function(W) {
  P <- SPL[SPL$week < W, ]; pr <- P[P$run, ]; ps <- P[!P$run, ]
  gr <- dgr_[dgr_$week < W, ]; gp <- dgp_[dgp_$week < W, ]
  mn <- function(d, v) { x <- tapply(d[[v]], d$defense_play, mean, na.rm = TRUE); unname(x[fbs]) }
  adf <- function(d, v) { a <- adjust(d, v)$def; a$d[match(fbs, a$team)] }
  DF <- data.frame(team = fbs,
    r_yds_g = mn(gr, "yds"), r_early_epa = mn(pr[pr$dn <= 2, ], "epa"), r_std_epa = mn(pr[pr$std, ], "epa"),
    r_ypc = { x <- tapply(gr$yds, gr$defense_play, sum) / tapply(gr$car, gr$defense_play, sum); unname(x[fbs]) },
    r_adj_epa = adf(pr, "epa"), r_adj_sr = adf(pr, "succ"), r_adj_x = adf(pr, "expl"), r_adj_ypc = adf(gr, "ypc"),
    p_yds_g = mn(gp, "yds"), p_adj_sr = adf(ps, "succ"), p_adj_epa = adf(ps, "epa"), p_ypd = mn(ps, "yg"),
    p_own_sr = mn(ps[!is.na(ps$ytg) & ps$ytg > 50 & ps$ytg <= 75, ], "succ"), p_early_epa = mn(ps[ps$dn <= 2, ], "epa"),
    p_std_sr = mn(ps[ps$std, ], "succ"), p_adj_ypa = adf(gp, "ypa"))
  for (k in setdiff(names(DF), "team")) { v <- DF[[k]]; z <- (v - mean(v, na.rm = TRUE)) / sd(v, na.rm = TRUE); z[is.na(z)] <- 0; DF[[paste0("z_", k)]] <- z }
  as_ <- adjust(P, "succ"); ae <- adjust(P, "epa")
  rrt <- tapply(P$run[P$dn <= 2], P$offense_play[P$dn <= 2], mean)
  list(DF = DF, o_sr = as_$off$o[match(fbs, as_$off$team)], d_sr = as_$def$d[match(fbs, as_$def$team)],
       o_epa = ae$off$o[match(fbs, ae$off$team)], d_epa = ae$def$d[match(fbs, ae$def$team)], lg_sr = mean(P$succ, na.rm = TRUE),
       rr = unname(rrt[fbs]), rr_lg = mean(P$run[P$dn <= 2]), lg_ypc = sum(gr$yds) / sum(gr$car), lg_ypa = sum(gp$yds) / sum(gp$att))
}
tfe <- function(F_, t, o) {
  i <- match(t, fbs); j <- match(o, fbs)
  g <- function(v, k) { x <- if (is.na(k)) NA else v[k]; if (is.na(x)) mean(v, na.rm = TRUE) else x }
  rr <- if (is.na(i)) NA else F_$rr[i]; if (is.na(rr)) rr <- F_$rr_lg
  data.frame(own_sr = g(F_$o_sr, i) + g(F_$d_sr, j) - F_$lg_sr, opp_sr = g(F_$o_sr, j) + g(F_$d_sr, i) - F_$lg_sr,
             marg = (g(F_$o_epa, i) + g(F_$d_epa, j)) - (g(F_$o_epa, j) + g(F_$d_epa, i)), rr = rr)
}
FWK <- sort(unique(c(pweeks[pweeks >= 3], PNW)))
FW <- setNames(lapply(FWK, function(W) wf(W)), as.character(FWK))
TG <- dgr_ %>% transmute(game_id, week, team = offense_play, opp = defense_play, car) %>%
  inner_join(dgp_ %>% transmute(game_id, team = offense_play, att), by = c("game_id", "team")) %>% filter(team %in% fbs, week >= 3)
TG <- bind_cols(TG, bind_rows(lapply(seq_len(nrow(TG)), function(i) tfe(FW[[as.character(TG$week[i])]], TG$team[i], TG$opp[i]))))
vm_fit <- function(D) list(rush = lm(car ~ own_sr + opp_sr + marg + rr, data = D), pass = lm(att ~ own_sr + opp_sr + marg + rr, data = D))

# ---------- 4) one player's factors ----------
LIST_ <- list(rush = RBX, pass = QB0)
pfe <- function(kind, pid_, t, o, gid, W, VM) {
  L <- LIST_[[kind]]; g <- L[L$pid == pid_ & L$week < W, ]; g <- g[order(g$week), ]; if (nrow(g) < 3) return(NULL)
  F_ <- FW[[as.character(W)]]; if (is.null(F_)) return(NULL); DF <- F_$DF
  lgr <- if (kind == "rush") F_$lg_ypc else F_$lg_ypa
  TT <- if (kind == "rush") dgr_ else dgp_; tcol <- if (kind == "rush") "car" else "att"
  tv <- TT[[tcol]][match(paste(g$game_id, g$team), paste(TT$game_id, TT$offense_play))]
  sh <- g$vol / tv; sh <- sh[is.finite(sh)]; if (!length(sh)) return(NULL)
  sh4 <- tail(sh, 4); share <- sum(seq_along(sh4) * sh4) / sum(seq_along(sh4))
  tf <- tfe(F_, t, o); team_vol <- as.numeric(predict(VM[[kind]], newdata = tf))
  vt <- share * team_vol; vr <- mean(tail(g$vol, 4)); K <- if (kind == "rush") 40 else 80
  r_s <- (sum(g$yds) + K * lgr) / (sum(g$vol) + K)
  rcol <- if (kind == "rush") "r_adj_ypc" else "p_adj_ypa"
  dr <- DF[[rcol]][DF$team == o]; if (!length(dr) || is.na(dr)) dr <- lgr
  r_a <- r_s + (dr - lgr)
  fe <- if (kind == "rush") c("r_adj_ypc", "r_adj_sr", "r_adj_x") else c("p_adj_ypa", "p_adj_sr", "p_adj_epa")
  M <- as.matrix(DF[, fe]); for (j in 1:3) M[is.na(M[, j]), j] <- mean(M[, j], na.rm = TRUE); Z <- scale(M); rownames(Z) <- DF$team
  r_c <- r_a; comps <- g[0, ]; gg <- g[g$opp %in% DF$team, ]
  if (o %in% DF$team && nrow(gg) >= 2) {
    dist <- sqrt(rowSums((Z[gg$opp, , drop = FALSE] - matrix(Z[o, ], nrow(gg), 3, byrow = TRUE))^2))
    k <- order(dist)[seq_len(min(4, nrow(gg)))]; w <- 1 / (dist[k] + .25); comps <- gg[k, ]
    r_c <- (sum(w * comps$yds) + (K / 2) * r_s) / (sum(w * comps$vol) + (K / 2))
  }
  r_b <- (r_a + r_c) / 2; avg <- mean(g$yds); vg <- vegas(t, gid)
  ctr <- function(c) { v <- DF[[c]]; x <- v[DF$team == o]; if (!length(x) || is.na(x)) 0 else x - mean(v, na.rm = TRUE) }
  zc <- grep("^z_", names(DF), value = TRUE); zz <- DF[DF$team == o, zc, drop = FALSE]
  if (!nrow(zz)) zz <- as.data.frame(as.list(setNames(rep(0, length(zc)), zc)))
  w4 <- tail(g$yds, 4)
  feat <- data.frame(f_tvb = vt * r_b - avg, f_tvc = vt * r_c - avg, f_rva = vr * r_a - avg, f_rvb = vr * r_b - avg, f_rvc = vr * r_c - avg,
    f_last = tail(g$yds, 1) - avg, f_vol = sd(g$yds), f_own = tf$own_sr, f_vchg = (vt / max(vr, 1) - 1) * avg,
    f_vtrend = mean(tail(g$vol, 2)) - mean(g$vol), f_wr = sum(seq_along(w4) * w4) / sum(seq_along(w4)) - avg, f_r3 = mean(tail(g$yds, 3)) - avg,
    f_home = vg$home, f_imp = vg$imp, f_line = vg$marg, f_def_rate = ctr(rcol), f_def_x = ctr(if (kind == "rush") "r_adj_x" else "p_adj_epa"))
  rownames(zz) <- NULL
  list(feat = cbind(feat, zz), avg = avg, g = g, share = share, team_vol = team_vol, vt = vt, vr = vr, r_b = r_b, r_c = r_c, comps = comps, tf = tf)
}
VARS_ <- list(
  rush = c("f_tvb", "f_rva", "f_tvc", "f_rvb", "z_r_std_epa", "z_r_adj_sr", "z_r_early_epa", "z_r_ypc", "z_r_yds_g", "z_r_adj_epa",
           "f_def_rate", "f_line", "f_def_x", "f_last", "f_imp", "f_own", "f_vol"),
  pass = c("f_tvb", "f_tvc", "z_p_adj_sr", "z_p_early_epa", "z_p_adj_epa", "f_rva", "z_p_ypd", "f_rvb", "f_def_rate", "z_p_std_sr",
           "z_p_own_sr", "z_p_yds_g", "f_vchg", "f_vtrend", "f_wr", "f_vol", "f_last", "f_line", "f_imp", "f_r3", "f_rvc", "f_home"))
fit_m <- function(D, kind) {
  vars <- VARS_[[kind]]; mu <- sapply(vars, function(v) { x <- mean(D[[v]], na.rm = TRUE); if (is.finite(x)) x else 0 })
  X <- as.matrix(D[, vars]); for (j in seq_along(vars)) X[!is.finite(X[, j]), j] <- mu[j]
  y <- D$yds - D$avg
  if (kind == "rush") { b <- coef(lm(y ~ X)); b[is.na(b)] <- 0; list(kind = "lm", mu = mu, a = b[1], b = b[-1]) }
  else { sg <- apply(X, 2, sd); sg[!is.finite(sg) | sg == 0] <- 1; Z <- scale(X, mu, sg)
         beta <- solve(crossprod(Z) + 1 * nrow(Z) * diag(ncol(Z)), crossprod(Z, y - mean(y))); list(kind = "ridge", mu = mu, sg = sg, a = mean(y), b = as.numeric(beta)) }
}
pred_m <- function(Fm, D, kind) {
  vars <- VARS_[[kind]]; X <- as.matrix(D[, vars, drop = FALSE]); for (j in seq_along(vars)) X[!is.finite(X[, j]), j] <- Fm$mu[j]
  if (Fm$kind == "lm") as.numeric(Fm$a + X %*% Fm$b) else as.numeric(Fm$a + scale(X, Fm$mu, Fm$sg) %*% Fm$b)
}

# ---------- 5) training rows (each week, factors from earlier weeks only) ----------
TRN <- list(rush = list(), pass = list())
for (W in pweeks[pweeks >= 4]) {
  VM <- vm_fit(TG[TG$week < W, ])
  for (kind in c("rush", "pass")) {
    L <- LIST_[[kind]]; thr <- if (kind == "rush") 8 else 15
    pri <- L[L$week < W, ] %>% group_by(pid) %>% summarise(n = n(), v = mean(vol), .groups = "drop") %>% filter(n >= 3, v >= thr)
    nw <- L[L$week == W & L$pid %in% pri$pid & L$opp %in% fbs, ]; if (kind == "pass") nw <- nw[nw$vol >= 5, ]
    for (i in seq_len(nrow(nw))) {
      r <- tryCatch(pfe(kind, nw$pid[i], nw$team[i], nw$opp[i], nw$game_id[i], W, VM), error = function(e) NULL); if (is.null(r)) next
      TRN[[kind]][[length(TRN[[kind]]) + 1]] <- cbind(data.frame(week = W, yds = nw$yds[i], avg = r$avg), r$feat)
    }
  }
}
BT_ <- list(); FIT_ <- list()
for (kind in c("rush", "pass")) {
  D <- bind_rows(TRN[[kind]]); e_m <- c(); e_a <- c(); e_r <- c()
  for (W in sort(unique(D$week))) {
    tr <- D[D$week < W, ]; te <- D[D$week == W, ]; if (nrow(tr) < 150 || !nrow(te)) next
    p <- te$avg + pred_m(fit_m(tr, kind), te, kind); e_r <- c(e_r, te$yds - p)
    e_m <- c(e_m, abs(te$yds - p)); e_a <- c(e_a, abs(te$avg - te$yds))
  }
  BT_[[kind]] <- list(games = length(e_m), model_miss = round(mean(e_m), 1), avg_miss = round(mean(e_a), 1), sd = round(sd(e_r), 1))
  FIT_[[kind]] <- fit_m(D, kind)
}
message(sprintf("Props v3 walk-forward: RB miss %.1f vs season avg %.1f (%d games) | QB miss %.1f vs %.1f (%d games)",
                BT_$rush$model_miss, BT_$rush$avg_miss, BT_$rush$games, BT_$pass$model_miss, BT_$pass$avg_miss, BT_$pass$games))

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
    r <- ERU[ERU$off == team & (ERU$pid %in% pid | ERU$name %in% name), ]; if (nrow(r) < 15) return(NULL)
    sprintf("%s runs outside on %.0f%% of carries: %.1f yards a carry inside (%d carries), %.1f outside (%d).",
            name, 100 * mean(!r$inside), mean(r$yds[r$inside]), sum(r$inside), mean(r$yds[!r$inside]), sum(!r$inside))
  } else if (kind == "pass" && !is.null(EPA_)) {
    q <- EPA_[EPA_$off == team & (EPA_$pid %in% pid | EPA_$name %in% name), ]; if (nrow(q) < 30) return(NULL)
    sprintf("%.0f%% of %s's completion yards come after the catch; average throw travels %.1f yards in the air.",
            100 * sum(q$yac[q$comp], na.rm = TRUE) / sum(q$tot[q$comp & !is.na(q$yac)], na.rm = TRUE), name, mean(q$air, na.rm = TRUE))
  } else NULL
}

# ---------- 6) this week's players ----------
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

FN_ <- FW[[as.character(PNW)]]$DF; VMN <- vm_fit(TG)
RK <- c(r_yds_g = "Rush yards/game allowed", r_early_epa = "Early-down EPA/rush allowed", r_std_epa = "Standard-downs EPA/rush allowed",
        r_ypc = "Yards/carry allowed", r_adj_epa = "Adj EPA/rush allowed", r_adj_sr = "Adj rush success allowed")
PK <- c(p_yds_g = "Pass yards/game allowed", p_adj_sr = "Adj pass success allowed", p_adj_epa = "Adj EPA/dropback allowed",
        p_ypd = "Yards/dropback allowed", p_early_epa = "Early-down EPA/dropback allowed", p_std_sr = "Standard-downs pass success allowed")
FMT <- c(r_yds_g = "num1", r_early_epa = "epa", r_std_epa = "epa", r_ypc = "num2", r_adj_epa = "epa", r_adj_sr = "pct",
         p_yds_g = "num1", p_adj_sr = "pct", p_adj_epa = "epa", p_ypd = "num2", p_early_epa = "epa", p_std_sr = "pct")
games_ <- if (length(slate)) do.call(rbind, lapply(slate, function(s) data.frame(away = s$away, home = s$home, gid = as.character(s$game_id)))) else data.frame(away = character(), home = character(), gid = character())
out_ <- list()
for (i in seq_len(nrow(games_))) for (sd in 1:2) {
  t <- if (sd == 1) games_$away[i] else games_$home[i]; o <- if (sd == 1) games_$home[i] else games_$away[i]
  rbs <- RBX %>% filter(team == t) %>% arrange(week) %>% group_by(pid) %>% filter(n() >= 3) %>%
    summarise(player = last(player), rec = mean(tail(vol, 3)), .groups = "drop") %>% filter(rec >= 7) %>% slice_max(rec, n = 2, with_ties = FALSE)
  lw <- suppressWarnings(max(QB0$week[QB0$team == t]))
  qbs_ <- QB0 %>% filter(team == t, week == lw, vol >= 10) %>% slice_max(vol, n = 1, with_ties = FALSE) %>% select(pid, player)
  who <- bind_rows(rbs %>% transmute(pid, player, kind = "rush"), qbs_ %>% transmute(pid, player, kind = "pass"))
  for (j in seq_len(nrow(who))) {
    kind <- who$kind[j]
    r <- tryCatch(pfe(kind, who$pid[j], t, o, games_$gid[i], PNW, VMN), error = function(e) { message("Prop skipped for ", who$player[j], ": ", conditionMessage(e)); NULL })
    if (is.null(r)) next
    gl <- r$g; avg <- r$avg; pj <- max(0, avg + pred_m(FIT_[[kind]], r$feat, kind))
    sdv <- sqrt((nrow(gl) * sd(gl$yds)^2 + 6 * BT_[[kind]]$sd^2) / (nrow(gl) + 6))
    keys <- if (kind == "rush") RK else PK
    kv <- lapply(names(keys), function(k) list(label = unname(keys[[k]]), value = FN_[[k]][FN_$team == o], fmt = unname(FMT[[k]]),
                                                 rank = rk1(FN_[[k]], o, FN_$team), of = sum(!is.na(FN_[[k]]))))
    li <- which(LNS$k == nkey(who$player[j]) & LNS$prop == kind)[1]
    ln <- if (!is.na(li)) LNS$line[li] else NA
    out_[[length(out_) + 1]] <- list(
      game = paste(games_$away[i], "at", games_$home[i]), team = t, opp = o, player = who$player[j],
      pos = ifelse(kind == "rush", "RB", "QB"), prop = ifelse(kind == "rush", "Rushing yards", "Passing yards"), kind = kind,
      proj = round(pj, 1), avg = round(avg, 1), games = nrow(gl), vol = round(r$vr, 1),
      team_vol = round(r$team_vol, 1), share = round(r$share, 3), vol_team = round(r$vt, 1), rate = round(r$r_b, 2), comp_rate = round(r$r_c, 2),
      other_off = round(r$tf$opp_sr, 3),
      comps = lapply(seq_len(nrow(r$comps)), function(q) list(opp = r$comps$opp[q], yds = r$comps$yds[q], vol = r$comps$vol[q], wk = r$comps$week[q])),
      line = ln, lean = if (is.na(ln)) NA else ifelse(pj > ln, "Over", "Under"), edge = if (is.na(ln)) NA else round(pj - ln, 1),
      cleared = if (is.na(ln)) NA else sprintf("%d of %d", sum(gl$yds > ln), nrow(gl)),
      sd = round(sdv, 1), p_over = if (is.na(ln)) NA else round(1 - pnorm(ln, pj, sdv), 3),
      over = if (is.na(li)) NA else LNS$over[li], under = if (is.na(li)) NA else LNS$under[li], src = if (is.na(li)) NA else LNS$src[li],
      log = lapply(seq_len(nrow(gl)), function(q) list(wk = gl$week[q], opp = gl$opp[q], yds = gl$yds[q])),
      keys = kv, context = I(c(character(0), def_ctx(kind, o), ply_ctx(kind, who$pid[j], who$player[j], t))))
  }
}
wj(list(week = PNW, generated = format(Sys.time(), "%Y-%m-%d %H:%M UTC", tz = "UTC"), model = "v3", backtest = BT_, players = out_), "props.json")
message("Props written: ", length(out_), " players for week ", PNW,
        sprintf(" | test miss RB %.1f vs avg %.1f, QB %.1f vs avg %.1f", BT_$rush$model_miss, BT_$rush$avg_miss, BT_$pass$model_miss, BT_$pass$avg_miss))
