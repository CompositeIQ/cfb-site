# =====================================================================
# The Composite - GAME BREAKDOWNS in the NFL-breakdown format (sourced at the
# end of build_site.R, after props_site.R). Rewrites data/slate.json with a
# full breakdown on every game card:
#   For each offense vs defense: Who's playing, Pressure vs QB, Passing game
#   vs coverage, Run game vs run defense, Early downs and third down,
#   Finishing, Overall outlook (points range).
#   Then: How the game plays out, and The verdict.
# Built only from this season's numbers. Things the data can't see
# (injuries, coverage shells, blitz rates) are said plainly, not guessed.
# =====================================================================
suppressPackageStartupMessages(library(dplyr))
bp <- function(x) ifelse(is.na(x), "n/a", sprintf("%.0f%%", 100 * x))
br <- function(r) ifelse(is.na(r), "n/a", paste0("#", as.integer(r)))
bn <- function(x, d = 1) ifelse(is.na(x), "n/a", formatC(x, format = "f", digits = d))
sv <- function(f, default = "") tryCatch(f, error = function(e) default)
NT_ <- length(fbs)

# league success by down/distance, zone, standard/passing downs
LG_ <- bind_rows(sitp %>% group_by(key = dd, type) %>% summarise(l = mean(sr), .groups = "drop"),
                 sitp %>% group_by(key = zn, type) %>% summarise(l = mean(sr), .groups = "drop"),
                 sitp %>% group_by(key = sd, type) %>% summarise(l = mean(sr), .groups = "drop"))
LGR_ <- bind_rows(sitp %>% group_by(key = dd) %>% summarise(lr = mean(run), .groups = "drop"),
                  sitp %>% group_by(key = sd) %>% summarise(lr = mean(run), .groups = "drop"))
cellx <- function(o, d, key) {
  so <- sit_off[sit_off$team == o, ]; sd_ <- sit_def[sit_def$team == d, ]; if (!nrow(so) || !nrow(sd_)) return(NULL)
  one <- function(ty) {
    k <- paste0("s_", key, "_", ty, "_sr"); if (!k %in% names(sit_off)) return(NULL)
    lg <- LG_$l[LG_$key == key & LG_$type == ty]
    list(o = so[[k]], d = sd_[[k]], exp = so[[k]] + sd_[[k]] - lg, lg = lg,
         orank = rank(-sit_off[[k]], ties.method = "min")[sit_off$team == o], drank = rank(sit_def[[k]], ties.method = "min")[sit_def$team == d])
  }
  ru <- one("run"); pa <- one("pass"); rr <- so[[paste0("s_", key, "_runrate")]]; lr <- LGR_$lr[LGR_$key == key]
  if (is.null(ru) || is.null(pa)) return(NULL)
  list(run = ru, pass = pa, rr = rr, exp = rr * ru$exp + (1 - rr) * pa$exp, lg = lr * ru$lg + (1 - lr) * pa$lg)
}
urow <- function(rows, stat) { if (!is.data.frame(rows) || !"stat" %in% names(rows)) return(NULL); r <- rows[rows$stat == stat, ]; if (nrow(r)) r[1, ] else NULL }
edge_word <- function(orank, drank, o, d) {
  if (is.na(orank) || is.na(drank)) return("no clear edge")
  g <- drank - orank
  if (g >= 25) sprintf("a clear edge for %s's offense", o) else if (g >= 10) sprintf("a lean toward %s's offense", o) else
  if (g <= -25) sprintf("a clear edge for %s's defense", d) else if (g <= -10) sprintf("a lean toward %s's defense", d) else "close to even"
}
qb_of <- function(t) {
  if (!exists("QB0")) return(NULL)
  lw <- suppressWarnings(max(QB0$week[QB0$team == t])); if (!is.finite(lw)) return(NULL)
  q <- QB0 %>% filter(team == t, week == lw, vol >= 10) %>% slice_max(vol, n = 1, with_ties = FALSE)
  if (!nrow(q)) return(NULL)
  s <- QB0 %>% filter(pid == q$pid)
  list(name = q$player, pid = q$pid, games = nrow(s), att = sum(s$vol), yds = sum(s$yds), ypa = sum(s$yds) / sum(s$vol))
}
prop_of <- function(t, kind) if (exists("out_")) Filter(function(x) x$team == t && x$kind == kind, out_) else list()

nrow1 <- function(r, lab, pctv = FALSE, d = 2) if (is.null(r)) NULL else
  sprintf("%s %s (%s) against %s allowed (%s)", lab, if (pctv) bp(r$offense) else bn(r$offense, d), br(r$off_rank), if (pctv) bp(r$defense) else bn(r$defense, d), br(r$def_rank))
cellsent <- function(c, ty, lab, o, d) {
  if (is.null(c)) return(NULL); x <- c[[ty]]
  sprintf("%s: %s succeeds on %s of %ss (%s) and %s allows %s (%s), so it projects to %s against an FBS average of %s.",
          lab, o, bp(x$o), if (ty == "run") "run" else "pass", br(x$orank), d, bp(x$d), br(x$drank), bp(x$exp), bp(x$lg))
}
bottom <- function(gaps, o, d, unit) {
  g <- mean(gaps[!is.na(gaps)]); if (!length(g) || is.na(g)) return(NULL)
  if (g >= 25) sprintf("Bottom line: %s's %s game should work in this matchup.", o, unit) else
  if (g >= 10) sprintf("Bottom line: a lean toward %s's %s game.", o, unit) else
  if (g <= -25) sprintf("Bottom line: %s's %s defense should control this part of the game.", d, unit) else
  if (g <= -10) sprintf("Bottom line: a lean toward %s's %s defense.", d, unit) else sprintf("Bottom line: %s's %s game against %s is close to even.", o, unit, d)
}
tend_sent <- function(o, unit) {
  t <- sv(tendency(m, o), NULL); if (!is.data.frame(t) || nrow(t) < 2) return(NULL)
  top <- t[grepl("Top", t$opp), ]; rest <- t[!grepl("Top", t$opp), ]; if (!nrow(top) || !nrow(rest)) return(NULL)
  if (unit == "run") sprintf("Against top-25 defenses (%d games), %s ran on %s of neutral early downs and averaged %s EPA per rush; against everyone else it ran %s and averaged %s.",
                              top$games, o, bp(1 - top$neutral_pass_rate), bn(top$run_ppa, 3), bp(1 - rest$neutral_pass_rate), bn(rest$run_ppa, 3))
  else sprintf("Against top-25 defenses (%d games), %s threw on %s of neutral early downs and averaged %s EPA per dropback; against everyone else it threw %s and averaged %s.",
               top$games, o, bp(top$neutral_pass_rate), bn(top$pass_ppa, 3), bp(rest$neutral_pass_rate), bn(rest$pass_ppa, 3))
}
drop_null <- function(x) unlist(Filter(function(v) !is.null(v) && length(v) && !is.na(v[1]) && nzchar(v[1]), x))

run_section <- function(o, d) {
  RR <- unit_rows(RO, RD, o, d); rbs <- prop_of(o, "rush")
  re <- urow(RR, "Run PPA"); rs <- urow(RR, "Run success"); rx <- urow(RR, "Run explosive")
  p1 <- drop_null(list(
    if (!is.null(re)) sprintf("%s's run offense ranks %s in opponent-adjusted EPA per rush (%s). %s's run defense ranks %s (%s allowed).", o, br(re$off_rank), bn(re$offense, 3), d, br(re$def_rank), bn(re$defense, 3)),
    if (!is.null(rs)) sprintf("Run success rate: %s %s (%s), %s allows %s (%s).", o, bp(rs$offense), br(rs$off_rank), d, bp(rs$defense), br(rs$def_rank)),
    if (!is.null(rx)) sprintf("Explosive runs (10+ yards): %s gets them on %s of carries (%s); %s allows %s (%s).", o, bp(rx$offense), br(rx$off_rank), d, bp(rx$defense), br(rx$def_rank))))
  li <- drop_null(list(nrow1(urow(RR, "Line yards"), "line yards per carry"), nrow1(urow(RR, "Stuff rate"), "stuff rate (runs stopped at or behind the line)", TRUE),
                       nrow1(urow(RR, "Power success"), "short-yardage power success", TRUE), nrow1(urow(RR, "2nd-level yards"), "2nd-level yards (5-10 past the line)"),
                       nrow1(urow(RR, "Open-field yards"), "open-field yards (past 10)")))
  p2 <- if (length(li)) sprintf("Where the run game is won or lost: %s.", paste(li, collapse = "; ")) else NULL
  p3 <- drop_null(list(if (exists("def_ctx")) sv(def_ctx("rush", d), NULL),
                       if (length(rbs) && exists("ply_ctx") && exists("RBX")) sv(ply_ctx("rush", RBX$pid[RBX$team == o & RBX$player == rbs[[1]]$player][1], rbs[[1]]$player, o), NULL)))
  c1 <- sv(cellx(o, d, "d1_10"), NULL); c2 <- sv(cellx(o, d, "d2_m"), NULL); c3 <- sv(cellx(o, d, "d3_s"), NULL); cp_ <- sv(cellx(o, d, "sd_pass"), NULL)
  p4 <- drop_null(list(
    if (!is.null(c1)) sprintf("%s runs on %s of its 1st-and-10 plays.", o, bp(c1$rr)), cellsent(c1, "run", "1st and 10", o, d),
    if (!is.null(c2)) sprintf("On 2nd and 4-6 it runs %s of the time.", bp(c2$rr)), cellsent(c2, "run", "2nd and 4-6", o, d),
    cellsent(c3, "run", "3rd and short (1-3 yards)", o, d)))
  fm <- sv(fieldmap(o, d), NULL)
  p5 <- if (length(fm) == 6) sprintf("By field position, %s's runs project at %s backed up inside its own 25, %s between the opponent's 40 and 21, %s in the red zone and %s inside the 10, where it runs %s of the time.",
                                     o, bp(fm[[1]]$run$exp), bp(fm[[4]]$run$exp), bp(fm[[5]]$run$exp), bp(fm[[6]]$run$exp), bp(fm[[6]]$run_rate)) else NULL
  p6 <- tend_sent(o, "run")
  p7 <- if (length(rbs)) sprintf("Who carries it: %s.", oxford(sapply(rbs, function(x) sprintf("%s, about %.0f carries a game, projected for %.0f yards against his %.0f-yard average", x$player, x$vol, x$proj, x$avg)))) else NULL
  p8 <- bottom(c(if (!is.null(re)) re$def_rank - re$off_rank, if (!is.null(rs)) rs$def_rank - rs$off_rank), o, d, "run")
  I(drop_null(list(paste(p1, collapse = " "), p2, paste(p3, collapse = " "), paste(p4, collapse = " "), p5, p6, p7, p8)))
}

pass_section <- function(o, d) {
  PP <- unit_rows(PO, PD, o, d); HV <- unit_rows(HO, HD, o, d); PRs <- sv(press_rows(o, d), data.frame())
  qb <- sv(qb_of(o), NULL); qname <- if (is.null(qb)) paste0(o, "'s quarterback") else qb$name; qbp <- prop_of(o, "pass")
  pe <- urow(PP, "Pass PPA"); ps <- urow(PP, "Pass success"); px <- urow(PP, "Pass explosive")
  p0 <- if (!is.null(qb)) sprintf("%s has started at quarterback lately: %d games, %d attempts, %d passing yards, %.1f yards a throw.", qb$name, qb$games, as.integer(qb$att), as.integer(qb$yds), qb$ypa) else NULL
  p1 <- drop_null(list(
    if (!is.null(pe)) sprintf("%s's pass offense ranks %s in opponent-adjusted EPA per dropback (%s). %s's pass defense ranks %s (%s allowed).", o, br(pe$off_rank), bn(pe$offense, 3), d, br(pe$def_rank), bn(pe$defense, 3)),
    if (!is.null(ps)) sprintf("Pass success rate: %s %s (%s), %s allows %s (%s).", o, bp(ps$offense), br(ps$off_rank), d, bp(ps$defense), br(ps$def_rank)),
    if (!is.null(px)) sprintf("Explosive passes (20+ yards): %s hits them on %s of dropbacks (%s); %s allows %s (%s).", o, bp(px$offense), br(px$off_rank), d, bp(px$defense), br(px$def_rank))))
  pr <- urow(PRs, "Pressure rate (adj)"); sk <- urow(PRs, "Pressures that become sacks"); hv <- urow(HV, "Havoc"); f7 <- urow(HV, "Front-seven havoc"); db <- urow(HV, "DB havoc")
  pj <- sv(press_proj(PRs), NA)
  p2 <- drop_null(list(
    if (!is.null(pr)) sprintf("Pressure (sacks plus hurries): %s's defense gets it on %s of dropbacks (%s), and %s's line allows it on %s (%s).", d, bp(pr$defense), br(pr$def_rank), o, bp(pr$offense), br(pr$off_rank)),
    if (!is.na(pj)) sprintf("Against each other, that projects to %s pressure on %s, against an FBS average of %s.", bp(pj), qname, bp(lgpr)),
    if (!is.null(sk)) sprintf("When %s is pressured, %s of it turns into a sack (%s); %s converts %s of its pressure into sacks (%s).", qname, bp(sk$offense), br(sk$off_rank), d, bp(sk$defense), br(sk$def_rank)),
    if (!is.null(f7) && !is.null(db)) sprintf("Havoc split: %s's front seven creates it on %s of plays (%s) and its secondary on %s (%s, pass breakups and interceptions).", d, bp(f7$defense), br(f7$def_rank), bp(db$defense), br(db$def_rank))))
  p3 <- drop_null(list(if (exists("def_ctx")) sv(def_ctx("pass", d), NULL), if (!is.null(qb) && exists("ply_ctx")) sv(ply_ctx("pass", qb$pid, qb$name, o), NULL)))
  c1 <- sv(cellx(o, d, "d1_10"), NULL); cpd <- sv(cellx(o, d, "sd_pass"), NULL); c3m <- sv(cellx(o, d, "d3_m"), NULL); c3l <- sv(cellx(o, d, "d3_l"), NULL)
  p4 <- drop_null(list(cellsent(c1, "pass", "1st and 10", o, d),
    if (!is.null(cpd)) sprintf("On passing downs (2nd and 8+, 3rd and 5+), %s throws %s of the time.", o, bp(1 - cpd$rr)), cellsent(cpd, "pass", "Passing downs", o, d),
    cellsent(c3m, "pass", "3rd and 4-6", o, d), cellsent(c3l, "pass", "3rd and 7-10", o, d)))
  fm <- sv(fieldmap(o, d), NULL)
  p5 <- if (length(fm) == 6) sprintf("By field position, %s's passes project at %s backed up inside its own 25, %s between the opponent's 40 and 21, %s in the red zone and %s inside the 10.",
                                     o, bp(fm[[1]]$pass$exp), bp(fm[[4]]$pass$exp), bp(fm[[5]]$pass$exp), bp(fm[[6]]$pass$exp)) else NULL
  p6 <- tend_sent(o, "pass")
  p7 <- if (length(qbp)) sprintf("Our prop model projects %s for %.0f passing yards against his %.0f-yard season average.", qbp[[1]]$player, qbp[[1]]$proj, qbp[[1]]$avg) else NULL
  p8 <- bottom(c(if (!is.null(pe)) pe$def_rank - pe$off_rank, if (!is.null(ps)) ps$def_rank - ps$off_rank, if (!is.null(pr)) pr$off_rank - pr$def_rank), o, d, "pass")
  I(drop_null(list(p0, paste(p1, collapse = " "), paste(p2, collapse = " "), paste(p3, collapse = " "), paste(p4, collapse = " "), p5, p6, p7, p8)))
}

game_flow <- function(G) {
  a <- G$away; h <- G$home; pj <- G$projection
  if (is.null(pj) || is.null(pj$away_pts)) return(list())
  ca <- sv(cellx(a, h, "d1_10"), NULL); ch <- sv(cellx(h, a, "d1_10"), NULL)
  ea <- if (!is.null(ca)) ca$exp - ca$lg else NA; eh <- if (!is.null(ch)) ch$exp - ch$lg else NA
  q1 <- if (!is.na(ea) && !is.na(eh)) {
    better <- if (ea >= eh) a else h
    sprintf("First quarter: early downs decide the opening drives. %s's 1st-and-10 matchup projects %+.0f points of success against the FBS average and %s's projects %+.0f, so %s is the likelier team to stay on schedule early.",
            a, 100 * ea, h, 100 * eh, better)
  } else "First quarter: both offenses open with standard downs."
  half <- sprintf("Second quarter: by halftime the projection points to roughly %s %d, %s %d.", a, as.integer(round(0.47 * pj$away_pts)), h, as.integer(round(0.47 * pj$home_pts)))
  lead <- if (pj$home_pts >= pj$away_pts) h else a; trail <- if (lead == h) a else h
  cp <- sv(cellx(trail, lead, "sd_pass"), NULL)
  sh <- sprintf("Second half: if %s leads as projected, %s has to throw more, and its passing-down matchup projects %s success%s.",
                lead, trail, if (is.null(cp)) "n/a" else bp(cp$exp), if (is.null(cp)) "" else sprintf(" against an FBS average of %s", bp(cp$lg)))
  if (lead == a) sh <- paste(sh, sprintf("If %s gets ahead early instead, the game script flips toward %s's run game.", h, h))
  list(list(h = "How the game plays out", p = paste(q1, half, sh)))
}

verdict <- function(G) {
  a <- G$away; h <- G$home; pj <- G$projection
  if (is.null(pj) || is.null(pj$away_pts)) return(list())
  sc <- sprintf("Projected score: %s %.1f, %s %.1f.", a, pj$away_pts, h, pj$home_pts)
  side <- if (is.null(pj$sp_edge) || is.na(pj$sp_edge)) "Side: no line to compare." else {
    fav_side <- if (pj$sp_edge > 0) h else a
    if (abs(pj$sp_edge) >= 3) sprintf("Side: lean %s. The model is %.1f points stronger on %s than the line (%s). The risk is that this model hasn't yet beaten the closing line over the season.", fav_side, abs(pj$sp_edge), fav_side, G$spread)
    else sprintf("Side: pass. The model is within %.1f points of the line (%s).", abs(pj$sp_edge), G$spread)
  }
  tt <- ""
  if (!is.null(pj$spread) && !is.na(pj$spread) && !is.null(pj$total_line) && !is.na(pj$total_line)) {
    hi <- (pj$total_line - pj$spread) / 2; ai <- (pj$total_line + pj$spread) / 2
    one <- function(t, p, imp) sprintf("%s %s (projected %.1f vs implied %.1f)", t, if (p - imp >= 3) "lean over" else if (p - imp <= -3) "lean under" else "pass", p, imp)
    tt <- sprintf("Team totals: %s; %s.", one(a, pj$away_pts, ai), one(h, pj$home_pts, hi))
  }
  to <- if (is.null(pj$tot_edge) || is.na(pj$tot_edge)) "" else
    if (abs(pj$tot_edge) >= 4) sprintf("Total: lean %s. Projected %.1f against %.1f.", if (pj$tot_edge > 0) "over" else "under", pj$total, pj$total_line)
    else sprintf("Total: pass. Projected %.1f against %.1f.", pj$total, pj$total_line)
  qa <- sv(qb_of(a), NULL); qh <- sv(qb_of(h), NULL)
  chk <- sprintf("In-game checks: whether %s and %s stay ahead of the chains on 1st and 10; how often %s and %s are pressured early; red-zone trips that end in touchdowns instead of field goals; and the average third-down distance for each offense.",
                 a, h, if (is.null(qa)) paste0(a, "'s QB") else qa$name, if (is.null(qh)) paste0(h, "'s QB") else qh$name)
  list(list(h = "The verdict", p = paste(sc, side, tt, to, chk)))
}

for (i in seq_along(slate)) {
  G <- slate[[i]]; a <- G$away; h <- G$home
  sec <- function(title, f, o, d, unit) {
    rows <- tryCatch(if (unit == "run") unit_rows(RO, RD, o, d) else unit_rows(PO, PD, o, d), error = function(e) NULL)
    ks <- if (unit == "run") c("Run PPA", "Run success") else c("Pass PPA", "Pass success")
    gp <- if (is.data.frame(rows)) { r <- rows[rows$stat %in% ks, ]; mean(r$def_rank - r$off_rank, na.rm = TRUE) } else NA
    list(h = title, o = o, d = d, unit = unit, gap = if (is.finite(gp)) round(gp, 1) else NA,
         p = tryCatch(f, error = function(e) { message("Breakdown section skipped (", title, "): ", conditionMessage(e)); I(character(0)) }))
  }
  bd <- list(list(h = sprintf("%s vs %s", a, h), p = I(character(0))),
             sec(sprintf("%s run offense vs %s run defense", a, h), run_section(a, h), a, h, "run"),
             sec(sprintf("%s run offense vs %s run defense", h, a), run_section(h, a), h, a, "run"),
             sec(sprintf("%s pass offense vs %s pass defense", a, h), pass_section(a, h), a, h, "pass"),
             sec(sprintf("%s pass offense vs %s pass defense", h, a), pass_section(h, a), h, a, "pass"))
  fl <- tryCatch(c(game_flow(G), verdict(G)), error = function(e) list())
  for (x in fl) bd[[length(bd) + 1]] <- list(h = x$h, p = I(x$p))
  slate[[i]]$breakdown <- bd
}
wj(slate, "slate.json")
message("Breakdowns written: ", sum(sapply(slate, function(x) !is.null(x$breakdown))), " of ", length(slate), " games")
