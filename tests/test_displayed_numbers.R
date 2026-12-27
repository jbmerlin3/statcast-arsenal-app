# Displayed numbers against answers worked out by hand on a small literal pitcher, so a wrong
# formula can't pass by agreeing with itself. Then the app's own server code, to catch a tab
# that ignores the batter side or drops a day. Needs data/*.rds for the server half.
suppressMessages({library(dplyr); library(tidyr); library(purrr); library(forcats)
                  library(ggplot2); library(gt); library(readr); library(shiny)})
invisible(lapply(sort(list.files("R", full.names = TRUE)), source))

fails <- character()
expect <- function(l, got, want, tol = 1e-6) {
  ok <- isTRUE(all.equal(got, want, tolerance = tol, check.attributes = FALSE))
  if (!ok) fails <<- c(fails, sprintf("%s: got %s, wanted %s", l, deparse(got), deparse(want)))
}

# ---- A pitcher you can count by hand -----------------------------------------
# One row per pitch: vs RHH first (6 PA), then vs LHH (4 PA plus one cut short)
p <- tribble(
  ~stand, ~pitch_type, ~balls, ~strikes, ~description,        ~events,                ~type, ~in_zone, ~bb_type,      ~launch_speed, ~xw,  ~wd, ~rv,  ~tto,
  "R", "FF", 0, 2, "swinging_strike", "strikeout",             "S", 1, "",            NA,  0.0, 1,   0.3, 1,
  "R", "FF", 1, 2, "swinging_strike", "strikeout_double_play", "S", 0, "",            NA,  0.0, 1,   0.5, 1,
  "R", "FF", 3, 0, "ball",            "walk",                  "B", 0, "",            NA,  0.7, 1,  -0.3, 1,
  "R", "FF", 0, 0, "hit_into_play",   "field_out",             "X", 1, "ground_ball", 90,  0.2, 1,   0.2, 2,
  "R", "SL", 2, 0, "hit_into_play",   "single",                "X", 1, "line_drive",  101, 0.9, 1,  -0.4, 2,
  "R", "SL", 1, 1, "hit_into_play",   "field_out",             "X", 0, "popup",       70,  0.0, 1,   0.2, 3,
  "L", "FF", 0, 0, "called_strike",   "",                      "S", 1, "",            NA,  NA,  NA,  0.1, 1,
  "L", "FF", 0, 1, "hit_into_play",   "home_run",              "X", 1, "fly_ball",    96,  1.9, 1,  -1.4, 1,
  "L", "SL", 3, 2, "foul_tip",        "strikeout",             "S", 0, "",            NA,  0.0, 1,   0.3, 2,
  "L", "SL", 3, 1, "ball",            "walk",                  "B", 0, "",            NA,  0.7, 1,  -0.3, 3,
  "L", "SL", 0, 0, "hit_into_play",   "field_out",             "X", 1, "ground_ball", 80,  0.1, 1,   0.2, 3,
  "L", "SL", 1, 0, "ball",            "truncated_pa",          "B", 0, "",            NA,  NA,  0,   0.0, 3) |>
  rename(estimated_woba_using_speedangle = xw, woba_denom = wd, delta_pitcher_run_exp = rv, n_thruorder_pitcher = tto) |>
  mutate(pitcher = 1L, player_name = "Test, Al", p_throws = "R", game_date = "2026-05-01", pitch_team = "AAA",
         release_speed = c(95, 97, 96, 94, 85, 87, 95, 93, 86, 84, 85, 85), pfx_x = -0.5, pfx_z = 1, hb = 6, ivb = 12,
         vaa = -5, release_spin_rate = seq(2000, 2110, 10), release_extension = 6.5, release_pos_x = -2, release_pos_z = 6,
         arm_angle = 40, plate_x = 0.5, plate_z = 2.5, sz_bot = 1.5, sz_top = 3.5)

cat("=== Statcast panel ===\n")
# All: 10 batters faced (the PA cut short doesn't count), 3 K including the strikeout double play, 2 BB
s <- results_statcast(p, "All")
expect("TBF leaves out the truncated PA", s$tbf, 10L)
expect("K-BB% counts a strikeout double play", s$k_bb, 100 * (3 - 2) / 10)
expect("HH%: 2 of 5 batted balls at 95+", s$hh, 100 * 2 / 5)
expect("xwOBA over PA, not pitches", s$xwoba, 4.5 / 10)
sr <- results_statcast(p, "R"); expect("vs RHH K-BB%", sr$k_bb, 100 * (2 - 1) / 6); expect("vs RHH xwOBA", sr$xwoba, 1.8 / 6)

cat("=== game-log panel ===\n")
gl <- tibble(pitcher = 1L, game_date = c("2026-05-01", "2026-05-06", "2026-05-11"), ip_outs = c(18L, 17L, 10L), er = c(2L, 3L, 1L),
             h = c(5L, 6L, 2L), bb = c(1L, 2L, 3L), so = c(7L, 5L, 4L), tbf = 20L, hr = c(1L, 0L, 1L), hbp = c(0L, 1L, 0L), ibb = 0L)
g <- results_gamelog(gl, 1L, c("2026-05-01", "2026-05-11"), 3)
expect("15 innings", g$ip, "15.0"); expect("ERA = 6 ER * 9 / 15", g$era, 3.6); expect("WHIP = (6 BB + 13 H) / 15", g$whip, 19 / 15)
expect("FIP = (13*2 + 3*(6+1) - 2*16) / 15 + 3", g$fip, 4)
expect("both end dates count", results_gamelog(gl, 1L, c("2026-05-06", "2026-05-11"), 3)$games, 2L)
expect("the FIP constant makes league FIP equal league ERA", {
  cf <- fip_constant(gl); results_gamelog(gl, 1L, c("2026-05-01", "2026-05-11"), cf)$fip }, 3.6)

cat("=== the league side uses the same formulas ===\n")
for (h in c("All", "R", "L")) {
  L <- results_league(p, gl, c("2026-05-01", "2026-05-11"), h, 3); own <- results_statcast(p, h)
  # A one-pitcher league: his own value is the only one in it, when he clears the 10-PA minimum
  # All uses his game logs: 16 K and 6 BB in 60 batters. One side counts pitches
  want <- if (h == "All") list(tbf = 60, k_bb = 100 * 10 / 60) else own
  if (want$tbf >= 10) expect(paste("league K-BB%", h), L$k_bb$values, want$k_bb)
  expect(paste("league floor counts only", h), L$k_bb$floor, max(10, round(want$tbf * RESULTS_FLOOR_FRACTION, 1)))
}
big <- bind_rows(replicate(4, p, simplify = FALSE))
for (h in c("R", "L")) expect(paste("league K-BB% follows the side", h),
                              results_league(big, gl, c("2026-05-01", "2026-05-11"), h, 3)$k_bb$values, results_statcast(big, h)$k_bb)
expect("league WHIP", results_league(p, gl, c("2026-05-01", "2026-05-11"), "All", 3)$whip$values, 19 / 15)
expect("league ERA", results_league(p, gl, c("2026-05-01", "2026-05-11"), "All", 3)$era$values, 3.6)
expect("league FIP", results_league(p, gl, c("2026-05-01", "2026-05-11"), "All", 3)$fip$values, 4)

cat("=== the pitch tables ===\n")
none <- tibble(pitch_type = character(), stuff_plus = numeric())
d  <- shape_arsenal(p)
a  <- arsenal_table(d, "All", none); ff <- a[a$pitch_type == "FF", ]; sl <- a[a$pitch_type == "SL", ]
expect("FF velo", ff$velocity, 95); expect("FF spin is a mean", ff$spin, 2032); expect("SL rel side", sl$rel_side, 2)
expect("FF whiff%: 2 of 4 swings", ff$whiff_pct, 50); expect("SL chase%: 2 swings at 4 balls", sl$chase_pct, 50)
expect("SL GB%: 1 grounder of 3 in play, the popup isn't one", sl$gb_pct, 33.3); expect("FF run value keeps its sign", ff$rv, -0.6)
expect("FF CSW%", ff$csw_pct, 50); expect("FF zone%", ff$zone_pct, 66.7); expect("SL xwOBA", sl$xwoba, 0.34)
aR <- arsenal_table(d, "R", none); expect("vs RHH count", aR$count[aR$pitch_type == "SL"], 2L)

cat("=== counts, times through and usage ===\n")
expect("each count sits in the right buckets", lapply(COUNT_BUCKETS[c("Two Strikes", "Pre Two Strikes")], sort),
       list("Two Strikes" = c("0-2", "1-2", "2-2", "3-2"), "Pre Two Strikes" = c("0-0", "0-1", "1-0", "1-1", "2-0", "2-1", "3-0", "3-1")))
u <- count_usage_tbl(d, "All"); expect("two-strike SL share: 1 of 3", u$`Two Strikes`[u$pitch_type == "SL"], 33.3)
expect("times through: 1st, 2nd, 3rd+", unname(tto_counts(d, "All")), c(12L, 5L, 3L, 4L))
ub <- plot_usage(d[-12, ])$data
expect("usage is a share of that side's pitches", ub$pct[ub$pitch_type == "FF" & ub$stand == "L"], 100 * 2 / 5)

cat("=== directions on the charts ===\n")
layer <- function(g, i = 1) suppressWarnings(ggplot_build(g))$data[[i]]
seg <- layer(plot_movement(d)); expect("a righty's slot line runs to positive HB", seg$x[1], 22)
lefty <- mutate(p, p_throws = "L"); expect("a lefty's to negative", layer(plot_movement(shape_arsenal(lefty)))$x[1], -22)
expect("heat maps are the catcher's view (plate_x flipped)", unique(plot_heatmap(d, "All")$data$plate_x), -0.5)
hm <- plot_heatmap(d, "All")$data; expect("Pre-2K and 2K split every pitch once", c(table(hm$situation)), c(9L, 3L))
expect("release plot: a righty is on the third-base side", unique(plot_release(d)$data$rel_side), 2)

cat("=== coach sheet columns ===\n")
rc <- report_chars(a, NULL); i <- match(c("REL HT", "REL SIDE", "VELO"), rc$header)
expect("REL HT, REL SIDE and VELO sit over their own numbers", unlist(rc$cells[rc$cells$pitch_type == "FF", i], use.names = FALSE), c("6.00", "2.00", "95.0"))
body_txt <- paste(deparse(body(report_pdf)), collapse = " ")
expect("each side's usage table is built from that side", grepl("count_usage_tbl(d, h)", body_txt, fixed = TRUE), TRUE)

cat("=== dates, teams, trends, Stuff+ ===\n")
h <- season_halves(tibble(game_date = c("2026-07-10", "2026-07-11", "2026-07-17", "2026-07-18")))
expect("the second half opens after the break", as.character(c(h$first[2], h$second[1])), c("2026-07-11", "2026-07-17"))
f <- add_pitch_features(tibble(pfx_x = 1, pfx_z = 1, plate_x = 0, plate_z = 2, sz_bot = 1.5, sz_top = 3.5,
                               inning_topbot = c("Top", "Bot"), home_team = "HOM", away_team = "AWY"))
expect("the home team pitches the top", f$pitch_team, c("HOM", "AWY"))
tr <- map_dfr(1:10, \(k) mutate(p, game_date = sprintf("2026-05-%02d", k), release_speed = 90 + k)) |> shape_arsenal()
ts <- trend_series(tr, "FF", "All")$summ; expect("last 5 games are the latest five", ts$last[ts$metric == "velo"], 98)
sv <- list(daily = tibble(pitcher = 1L, game_date = c("2026-05-01", "2026-05-01", "2026-05-02"), pitch_type = "FF", stand = c("R", "L", "R"),
                          n = 10L, s_both = c(3, 3, 5), s_side = c(4, 2, 6)),
           scale = tibble(group = "fastball", mu = 0.2, sigma = 0.05))
sp <- \(dt, h) stuff_for(sv, 1L, dt, h)$stuff_plus
expect("Stuff+ vs RHH uses that side's grade", sp(c("2026-05-01", "2026-05-01"), "R"), 140)
expect("Stuff+ overall uses the 50/50 grade", sp(c("2026-05-01", "2026-05-01"), "All"), 120)
expect("the first day of the window counts", sp(c("2026-05-01", "2026-05-02"), "R"), 160)
q <- search_aggregate(d, "L"); expect("Search follows the batter side", sum(q$pitches), 6L)

expect("innings show thirds, not decimals", outs_to_ip(c(15, 16, 17)), c("5.0", "5.1", "5.2"))
expect("arm slot names", arm_slot_label(c(-1, 14, 29, 44, 59, 61)), c("Submarine", "Sidearm", "Low 3/4", "3/4", "High 3/4", "Over the top"))
# Ten games alternating 94 and 96, with the last five shifted: the flag needs 2 standard errors
shifted <- \(by) map_dfr(1:20, \(k) mutate(p, game_date = sprintf("2026-05-%02d", k), release_speed = 95 + (-1)^k + if (k > 15) by else 0)) |> shape_arsenal()
flagged <- \(by) any(trend_changes(shifted(by), "All")$metric == "velo")
expect("a 1.0 mph bump inside 2 standard errors isn't flagged, a 2 mph one is", c(flagged(1), flagged(2)), c(FALSE, TRUE))

cat("=== coach sheet header ===\n")
said <- character(); grid.text <- function(label, ...) { said <<- c(said, as.character(label)); grid::grid.text(label, ...) }
suppressWarnings(report_pdf(tempfile(fileext = ".pdf"), d, "R", character(), aR, NULL,
                            list(name = "Al Test", dates = c("2026-05-01", "2026-05-11"), data_through = "2026-09-27")))
rm(grid.text)
expect("name, hand, club, dates, side and pitch count", c("Al Test", "RHP  \u00b7  AAA", "2026-05-01 to 2026-05-11  \u00b7  vs RHH  \u00b7  6 pitches") %in% said, rep(TRUE, 3))

# ---- The app's own server ----------------------------------------------------
cat("=== the server passes the side and the dates through ===\n")
ad <- load_app_data(); game_log_file <- load_game_logs(); lg <- load_league_ref(); grades <- load_stuff_v2(); id <- 645261; to <- "2026-08-20"
suppressWarnings(suppressMessages(testServer(shinyAppDir("."), {
  day <- max(ad$game_date[ad$pitcher == id & ad$game_date <= to])
  session$setInputs(pitcher = as.character(id), dates = as.Date(c("2026-04-01", day)), hand = "L")
  raw <- ad[ad$pitcher == id & ad$game_date >= "2026-04-01" & ad$game_date <= day, ]
  expect("the last day of the window is in", nrow(pitcher_window()), nrow(raw))
  g <- results_gamelog(game_log_file, id, c("2026-04-01", day), fip_constant(game_log_file))
  expect("the panel's innings and ERA cover the same window",
         vapply(c(g$ip, sprintf("%.2f", g$era)), \(x) grepl(paste0(">", x, "<"), output$results_panel$html, fixed = TRUE), TRUE), c(TRUE, TRUE))
  shows <- \(x) grepl(paste0(">", x, "<"), output$results_panel$html, fixed = TRUE)
  one_side <- results_statcast(raw, "L")
  expect("vs LHH counts pitches", shows(one_side$tbf), TRUE)
  # 670990 had nine intentional walks, so his two counts can't agree
  session$setInputs(pitcher = "670990", hand = "All")
  g2 <- results_gamelog(game_log_file, 670990, c("2026-04-01", day), fip_constant(game_log_file))
  n2 <- results_statcast(filter(ad, pitcher == 670990, game_date >= "2026-04-01", game_date <= day), "All")$tbf
  expect("his logs hold more batters than his pitches", g2$tbf > n2, TRUE)
  expect("both sides together match the MLB game logs", c(shows(g2$tbf), shows(sprintf("%.1f", g2$k_bb))), c(TRUE, TRUE))
  session$setInputs(pitcher = as.character(id))
  session$setInputs(hand = "L")
  t <- chars_parts()$tbl
  want <- stuff_for(grades, id, c("2026-04-01", day), "L")
  expect("Characteristics grades that side", t$stuff_plus[match(want$pitch_type, t$pitch_type)], want$stuff_plus)
  expect("a low xwOBA reads as a high percentile on Context", pitcher_pct(10, "xwoba"), 90)
  # vs LHH shading has to come from the vs LHH league, on both tables
  for (nm in c("traits_table", "results_table")) {
    part <- if (nm == "traits_table") traits_tbl(t) else results_tbl(t)
    fills <- resolve_table(part, chars_parts()$denoms, lg, "R", "L", stuff_ref = stuff_reference(grades))$cells$fill
    html <- output[[nm]]$html
    n_in_page <- vapply(unique(fills), \(x) lengths(regmatches(html, gregexpr(paste0("background-color: ", x), html, ignore.case = TRUE))), 1L)
    expect(paste(nm, "is shaded against the same batter side"), all(n_in_page >= table(fills)[unique(fills)]), TRUE)
  }
  # A bad xwOBA has to be red on Context too, though its raw percentile is high
  arms <- ctx_arsenal_rows()
  xw <- bind_rows(lapply(seq_len(nrow(arms)), \(i) league_percentiles(arms[i, ], lg, stand = "L", metrics = "xwoba")))
  far <- xw$fill[which.max(abs(xw$z))]
  expect("Context colors xwOBA by the same rule", grepl(far, output$ctx_arsenal$html, fixed = TRUE), TRUE)
  expect("no NA is printed in the results table", grepl(">NA", output$results_table$html), FALSE)
  session$setInputs(dates = as.Date(c("2026-09-01", "2026-04-01")))
  expect("a backwards window says so", tryCatch({ pitcher_data(); "no message" }, error = conditionMessage), "The start date is after the end date.")
})))

# renderPlot needs a browser's width, so check the call itself
app_src <- gsub("\\s+", " ", paste(readLines("app.R"), collapse = " "))
for (call in c("plot_heatmap(pitcher_data(), input$hand,", "trend_panels(pitcher_data(), trend_pt(), input$hand)",
               "filter_tto(pitcher_data(), tto()), input$hand,", "count_usage_tbl(pitcher_data(), input$hand,"))
  expect(paste("the app passes the side to", sub("\\(.*", "", call)), grepl(call, app_src, fixed = TRUE), TRUE)

cat("=== a hand deploy with stale game logs is refused ===\n")
source("scripts/deploy.R")
expect("stale logs stop it", inherits(try(check_bundle(c(app_data = "2026-09-27", game_logs = "2026-08-26")), silent = TRUE), "try-error"), TRUE)
expect("matching files pass", check_bundle(c(app_data = "2026-09-27", game_logs = "2026-09-27")), TRUE)

cat("\n", strrep("-", 58), "\n", sep = "")
if (length(fails)) { cat("FAILURES:\n"); for (f in fails) cat("  ", f, "\n") }
cat("DISPLAYED NUMBERS: ", if (length(fails)) "FAIL" else "PASS", "\n", sep = "")
quit(status = if (length(fails)) 1 else 0)
