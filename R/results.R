# results.R
# The results panel. Two rows from two sources:
#   Statcast (app_data): TBF, K-BB%, HH%, xwOBA. Follows dates and batter side.
#   MLB game logs:       IP, ERA, WHIP, FIP.   Follows dates only (no platoon split).

library(dplyr)

HARD_HIT_MPH <- 95


#' Outs from an innings-pitched string ("5.2" = five innings and two outs)
ip_to_outs <- function(ip) {
  ip <- as.character(ip)
  whole <- floor(suppressWarnings(as.numeric(ip)))
  frac  <- round((suppressWarnings(as.numeric(ip)) - whole) * 10)
  stopifnot("innings-pitched fraction outside 0, 1, 2" = all(is.na(frac) | frac %in% 0:2))
  as.integer(whole * 3 + frac)
}

#' Outs back to the "5.2" display form
outs_to_ip <- function(outs) sprintf("%d.%d", outs %/% 3, outs %% 3)


#' Is this row a batter faced? `events` is "" (not NA) mid-PA, and truncated_pa
#' (inning ended mid-PA) doesn't count. Intentional walks throw no pitch, so counts
#' from here miss them; official_bf() fixes that where it can.
is_bf <- function(events) {
  !is.na(events) & events != "" & events != "truncated_pa"
}


# A strikeout that also doubles off a runner has its own event code
K_EVENTS <- c("strikeout", "strikeout_double_play")


#' The Statcast half of the panel
results_statcast <- function(df, hand) {
  if (hand != "All") df <- filter(df, stand == hand)

  pa <- filter(df, is_bf(events))
  # Hard hit% over batted balls (Statcast also measures exit velocity on fouls)
  bip <- filter(df, type == "X")

  tbf <- nrow(pa)
  k   <- sum(pa$events %in% K_EVENTS)
  bb  <- sum(pa$events == "walk", na.rm = TRUE)

  list(
    tbf     = tbf,
    k_bb    = if (tbf > 0) (k - bb) / tbf * 100 else NA_real_,
    # Untracked batted balls stay in the denominator, as on FanGraphs
    hh      = if (nrow(bip) > 0)
                sum(bip$launch_speed >= HARD_HIT_MPH, na.rm = TRUE) / nrow(bip) * 100
              else NA_real_,
    # Weighted by woba_denom, PA-ending rows only
    xwoba   = { d <- sum(df$woba_denom, na.rm = TRUE)
                if (d > 0) sum(df$estimated_woba_using_speedangle * df$woba_denom,
                               na.rm = TRUE) / d else NA_real_ },
    n_bip   = nrow(bip),
    # xwOBA's denominator
    pa      = sum(df$woba_denom, na.rm = TRUE)
  )
}


#' TBF and K-BB% from the official game logs, for both batter sides together. Pitch data
#' has no row for an intentional walk and is missing a few plate appearances.
#' `sc` is results_statcast()'s list or the league frame, `log_tbf` and `log_k_bb` line up
#' with it. Fewer batters in the logs than in the pitches means the logs lack a game, so
#' that pitcher keeps the pitch count.
official_bf <- function(sc, log_tbf, log_k_bb) {
  use <- is.finite(log_tbf) & log_tbf > 0 & log_tbf >= sc$tbf
  sc$tbf  <- ifelse(use, log_tbf, sc$tbf)
  sc$k_bb <- ifelse(use, log_k_bb, sc$k_bb)
  sc$official <- use
  sc
}


#' FIP constant from the same game logs (league FIP = league ERA)
fip_constant <- function(logs) {
  ip <- sum(logs$ip_outs, na.rm = TRUE) / 3
  if (!is.finite(ip) || ip <= 0) return(NA_real_)
  lg_era <- sum(logs$er, na.rm = TRUE) / ip * 9
  lg_era - ((13 * sum(logs$hr, na.rm = TRUE) +
             3 * (sum(logs$bb, na.rm = TRUE) + sum(logs$hbp, na.rm = TRUE)) -
             2 * sum(logs$so, na.rm = TRUE)) / ip)
}


#' The game-log half of the panel. No `hand` argument: game logs have no platoon split.
#' Filters whole games on the date window.
results_gamelog <- function(logs, pitcher_id, dates, c_fip = NULL) {
  g <- logs[logs$pitcher == pitcher_id &
            logs$game_date >= as.character(dates[1]) &
            logs$game_date <= as.character(dates[2]), , drop = FALSE]

  if (!nrow(g)) {
    return(list(have = FALSE, games = 0L, ip_outs = 0L, ip = NA_character_,
                era = NA_real_, whip = NA_real_, fip = NA_real_,
                through = NA_character_, ibb = 0L))
  }

  outs <- sum(g$ip_outs, na.rm = TRUE)
  ip   <- outs / 3
  if (is.null(c_fip)) c_fip <- fip_constant(logs)

  list(
    have    = TRUE,
    games   = nrow(g),
    ip_outs = outs,
    ip      = outs_to_ip(outs),
    era     = if (ip > 0) sum(g$er, na.rm = TRUE) / ip * 9 else NA_real_,
    whip    = if (ip > 0) (sum(g$bb, na.rm = TRUE) + sum(g$h, na.rm = TRUE)) / ip else NA_real_,
    fip     = if (ip > 0) (13 * sum(g$hr, na.rm = TRUE) +
                           3 * (sum(g$bb, na.rm = TRUE) + sum(g$hbp, na.rm = TRUE)) -
                           2 * sum(g$so, na.rm = TRUE)) / ip + c_fip else NA_real_,
    through = max(g$game_date),
    tbf     = sum(g$tbf, na.rm = TRUE),
    k_bb    = pct_or_na(sum(g$so, na.rm = TRUE) - sum(g$bb, na.rm = TRUE), sum(g$tbf, na.rm = TRUE)),
    # One-side views can't count these, so the note says how many
    ibb     = if (is.null(g$ibb)) 0L else sum(g$ibb, na.rm = TRUE)
  )
}


#' Render the two-row results panel as HTML. `ctx` (from results_context()) adds
#' league shading; NULL renders without it.
results_panel <- function(sc, gl, dates, hand, log_through = NULL, ctx = NULL) {
  win <- paste(format(as.Date(dates[1]), "%b %e"), "to",
               format(as.Date(dates[2]), "%b %e"))
  win <- gsub("  ", " ", win)

  # Unranked metrics get no fill
  fill_of <- function(metric) {
    if (is.null(ctx)) return(NULL)
    hit <- ctx[ctx$metric == metric, , drop = FALSE]
    if (!nrow(hit) || identical(hit$fill[1], PCTILE_UNFILLED)) return(NULL)
    hit$fill[1]
  }

  num <- function(x, fmt) if (!is.finite(x)) "--" else sprintf(fmt, x)
  cell <- function(lab, val, metric = NULL) {
    f <- if (is.null(metric)) NULL else fill_of(metric)
    shiny::tags$div(
      class = if (is.null(f)) "rp-cell" else "rp-cell rp-filled",
      style = if (is.null(f)) NULL else paste0("background:", f, ";"),
      shiny::tags$div(class = "rp-val", val),
      shiny::tags$div(class = "rp-lab", lab))
  }

  # The logs don't say which side an intentional walk batted from
  n_ibb <- if (is.null(gl$ibb) || !isTRUE(gl$ibb > 0)) 0L else as.integer(gl$ibb)
  sc_src <- if (isTRUE(sc$official)) {
    "TBF and K-BB% from MLB game logs, HH% and xwOBA from Statcast."
  } else {
    paste0("Statcast, this window and this batter side.",
           if (n_ibb > 0) sprintf(" Leaves out intentional walks (%d in this window, both sides).", n_ibb))
  }

  sc_row <- shiny::tags$div(
    class = "rp-row",
    shiny::tags$div(class = "rp-head",
      paste0(win, "  ·  ", hand_label(hand))),
    shiny::tags$div(class = "rp-cells",
      # TBF is the sample, not a result: no fill
      cell("TBF",   format(sc$tbf, big.mark = ",")),
      cell("K-BB%", num(sc$k_bb,  "%.1f"), "k_bb"),
      cell("HH%",   num(sc$hh,    "%.1f"), "hh"),
      cell("xwOBA", if (!is.finite(sc$xwoba)) "--" else sub("^0", "", sprintf("%.3f", sc$xwoba)),
           "xwoba")),
    shiny::tags$div(class = "rp-src", sc_src))

  gl_cells <- if (!gl$have) {
    # No game in the window
    shiny::tags$div(class = "rp-none",
      "No game log in this window. IP, ERA, WHIP and FIP need a completed game.")
  } else {
    shiny::tags$div(class = "rp-cells",
      cell("IP",   gl$ip,               "ip"),
      cell("ERA",  num(gl$era,  "%.2f"), "era"),
      cell("WHIP", num(gl$whip, "%.2f"), "whip"),
      cell("FIP",  num(gl$fip,  "%.2f"), "fip"))
  }

  gl_row <- shiny::tags$div(
    class = "rp-row",
    shiny::tags$div(class = "rp-head",
      paste0(win, "  ·  both sides")),
    gl_cells,
    shiny::tags$div(class = "rp-src",
      paste0("MLB game logs, whole games in this window. No platoon split exists at this grain.",
             if (gl$have) paste0(" ", gl$games, " game", if (gl$games != 1) "s" else "",
                                 ", through ", gl$through, ".") else "",
             if (!is.null(log_through)) paste0(" Log file through ", log_through, ".") else "")))

  shiny::tags$div(class = "rp", sc_row, gl_row)
}

RESULTS_PANEL_CSS <- "
.rp { margin: 0; }
.rp-row { border: 1px solid #d8d8d8; border-radius: 4px; padding: 10px 12px; margin-bottom: 8px; background: #fff; }
.rp-head { font-size: 13px; font-weight: 700; color: #111; margin-bottom: 8px; letter-spacing: .01em; }
/* Two even columns fit the narrow sidebar */
.rp-cells { display: grid; grid-template-columns: repeat(2, minmax(0, 1fr)); gap: 6px; }
.rp-cell { min-width: 0; padding: 5px 7px; border-radius: 3px; }
/* Same box for filled and unfilled cells, so they align */
.rp-filled { box-shadow: inset 0 0 0 1px rgba(0,0,0,.05); }
.rp-val { font-size: 19px; font-weight: 700; font-variant-numeric: tabular-nums; color: #111; line-height: 1.15; }
.rp-lab { font-size: 10px; font-weight: 700; color: #666; letter-spacing: .06em; }
.rp-src { font-size: 10px; color: #767676; margin-top: 8px; line-height: 1.35; }
.rp-none { font-size: 12px; color: #767676; font-style: italic; padding: 4px 0; }
"


# ---- League context for the panel --------------------------------------------

#' League values over the panel's window and batter side (IP is a counting stat).
#' Floor = RESULTS_FLOOR_FRACTION of the median denominator. Game-log metrics
#' ignore batter side.
results_league <- function(ad, gl, dates, hand, fip_const) {
  from <- as.character(dates[1]); to <- as.character(dates[2])

  a <- ad |> filter(game_date >= from, game_date <= to)
  if (hand != "All") a <- filter(a, stand == hand)

  # Same definitions as results_statcast(); test_results_panel.R checks they agree
  sc <- a |>
    group_by(pitcher) |>
    summarise(
      tbf   = sum(is_bf(events)),
      bbe   = sum(type == "X"),
      pa    = sum(woba_denom, na.rm = TRUE),
      k_bb  = pct_or_na(sum(events %in% K_EVENTS) -
                          sum(events == "walk", na.rm = TRUE),
                        sum(is_bf(events))),
      hh    = pct_or_na(sum(type == "X" & launch_speed >= HARD_HIT_MPH, na.rm = TRUE),
                        sum(type == "X")),
      xwoba = { d <- sum(woba_denom, na.rm = TRUE)
                if (d > 0) sum(estimated_woba_using_speedangle * woba_denom,
                               na.rm = TRUE) / d else NA_real_ },
      .groups = "drop")

  g <- if (is.null(gl)) NULL else gl |>
    filter(game_date >= from, game_date <= to) |>
    group_by(pitcher) |>
    summarise(games = n(),
              outs  = sum(ip_outs, na.rm = TRUE),
              ip    = outs / 3,
              log_tbf  = sum(tbf, na.rm = TRUE),
              log_k_bb = pct_or_na(sum(so, na.rm = TRUE) - sum(bb, na.rm = TRUE), log_tbf),
              era   = if (outs > 0) sum(er, na.rm = TRUE) / (outs / 3) * 9 else NA_real_,
              whip  = if (outs > 0) (sum(bb, na.rm = TRUE) + sum(h, na.rm = TRUE)) /
                                      (outs / 3) else NA_real_,
              fip   = if (outs > 0) (13 * sum(hr, na.rm = TRUE) +
                                     3 * (sum(bb, na.rm = TRUE) + sum(hbp, na.rm = TRUE)) -
                                     2 * sum(so, na.rm = TRUE)) / (outs / 3) + fip_const
                      else NA_real_,
              .groups = "drop")

  if (hand == "All" && !is.null(g)) {
    i  <- match(sc$pitcher, g$pitcher)
    sc <- official_bf(sc, g$log_tbf[i], g$log_k_bb[i])
  }

  out <- lapply(seq_len(nrow(RESULTS_METRIC_SPEC)), function(i) {
    s <- RESULTS_METRIC_SPEC[i, ]
    df <- if (s$source == "sc") sc else g
    if (is.null(df) || !nrow(df)) {
      return(list(values = numeric(0), floor = s$min_denom, n = 0L))
    }
    dn <- df[[s$denom]]
    fl <- if (s$scales) {
      max(s$min_denom, round(stats::median(dn[is.finite(dn)], na.rm = TRUE) *
                               RESULTS_FLOOR_FRACTION, 1))
    } else s$min_denom
    keep <- is.finite(dn) & dn >= fl & is.finite(df[[s$metric]])
    v <- df[[s$metric]][keep]
    list(values = v, floor = fl, n = length(v), mean = mean(v),
         sd = if (length(v) > 1) talent_sd(stats::sd(v), dn[keep], s$half_n) else NA_real_)
  })
  names(out) <- RESULTS_METRIC_SPEC$metric
  out
}


#' Percentile, shrunk z-score and fill per metric for this pitcher (none below the floor)
results_context <- function(sc, gl, league) {
  # IP is stored as outs
  gl_ip <- if (isTRUE(gl$have)) gl$ip_outs / 3 else NA_real_

  own <- function(nm) {
    if (nm %in% c("k_bb", "hh", "xwoba")) sc[[nm]]
    else if (!isTRUE(gl$have)) NA_real_
    else if (nm == "ip") gl_ip else gl[[nm]]
  }
  own_denom <- function(nm) {
    s <- RESULTS_METRIC_SPEC$denom[RESULTS_METRIC_SPEC$metric == nm]
    # Pitcher side calls it n_bip, league side bbe
    if (s == "bbe") return(sc$n_bip)
    if (s %in% c("tbf", "pa")) return(sc[[s]])
    if (!isTRUE(gl$have)) return(0)
    if (s == "games") gl$games else gl_ip
  }

  rows <- lapply(seq_len(nrow(RESULTS_METRIC_SPEC)), function(i) {
    s   <- RESULTS_METRIC_SPEC[i, ]
    lg  <- league[[s$metric]]
    val <- own(s$metric); dn <- own_denom(s$metric)
    ok  <- is.finite(val) && is.finite(dn) && dn >= lg$floor && length(lg$values) > 0
    p   <- if (ok) 100 * mean(lg$values <= val, na.rm = TRUE) else NA_real_
    z   <- if (ok && !is.na(s$direction)) shrunk_z(val, lg$mean, lg$sd, dn, s$half_n) else NA_real_
    data.frame(metric = s$metric, pctile = p, z = z, floor = lg$floor, n_league = lg$n,
               fill = if (is.finite(z)) z_fill(z, s$direction) else PCTILE_UNFILLED,
               stringsAsFactors = FALSE)
  })
  do.call(rbind, rows)
}
