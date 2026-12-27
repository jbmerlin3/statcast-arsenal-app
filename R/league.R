# league.R
# League reference lookups and the four cell states. Nothing here scans app_data.

library(dplyr)


# Fallback ladder, finest first: a cell under MIN_REF_PITCHERS steps down a rung.
# Batter side goes first, then count. Only rate metrics reach the last rung, which pools
# both pitcher hands; shape metrics never do (raw HB has opposite signs by hand).
LADDER <- list(
  list(stand = "exact", bucket = "exact", grain = "pitch_type x p_throws x stand x count"),
  list(stand = "All",   bucket = "exact", grain = "pitch_type x p_throws x count"),
  list(stand = "All",   bucket = "All Counts", grain = "pitch_type x p_throws"),
  list(stand = "All",   bucket = "All Counts", hand = "All", grain = "pitch_type, both hands")
)


#' First usable reference row on the ladder, or NULL
lg_cell <- function(ref, metric, pitch_type, p_throws, stand, count_bucket = "All Counts") {
  is_rate <- metric %in% METRIC_SPEC$metric[METRIC_SPEC$kind == "rate"]
  for (rung in LADDER) {
    if (!is.null(rung$hand) && !is_rate) next
    want_stand  <- if (rung$stand  == "exact") stand else rung$stand
    want_bucket <- if (rung$bucket == "exact") count_bucket else rung$bucket
    want_hand   <- if (is.null(rung$hand)) p_throws else rung$hand

    row <- ref[ref$metric       == metric      &
               ref$pitch_type   == pitch_type  &
               ref$p_throws     == want_hand   &
               ref$stand        == want_stand  &
               ref$count_bucket == want_bucket, ]

    if (nrow(row) == 1 && row$n_pitchers[[1]] >= MIN_REF_PITCHERS) {
      return(list(row = row, grain = rung$grain))
    }
  }
  NULL
}


#' Percentile (0-100) of a value in the league distribution, with the pitcher
#' count and the grain that answered
lg_pctile <- function(ref, value, metric, pitch_type, p_throws, stand,
                      count_bucket = "All Counts") {
  miss <- list(pctile = NA_real_, n_pitchers = NA_integer_, grain = NA_character_,
               exact = NA, mean = NA_real_, sd = NA_real_)
  if (!is.finite(value)) return(miss)

  hit <- lg_cell(ref, metric, pitch_type, p_throws, stand, count_bucket)
  if (is.null(hit)) return(miss)

  q <- hit$row$q[[1]]
  # q holds the 0th to 100th percentiles
  p <- min(100, max(0, findInterval(value, q) - 1))

  list(pctile     = p,
       n_pitchers = hit$row$n_pitchers[[1]],
       grain      = hit$grain,
       exact      = identical(hit$grain, LADDER[[1]]$grain),
       mean       = hit$row$mean[[1]],
       sd         = hit$row$sd[[1]])
}


#' How many SDs from the league average the evidence supports: a z-score, shrunk
#' toward 0 when `n` is small against `half_n`. A .052 xwOBA on 5 PA is a huge raw
#' z-score and almost no evidence; this makes it nearly 0.
shrunk_z <- function(value, mean, sd, n, half_n) {
  ok <- is.finite(value) & is.finite(mean) & is.finite(sd) & sd > 0 & is.finite(n) & n > 0
  ifelse(ok, (value - mean) / sd * n / (n + half_n), NA_real_)
}


#' Spread between pitchers with sampling noise taken out. `sd_obs` is the spread of
#' their observed values, each on its own denominator in `n`.
talent_sd <- function(sd_obs, n, half_n) sd_obs / sqrt(1 + half_n * mean(1 / n))


#' Does the pitcher's own sample clear the metric's floor
lg_eligible <- function(metric, counts) {
  spec <- METRIC_SPEC[METRIC_SPEC$metric == metric, ]
  if (nrow(spec) != 1) stop("unknown metric: ", metric)
  n <- counts[[spec$denom]]
  isTRUE(is.finite(n) && n >= spec$floor)
}


# ---- Z to color ----------------------------------------------------------------

#' Fill for a z-score, the only color rule in the app. Green helps the pitcher, red
#' hurts, whatever the metric; "low" flips it (xwOBA, ERA). "neutral" is orange and
#' symmetric: darker is more unusual, with no better end. An unknown direction stops.
z_fill <- function(z, direction) {
  spec <- switch(direction,
    high    = list(stops = PCTILE_PAL_DIVERGING, sign = 1),
    low     = list(stops = PCTILE_PAL_DIVERGING, sign = -1),
    neutral = list(stops = PCTILE_PAL_NEUTRAL,   sign = 1),
    stop("unknown direction: ", direction,
         ". Expected high, low or neutral.", call. = FALSE))
  out <- rep(PCTILE_UNFILLED, length(z))
  ok  <- is.finite(z)
  if (any(ok)) {
    p <- 0.5 + 0.5 * pmax(-1, pmin(1, spec$sign * z[ok] / Z_SPAN))
    m <- grDevices::colorRamp(spec$stops)(p)
    out[ok] <- grDevices::rgb(m[, 1], m[, 2], m[, 3], maxColorValue = 255)
  }
  out
}


# ---- Cell states -------------------------------------------------------------

#' Resolve one table cell to exact, fallback, below_floor or no_reference, with
#' everything a renderer needs. Below floor wins over no reference; a value that
#' can't be computed counts as below floor.
resolve_cell <- function(ref, value, metric, pitch_type, p_throws, stand,
                         count_bucket = "All Counts", counts) {
  spec <- METRIC_SPEC[METRIC_SPEC$metric == metric, ]
  if (nrow(spec) != 1) stop("unknown metric: ", metric, call. = FALSE)

  n_own <- counts[[spec$denom]]
  hit   <- lg_pctile(ref, value, metric, pitch_type, p_throws, stand, count_bucket)

  state <- if (!lg_eligible(metric, counts) || !isTRUE(is.finite(value))) {
    "below_floor"
  } else if (!is.finite(hit$pctile)) {
    "no_reference"
  } else if (isTRUE(hit$exact)) {
    "exact"
  } else {
    "fallback"
  }

  sty <- CELL_STATE_STYLE[CELL_STATE_STYLE$state == state, ]
  z   <- shrunk_z(value, hit$mean, hit$sd, if (is.null(n_own)) NA else n_own, spec$half_n)

  # Below floor shows its own denominator, unless that's the COUNT column
  marker <- if (identical(state, "below_floor") &&
                !identical(spec$denom, DENOM_SHOWN_AS_COUNT)) {
    paste0(" (", if (isTRUE(is.finite(n_own))) n_own else 0, ")")
  } else if (identical(state, "below_floor")) {
    ""
  } else {
    sty$marker
  }

  state_note <- switch(state,
    exact    = NA_character_,
    fallback = paste0("Compared on a coarser league cut, ", hit$grain,
                      ", built on ", hit$n_pitchers, " pitchers."),
    below_floor = paste0("Compared with the full-season league. The color is pulled toward ",
                         "average because the sample is small (", spec$denom, ")."),
    no_reference = paste0("No league reference at any grain for this pitch type ",
                          "and pitcher hand, so it isn't shaded. The ",
                          "pitcher's own sample is not the limit here."))

  list(
    state       = state,
    # A value that can't be compared (no swings, say) stays white
    z           = z,
    fill        = if (sty$filled) z_fill(z, metric_direction(metric, pitch_type)) else PCTILE_UNFILLED,
    text_color  = sty$text_color,
    font_style  = sty$font_style,
    font_weight = sty$font_weight,
    marker      = marker,
    n           = if (isTRUE(is.finite(n_own))) as.integer(n_own) else NA_integer_,
    denom       = spec$denom,
    floor       = spec$floor,
    pctile      = hit$pctile,
    n_pitchers  = hit$n_pitchers,
    grain       = if (identical(state, "fallback")) hit$grain else NA_character_,
    state_note  = state_note,
    metric_note = if (metric %in% names(METRIC_NOTES)) unname(METRIC_NOTES[[metric]]) else NA_character_,
    # For tests: did a league reference exist
    has_ref     = isTRUE(is.finite(hit$pctile))
  )
}


#' Resolve one column, one row per pitch type
resolve_column <- function(ref, values, metric, pitch_types, p_throws, stand,
                           count_bucket = "All Counts", counts) {
  stopifnot("values, pitch_types and counts must be the same length" =
              length(values) == length(pitch_types) && nrow(counts) == length(values))

  cells <- lapply(seq_along(values), function(i) {
    resolve_cell(ref, values[[i]], metric, as.character(pitch_types[[i]]),
                 p_throws, stand, count_bucket, as.list(counts[i, , drop = FALSE]))
  })

  out <- do.call(rbind, lapply(cells, as.data.frame, stringsAsFactors = FALSE))
  cbind(pitch_type = as.character(pitch_types), out, stringsAsFactors = FALSE)
}


# ---- Whole tables ------------------------------------------------------------

#' Resolve a whole table: cell styles, source notes and column footnotes.
#' `denoms` is matched to `tbl` by pitch type.
#' `stuff_ref` (stuff_reference()) shades Stuff+; without it that column stays white.
resolve_table <- function(tbl, denoms, ref, p_throws, stand, count_bucket = "All Counts",
                          stuff_ref = NULL) {
  cols <- ARSENAL_METRIC_COLS[names(ARSENAL_METRIC_COLS) %in% names(tbl)]
  pt   <- as.character(tbl$pitch_type)

  idx <- match(pt, as.character(denoms$pitch_type))
  stopifnot("every pitch type in the table needs a denominator row" = !anyNA(idx))
  dn <- as.data.frame(denoms)[idx, intersect(DENOM_COLS, names(denoms)), drop = FALSE]

  # HB is displayed raw but ranked arm side positive: mirror it for lefties
  rank_value <- function(metric, v) {
    if (identical(metric, "hb")) v * arm_side_sign(p_throws) else v
  }

  cells <- do.call(rbind, lapply(seq_along(cols), function(k) {
    col <- names(cols)[k]
    out <- resolve_column(ref, rank_value(unname(cols[k]), tbl[[col]]),
                          unname(cols[k]), pt,
                          p_throws, stand, count_bucket, dn)
    cbind(column = col, metric = unname(cols[k]), row = seq_along(pt),
          out, stringsAsFactors = FALSE)
  }))

  notes <- state_notes(cells)
  if (!is.null(stuff_ref) && "stuff_plus" %in% names(tbl)) {
    cells <- dplyr::bind_rows(cells, stuff_cells(tbl, stuff_ref, stand))
  }
  list(cells = cells, notes = notes, col_notes = col_notes_for(cols))
}


#' Source notes in a fixed order: scope, double dagger, small sample
state_notes <- function(cells) {
  notes <- character(0)
  if (any(cells$state == "no_reference")) {
    notes <- c(notes, paste0(
      "‡ No league reference exists at any grain for this pitch type and ",
      "pitcher hand, so it isn't shaded. The pitcher's own sample is not ",
      "the limit here."))
  }
  if (any(cells$state == "below_floor")) {
    notes <- c(notes, paste0(
      "A number in parentheses is that value's own sample, shown when it's small."))
  }

  notes <- c(paste0(
    "Compared with pitchers throwing the same pitch type from the same side."), notes)

  notes
}


#' Column-label footnotes, for metrics whose reading needs a caveat
col_notes_for <- function(cols) {
  cn <- vapply(unname(cols),
               function(m) if (m %in% names(METRIC_NOTES)) unname(METRIC_NOTES[[m]]) else NA_character_,
               character(1))
  names(cn) <- names(cols)
  cn[!is.na(cn)]
}


