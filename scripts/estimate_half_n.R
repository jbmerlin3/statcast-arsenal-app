# Offline: the half_n values in METRIC_SPEC and RESULTS_METRIC_SPEC. Prints, writes nothing.
#   Rscript scripts/estimate_half_n.R
# Splits each pitcher's season into alternate games. What the halves share is skill
# (tau2); what they don't is noise. half_n = noise at one unit of the denominator / tau2,
# so at n = half_n a value is half signal. METRIC_SPEC holds these, rounded.
suppressMessages({library(dplyr); library(tidyr)})
invisible(lapply(sort(list.files("R", full.names = TRUE)), source))

#' `d` has one row per unit and half: unit, h (0/1), cell (what to center within), n, x
half_n_of <- function(d) {
  w <- d |>
    filter(is.finite(x), n > 0) |>
    pivot_wider(id_cols = c(unit, cell), names_from = h, values_from = c(x, n)) |>
    filter(!is.na(x_0), !is.na(x_1)) |>
    mutate(a = x_0 - weighted.mean(x_0, n_0), b = x_1 - weighted.mean(x_1, n_1), .by = cell) |>
    mutate(wt = 2 * n_0 * n_1 / (n_0 + n_1))
  tau2 <- weighted.mean(w$a * w$b, w$wt)
  data.frame(units = nrow(w), skill_sd = sqrt(max(0, tau2)),
             half_n = mean((w$a - w$b)^2 / 2 * w$wt) / tau2)
}
halve <- function(d) d |> arrange(pitcher, game_date) |>
  mutate(h = dense_rank(game_date) %% 2, .by = pitcher)

ad <- readRDS("data/app_data.rds") |> halve()

# ---- By pitch, 100+ pitches of the type ----
p <- ad |> filter(!is.na(pitch_type), pitch_type != "") |> reconcile_pitch_codes() |>
  mutate(pitch_type = as.character(pitch_type)) |>
  filter(pitch_type %in% c("FF","SI","FC","SL","ST","CU","CH","FS")) |>
  add_count(pitcher, pitch_type, name = "season_n") |> filter(season_n >= 100)
sw <- p$description %in% swing_only; wh <- p$description %in% whiff_desc
z  <- p$in_zone == 1; side <- arm_side_sign(p$p_throws)
vals <- list(
  velo = p$release_speed, ivb = p$ivb, hb = p$hb * side, vaa = p$vaa,
  spin = p$release_spin_rate, ext = p$release_extension, rel_ht = p$release_pos_z,
  rel_side = p$release_pos_x,
  strike_pct = 100 * (p$type != "B"), csw_pct = 100 * (wh | p$description == "called_strike"),
  zone_pct = 100 * z, whiff_pct = ifelse(sw, 100 * wh, NA),
  z_whiff_pct = ifelse(sw & z, 100 * wh, NA), chase_pct = ifelse(!z, 100 * sw, NA),
  gb_pct = ifelse(p$description == "hit_into_play" & !is.na(p$bb_type) & p$bb_type != "",
                  100 * (p$bb_type == "ground_ball"), NA),
  xwoba = ifelse(coalesce(p$woba_denom, 0) > 0, p$estimated_woba_using_speedangle, NA),
  rv = p$delta_pitcher_run_exp)
cat("\nBy pitch\n")
print(bind_rows(lapply(vals, function(v) p |> mutate(v = v) |> filter(!is.na(v)) |>
  summarise(n = n(), x = mean(v), .by = c(pitcher, pitch_type, p_throws, h)) |>
  filter(n >= 5) |>
  mutate(unit = pitcher, cell = paste(pitch_type, p_throws)) |> half_n_of()), .id = "metric"),
  digits = 3)

# ---- By pitcher, 100+ batters faced ----
keep <- ad |> summarise(t = sum(is_bf(events)), .by = pitcher) |> filter(t >= 100) |> pull(pitcher)
a <- filter(ad, pitcher %in% keep) |> group_by(pitcher, h)
g <- readRDS("data/game_logs.rds") |> filter(pitcher %in% keep) |> rename(hits = h) |>
  halve() |> group_by(pitcher, h)
cat("\nBy pitcher\n")
print(bind_rows(lapply(list(
  k_bb  = summarise(a, n = sum(is_bf(events)), x = 100 * (sum(events %in% K_EVENTS) - sum(events == "walk")) / n, .groups = "drop"),
  hh    = summarise(a, n = sum(type == "X"), x = 100 * sum(type == "X" & launch_speed >= HARD_HIT_MPH, na.rm = TRUE) / n, .groups = "drop"),
  xwoba = summarise(a, n = sum(woba_denom, na.rm = TRUE), x = sum(estimated_woba_using_speedangle * woba_denom, na.rm = TRUE) / n, .groups = "drop"),
  era   = summarise(g, n = sum(ip_outs) / 3, x = 9 * sum(er) / n, .groups = "drop"),
  whip  = summarise(g, n = sum(ip_outs) / 3, x = (sum(bb) + sum(hits)) / n, .groups = "drop"),
  fip   = summarise(g, n = sum(ip_outs) / 3, x = (13 * sum(hr) + 3 * (sum(bb) + sum(hbp)) - 2 * sum(so)) / n, .groups = "drop")),
  function(d) half_n_of(mutate(d, unit = pitcher, cell = "all"))), .id = "metric"), digits = 3)
