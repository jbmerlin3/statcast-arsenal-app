# Offline: which end of each trait goes with better results. Prints, writes nothing.
#   Rscript scripts/estimate_directions.R
# Backs PITCH_SHAPE_DIRECTION. One row per pitch type and trait: pitchers with 200+ of the
# pitch, everything in SDs within type and hand, velocity held fixed (except for velo).
# Each number is the change in that result per SD of the trait, positive is better for the
# pitcher, * is |t| > 2. One season and about 190 tests, so expect a few false stars.
suppressMessages(library(dplyr))
invisible(lapply(sort(list.files("R", full.names = TRUE)), source))

z <- function(x) (x - mean(x, na.rm = TRUE)) / sd(x, na.rm = TRUE)
d <- readRDS("data/app_data.rds") |>
  filter(!is.na(pitch_type), pitch_type != "") |> reconcile_pitch_codes() |>
  mutate(pitch_type = as.character(pitch_type), hb = hb * arm_side_sign(p_throws),
         whiff = ifelse(description %in% swing_only, description %in% whiff_desc, NA),
         gb = ifelse(description == "hit_into_play", bb_type == "ground_ball", NA),
         xw = ifelse(coalesce(woba_denom, 0) > 0, -estimated_woba_using_speedangle, NA)) |>
  summarise(n = n(), across(c(velo = release_speed, ivb, hb, vaa, spin = release_spin_rate,
                              ext = release_extension, whiff, gb, xw, rv = delta_pitcher_run_exp),
                            \(x) mean(x, na.rm = TRUE)), .by = c(pitcher, pitch_type, p_throws)) |>
  filter(n >= 200) |>
  mutate(across(velo:rv, z), .by = c(pitch_type, p_throws))

effect <- function(x, trait, result) {
  f <- reformulate(unique(c(trait, "velo")), result)
  t <- summary(lm(f, x, weights = n))$coefficients[trait, ]
  sprintf("%+.2f%s", t[[1]], if (abs(t[[3]]) > 2) "*" else "")
}
grid <- expand.grid(pitch_type = c("FF","SI","FC","SL","ST","CU","CH","FS"),
                    trait = c("velo","ivb","hb","vaa","spin","ext"), stringsAsFactors = FALSE)
print(do.call(rbind, Map(function(pt, tr) {
  x <- filter(d, pitch_type == pt)
  data.frame(trait = tr, pitch_type = pt, pitchers = nrow(x), direction = metric_direction(tr, pt),
             whiff = effect(x, tr, "whiff"), gb = effect(x, tr, "gb"),
             xwoba = effect(x, tr, "xw"), rv = effect(x, tr, "rv"))
}, grid$pitch_type, grid$trait)), row.names = FALSE)
