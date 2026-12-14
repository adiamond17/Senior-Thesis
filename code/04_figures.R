# =============================================================================
# 04_figures.R - every figure in the thesis
# =============================================================================
# **Run this file fifth**

source("C:/Users/andre/Documents/Documents/Syracuse/SENIOR YEAR/Senior Thesis/code/00_data.R")
suppressPackageStartupMessages({
  library(ggplot2); library(dplyr); library(scales); library(patchwork); library(xgboost)
})
set.seed(495)

# ---- Theme ------------------------------------------------------------------
theme_movement <- function(base_size = 12) {
  theme_minimal(base_size = base_size) +
    theme(
      panel.grid.minor = element_blank(),
      panel.grid.major = element_line(color = "grey88", linewidth = 0.3),
      panel.border = element_rect(fill = NA, color = "grey60", linewidth = 0.5),
      plot.title = element_text(hjust = 0.5, face = "bold", size = base_size + 3),
      plot.subtitle = element_text(hjust = 0.5, size = base_size - 1, color = "grey25"),
      axis.title = element_text(face = "bold", size = base_size - 1),
      legend.position = "none",
      plot.background = element_rect(fill = "white", color = NA)
    )
}

# Legend styling reused wherever a plot needs one (theme_movement hides it)
legend_top <- function(base_size = 12) {
  theme(
    legend.position = "top",
    legend.title    = element_text(face = "bold", size = base_size - 2),
    legend.text     = element_text(size = base_size - 2),
    legend.margin   = margin(t = 2, b = 2)
  )
}

LEG_FILL <- "#FEF3C7"
LEG_LINE <- "black"
LEG_LW   <- 0.22
legend_box <- function(base_size = 12, vertical = FALSE) {
  theme(
    legend.position = if (vertical) "right" else "top",
    legend.direction = if (vertical) "vertical" else "horizontal",
    legend.title = element_text(face = "bold", size = base_size - 2),
    legend.text = element_text(size = base_size - 2),
    legend.background = element_rect(fill = LEG_FILL, colour = LEG_LINE, linewidth = LEG_LW),
    legend.margin = margin(6, 10, 6, 10)
  )
}

save_viz <- function(p, name, width = 10, height = 6) {
  ggsave(file.path(FIGS, name), p, width = width, height = height, dpi = 300, bg = "white")
  cat("  wrote", name, "\n")
}

COLS <- c(
  fastball = "#F76900",
  breaking = "#2B72D7",
  offspeed = "#136400",
  grey = "#707780",
  mid = "#404040"
)

SEQ_LO <- "#FEF0E5"
CLASS_COLS <- c("Fastballs"      = COLS[["fastball"]],
                "Breaking Balls" = COLS[["breaking"]],
                "Offspeed"       = COLS[["offspeed"]])

ci <- function(p, n) 1.96 * sqrt(p * (1 - p) / n)


# #############################################################################
# PART A -- SWING BEHAVIOUR IN THE RAW TRACKED DATA (fig01-05)
# #############################################################################
cat("\n#### PART A: swing-behaviour densities ####\n\n")

KEEP_A <- c("season","pitch_type","description","balls","strikes","bat_speed","swing_length",
            "attack_angle","swing_path_tilt","miss_distance",
            "intercept_ball_minus_batter_pos_y_inches","is_swing","is_bunt","is_whiff","has_bt")

cat("loading...\n")
d <- arrow::open_dataset(SC) %>% select(all_of(KEEP_A)) %>% collect() %>% as.data.table()

setnames(d, "intercept_ball_minus_batter_pos_y_inches", "intercept_pt")

sw <- d[is_swing == TRUE & is_bunt == FALSE & has_bt == TRUE &
        !is.na(pitch_type) & pitch_type != ""]

sw[, pitch_class := c(FB = "Fastballs", BR = "Breaking Balls",
                      OS = "Offspeed")[pclass_of(pitch_type)]]
sw <- sw[!is.na(pitch_class)]
sw[, pitch_class := factor(pitch_class, levels = names(CLASS_COLS))]
cat("tracked swings:", nrow(sw), "\n")

# ---- fig01: attack angle by pitch class ------------------------------------
med1 <- sw[, .(m = median(attack_angle, na.rm = TRUE)), by = pitch_class]
p1 <- ggplot(sw, aes(attack_angle, fill = pitch_class, color = pitch_class)) +
  geom_density(alpha = 0.28, linewidth = 0.8, adjust = 1.1) +
  geom_vline(data = med1, aes(xintercept = m, color = pitch_class),
             linetype = "dashed", linewidth = 0.6, show.legend = FALSE) +
  scale_fill_manual(values = CLASS_COLS, name = NULL) +
  scale_color_manual(values = CLASS_COLS, name = NULL) +
  scale_x_continuous(limits = c(-25, 45), breaks = seq(-20, 40, 10),
                     labels = function(x) paste0(x, "\u00B0")) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.05))) +
  labs(title = "Fastballs draw a swing nine degrees flatter than anything else",
       x = "Attack angle", y = "Density") +
  theme_movement() + legend_top()

# ---- fig02: intercept point by pitch class ---------------------------------
med2 <- sw[, .(m = median(intercept_pt, na.rm = TRUE)), by = pitch_class]
p2 <- ggplot(sw, aes(intercept_pt, fill = pitch_class, color = pitch_class)) +
  geom_density(alpha = 0.28, linewidth = 0.8, adjust = 1.1) +
  geom_vline(data = med2, aes(xintercept = m, color = pitch_class),
             linetype = "dashed", linewidth = 0.6, show.legend = FALSE) +
  scale_fill_manual(values = CLASS_COLS, name = NULL) +
  scale_color_manual(values = CLASS_COLS, name = NULL) +
  scale_x_continuous(limits = c(-5, 70), breaks = seq(0, 70, 10),
                     labels = function(x) paste0(x, "\"")) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.05))) +
  labs(title = "Velocity rushes the swing: fastballs are met a foot closer to the body",
       x = "Bat-ball intercept point (inches in front of batter)", y = "Density") +
  theme_movement() + legend_top()

# ---- fig03: bat speed by count ---------------------------------------------
sw[, cnt := fifelse(strikes == 2, "Two strikes",
             fifelse(balls >= 2 & strikes < 2, "Hitter's count", "Even / ahead"))]
sw[, cnt := factor(cnt, levels = c("Hitter's count","Even / ahead","Two strikes"))]
CNT_COLS <- c("Hitter's count" = COLS[["breaking"]],
              "Even / ahead" = COLS[["grey"]],
              "Two strikes" = COLS[["fastball"]])
med3 <- sw[, .(m = median(bat_speed, na.rm = TRUE)), by = cnt]
p3 <- ggplot(sw, aes(bat_speed, fill = cnt, color = cnt)) +
  geom_density(alpha = 0.28, linewidth = 0.8, adjust = 1.1) +
  geom_vline(data = med3, aes(xintercept = m, color = cnt),
             linetype = "dashed", linewidth = 0.6, show.legend = FALSE) +
  scale_fill_manual(values = CNT_COLS, name = NULL) +
  scale_color_manual(values = CNT_COLS, name = NULL) +
  scale_x_continuous(limits = c(45, 90), breaks = seq(50, 90, 10),
                     labels = function(x) paste0(x, " mph")) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.05))) +
  labs(title = "With two strikes, hitters trade bat speed for contact",
       x = "Bat speed", y = "Density") +
  theme_movement() + legend_top()

# ---- fig04: contact depth by swing outcome ---------------------------------
sw[, outcome := fifelse(is_whiff, "Whiff",
                 fifelse(description == "hit_into_play", "In play",
                  fifelse(description %in% c("foul","foul_tip"), "Foul", NA_character_)))]
out <- sw[!is.na(outcome)]
out[, outcome := factor(outcome, levels = c("Whiff","Foul","In play"))]
OUT_COLS <- c("Whiff" = COLS[["fastball"]], "Foul" = COLS[["grey"]],
              "In play" = COLS[["breaking"]])
## The whiff distribution is bimodal, so its median sits in the trough between the two
## peaks and describes almost no actual swings. Plot the peaks, not the median.
p4 <- ggplot(out, aes(intercept_pt, fill = outcome, color = outcome)) +
  geom_density(alpha = 0.28, linewidth = 0.8, adjust = 1.1) +
  scale_fill_manual(values = OUT_COLS, name = NULL) +
  scale_color_manual(values = OUT_COLS, name = NULL) +
  scale_x_continuous(limits = c(-5, 70), breaks = seq(0, 70, 10),
                     labels = function(x) paste0(x, "\"")) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.05))) +
  labs(title = "Whiffs come from both ends of the swing; contact lives in a narrow band",
       x = "Bat-ball intercept point (inches in front of batter)", y = "Density") +
  theme_movement() + legend_top()
med4 <- out[, .(m = median(intercept_pt, na.rm = TRUE)), by = outcome]

cat("saving...\n")
save_viz(p1, "fig01_attack_angle_by_pitch_class.png")
save_viz(p2, "fig02_intercept_by_pitch_class.png")
save_viz(p3, "fig03_bat_speed_by_count.png")
save_viz(p4, "fig04_intercept_by_outcome.png")

panel <- (p1 + p2) / (p3 + p4) +
  plot_annotation(
    title = "Swing behaviour varies by pitch, by count, and by outcome",
    theme = theme(plot.title = element_text(hjust = 0.5, face = "bold", size = 17),
                  plot.background = element_rect(fill = "white", color = NA)))
save_viz(panel, "fig05_panel.png", width = 16, height = 11)

# ---- numbers behind the figures --------------------------------------------
cat("\n== medians behind each figure ==\n")
cat("\nattack angle by pitch class:\n"); print(med1)
cat("\nintercept point by pitch class:\n"); print(med2)
cat("\nbat speed by count:\n"); print(med3)
cat("\nintercept point by outcome:\n"); print(med4)
cat("\ngroup n:\n")
print(sw[, .N, by = pitch_class]); print(sw[, .N, by = cnt]); print(out[, .N, by = outcome])

rm(d, sw, out, p1, p2, p3, p4, panel); invisible(gc())


# #############################################################################
# PART B -- METHODOLOGY FIGURES (fig06-09)
# #############################################################################
# Raw Statcast only - deliberately touches no model output
cat("\n\n#### PART B: methodology figures ####\n\n")

cat("loading...\n")
d <- arrow::open_dataset(SC) %>%
  select(season, game_date, game_pk, at_bat_number, pitch_number, batter, pitcher,
         description, pitch_type, release_speed, bat_speed, balls, strikes,
         intercept_ball_minus_batter_pos_y_inches) %>%
  collect() %>% as.data.table()
setnames(d, "intercept_ball_minus_batter_pos_y_inches", "intercept_pt")
d <- add_flags(d)
d <- add_tto(d)
d[, pclass := pclass_of(pitch_type)]
d[, pclass_lab := factor(fifelse(pclass == "FB", "Fastballs",
                         fifelse(pclass == "BR", "Breaking Balls", "Offspeed")),
                         levels = names(CLASS_COLS))]

sw <- d[is_swing == TRUE & is_bunt == FALSE]
cat(sprintf("swings: %s\n", format(nrow(sw), big.mark = ",")))

# ---- fig06: the times-through-order effect, by pitch class -----------------
# The feature added after the audit. Splitting by class asks whether the penalty is a
# property of the pitcher tiring or of the hitter learning a specific pitch
a <- sw[!is.na(pclass_lab) & tto <= 4,
        .(swings = .N, whiff = mean(is_whiff)), by = .(pclass_lab, tto)]
a[, `:=`(lo = whiff - ci(whiff, swings), hi = whiff + ci(whiff, swings))]

p6 <- ggplot(a, aes(tto, whiff, color = pclass_lab, group = pclass_lab)) +
  geom_line(linewidth = 0.9) +
  geom_errorbar(aes(ymin = lo, ymax = hi), width = 0.08, linewidth = 0.5) +
  geom_point(size = 2.6) +
  scale_color_manual(values = CLASS_COLS, name = NULL) +
  scale_x_continuous(breaks = 1:4) +
  scale_y_continuous(labels = percent_format(accuracy = 1)) +
  labs(title = "Whiff rate falls each time a hitter faces the same pitcher",
       x = "Times faced in game", y = "Whiff rate per swing") +
  theme_movement() + legend_top()
save_viz(p6, "fig06_times_through_order.png")

# ---- fig07: why Stage 1 needs a residual ----------------------------------
# Contact depth is dictated by the pitch before the hitter has any say in it, so raw
# intercept cannot be compared across hitters who faced different pitchers
b <- sw[has_bt == TRUE & !is.na(intercept_pt) & !is.na(release_speed) & !is.na(pclass_lab)]
b[, velo_bin := round(release_speed / 2) * 2]
b2 <- b[, .(swings = .N, depth = mean(intercept_pt)), by = .(pclass_lab, velo_bin)][swings >= 500]

p7 <- ggplot(b2, aes(velo_bin, depth, color = pclass_lab)) +
  geom_line(linewidth = 0.9) +
  geom_point(size = 2.2) +
  scale_color_manual(values = CLASS_COLS, name = NULL) +
  scale_y_continuous(labels = function(x) paste0(x, '"')) +
  labs(title = "Harder Pitches Are Met Deeper, Whoever Is Swinging",
       x = "Release Speed (mph)", y = "Mean Contact Point in Front of the Hitter") +
  theme_movement() + legend_box()
save_viz(p7, "fig07_contact_depth_by_velocity.png")

# ---- fig08: the bat-tracking coverage ramp --------------------------------
# The sample restriction documented under limitations: Stage 1 keeps only fully tracked
# swings, and coverage climbs from 85% in the first half-season to 97% by 2025
sw[, month := as.Date(paste0(substr(game_date, 1, 7), "-01"))]
cv <- sw[, .(swings = .N, tracked = mean(!is.na(bat_speed) & !is.na(intercept_pt))),
         by = month][swings >= 2000][order(month)]

cv <- cv[as.integer(format(month, "%m")) %in% 4:10]
cv[, season := format(month, "%Y")]

p8 <- ggplot(cv, aes(month, tracked, group = season)) +
  geom_hline(yintercept = 1, color = "grey75", linetype = "22", linewidth = 0.4) +
  geom_line(linewidth = 0.9, color = "#F76900") +
  geom_point(size = 2.2, color = "#F76900") +
  scale_y_continuous(labels = percent_format(accuracy = 1), limits = c(NA, 1)) +
  scale_x_date(date_labels = "%b %Y", date_breaks = "4 months") +
  labs(title = "Share of Swings With Complete Bat Tracking",
       x = NULL, y = "Swings Fully Tracked") +
  theme_movement()
save_viz(p8, "fig08_tracking_coverage.png")

# ---- fig09: bat speed by count, holding the ball count fixed --------------
# Corroborates from the raw data what the hierarchical model found as an odds ratio:
# hitters shorten up with two strikes rather than being beaten by better pitches
cnt <- sw[has_bt == TRUE & !is.na(bat_speed),
          .(swings = .N, bs = mean(bat_speed), sd = sd(bat_speed)), by = .(balls, strikes)]
cnt[, `:=`(lo = bs - 1.96*sd/sqrt(swings), hi = bs + 1.96*sd/sqrt(swings),
           balls_lab = factor(balls, levels = 0:3,
                              labels = c("0 balls","1 ball","2 balls","3 balls")))]

BALL_COLS <- c("0 balls" = COLS[["grey"]], "1 ball" = COLS[["offspeed"]],
               "2 balls" = COLS[["breaking"]], "3 balls" = COLS[["fastball"]])

p9 <- ggplot(cnt, aes(factor(strikes), bs, color = balls_lab, group = balls_lab)) +
  geom_line(linewidth = 0.9) +
  geom_errorbar(aes(ymin = lo, ymax = hi), width = 0.07, linewidth = 0.5) +
  geom_point(size = 2.6) +
  scale_color_manual(values = BALL_COLS, name = NULL) +
  labs(title = "Hitters trade bat speed for contact as strikes accumulate",
       x = "Strikes in the count", y = "Mean bat speed (mph)") +
  theme_movement() + legend_top()
save_viz(p9, "fig09_bat_speed_by_count.png")

cat("\n  strike effect, marginal vs within ball count:\n")
m <- sw[has_bt == TRUE & !is.na(bat_speed), .(bs = mean(bat_speed)), by = strikes][order(strikes)]
cat(sprintf("    marginal 0->2 strikes: %.2f mph\n", m$bs[1] - m$bs[3]))
w <- dcast(cnt, balls ~ strikes, value.var = "bs")
cat(sprintf("    within %d balls: %.2f mph\n", w$balls, w$`0` - w$`2`))

rm(d, sw, a, b, b2, cv, cnt, p6, p7, p8, p9); invisible(gc())


# #############################################################################
# PART C -- MATCHUP FIGURES (fig10-13)
# #############################################################################
cat("\n\n#### PART C: matchup figures ####\n\n")

# ---- name lookup ------------------------------------------------------------
nm <- rbind(
  unique(as.data.table(arrow::read_parquet(file.path(LB, "bat_tracking_leaderboard.parquet")))[
    player_type == "batter", .(id, name)], by = "id"),
  unique(as.data.table(arrow::read_parquet(file.path(LB, "swing_timing_pitcher_x_pitchtype.parquet")))[
    , .(id, name)], by = "id"))
nm <- unique(nm, by = "id")
id_of <- function(pattern) { hit <- nm[grepl(pattern, name, ignore.case = TRUE)]
  if (!nrow(hit)) stop("no player matching ", pattern); hit$id[1] }

cat("rebuilding features...\n")
mf  <- build_model_frame(load_swings())
cur <- mf[season == 2026]

m_whiff <- xgb.load(file.path(MODELS, "whiff_model.xgb"))

# ---- fig10: one hitter against one arsenal ---------------------------------
BAT <- id_of("^Schwarber"); PIT <- id_of("^Sale")
bstand <- cur[batter == BAT]$stand[1]
hand   <- c(L = "left", R = "right")[[bstand]]
pool <- mf[pitcher == PIT & stand == bstand & batter != BAT]
cat(sprintf("\nfig10: %s vs %s | pool = %s pitches to %s-handed hitters (2024-26)\n",
            nm[id == BAT]$name, nm[id == PIT]$name, format(nrow(pool), big.mark=","), bstand))

# swap the hitter in, leave every pitch exactly as thrown
cf <- copy(pool)
for (v in F_BATTER)  set(cf, j = v, value = cur[batter == BAT][[v]][1])
bcb <- unique(cur[batter == BAT, c("pclass", F_BCLASS), with = FALSE], by = "pclass")
cf[, (F_BCLASS) := NULL]
cf <- merge(cf, bcb, by = "pclass", all.x = TRUE)
# `F_FULL, with = FALSE` rather than `..F_FULL`: F_FULL is a global from 00_data.R, and
# the `..` prefix makes data.table warn that the name exists in both scopes
cf <- cf[complete.cases(cf[, F_FULL, with = FALSE])]
cf[, xwhiff := predict(m_whiff, xgb.DMatrix(as.matrix(cf[, F_FULL, with = FALSE])))]

# Keep pitch types that are a real part of the arsenal rather than a fixed count, so the
# figure does not silently empty itself when a pitcher throws few pitches to one side
cnt <- cf[, .N, by = pitch_type]
keep_pt <- cnt[N >= pmax(40, 0.05 * nrow(cf))]$pitch_type
if (!length(keep_pt)) stop("fig10: no pitch type clears the usage floor -- pool too small")
cfp <- cf[pitch_type %in% keep_pt]
lab <- cfp[, .(lab = sprintf("%s  (%.0f%% of arsenal, %.0f mph, n=%d)", pitch_type[1],
                             100*.N/nrow(cfp), mean(release_speed, na.rm = TRUE), .N)),
           by = pitch_type]
cfp <- merge(cfp, lab, by = "pitch_type")
setorder(cfp, -release_speed)
cfp[, lab := factor(lab, levels = unique(lab))]
zb <- mean(cfp$sz_bot, na.rm = TRUE); zt <- mean(cfp$sz_top, na.rm = TRUE)
cat(sprintf("  kept %s: %s pitches\n", paste(keep_pt, collapse = "/"),
            format(nrow(cfp), big.mark = ",")))

p10 <- ggplot(cfp, aes(plate_x, plate_z, color = xwhiff)) +
  annotate("rect", xmin = -0.83, xmax = 0.83, ymin = zb, ymax = zt,
           fill = NA, color = "grey35", linewidth = 0.6) +
  geom_point(size = 1.7, alpha = 0.85) +
  scale_color_gradient(low = SEQ_LO, high = COLS[["fastball"]],
                       labels = percent_format(accuracy = 1), name = "Predicted whiff") +
  coord_fixed(xlim = c(-2, 2), ylim = c(0.5, 4.5)) +
  facet_wrap(~ lab) +
  labs(title = sprintf("%s against every pitch %s throws to %s-handed hitters",
                       sub(",.*", "", nm[id == BAT]$name), sub(",.*", "", nm[id == PIT]$name), hand),
       subtitle = "Each point is one pitch as actually thrown, scored with the hitter's profile swapped in",
       x = "Horizontal location (ft, catcher's view)", y = "Height (ft)") +
  theme_movement() + legend_top()
save_viz(p10, "fig10_matchup_location_map.png", width = 10, height = 7.5)

cat("\n  xWhiff by pitch type:\n")
print(cfp[, .(n = .N, velo = round(mean(release_speed),1),
              xWhiff = round(mean(xwhiff), 3)), by = pitch_type][order(-xWhiff)])

# mf and cur are deliberately KEPT: Part D projects a hitter onto the self-organizing map
# and needs the same counterfactual machinery rather than rebuilding it
rm(pool, cf, cfp); invisible(gc())

# ---- fig11 / fig12: one pitch, every hitter --------------------------------
tp <- as.data.table(arrow::read_parquet(file.path(MODELS, "test_predictions_2026.parquet")))
tp[, velo_bin := round(release_speed / 3) * 3]
tp <- tp[!is.na(velo_bin) & !is.na(zone)]
tp[, bin := paste(pitch_type, velo_bin, zone, strikes, stand, sep = "|")]
bstat <- tp[, .(n = .N, whiffs = sum(whiff)), by = bin][n >= 30 & whiffs >= 3 & (n - whiffs) >= 3]
top <- bstat[order(-n)][1]
ex <- tp[bin == top$bin]
cat(sprintf("\nfig11: most common bin %s | %s swings\n", top$bin, format(nrow(ex), big.mark=",")))

bh <- ex[, .(swings = .N, pred = mean(p_full), actual = mean(whiff)), by = batter][swings >= 5]
cat(sprintf("  %d hitters with >=5 swings | predicted range %.3f to %.3f\n",
            nrow(bh), min(bh$pred), max(bh$pred)))

p11 <- ggplot(bh, aes(pred)) +
  geom_histogram(bins = 34, fill = COLS[["breaking"]], color = "white", linewidth = 0.25) +
  geom_vline(xintercept = mean(ex$whiff), color = COLS[["fastball"]],
             linetype = "22", linewidth = 0.7) +
  scale_x_continuous(labels = percent_format(accuracy = 1)) +
  labs(title = "Facing one identical pitch, hitters are graded far apart",
       x = "Model's predicted whiff rate for this hitter", y = "Hitters") +
  theme_movement()
save_viz(p11, "fig11_one_pitch_hitter_spread.png")

# does the spread survive contact with outcomes?
bh[, q := cut(pred, quantile(pred, seq(0, 1, .2)), include.lowest = TRUE,
              labels = c("Q1\nlowest","Q2","Q3","Q4","Q5\nhighest"))]
qq <- bh[, .(hitters = .N, swings = sum(swings),
             pred = weighted.mean(pred, swings),
             actual = weighted.mean(actual, swings)), by = q][order(q)]
qq[, `:=`(lo = actual - 1.96*sqrt(actual*(1-actual)/swings),
          hi = actual + 1.96*sqrt(actual*(1-actual)/swings))]
qlong <- rbind(qq[, .(q, kind = "Predicted", v = pred, lo = NA_real_, hi = NA_real_)],
               qq[, .(q, kind = "Actual", v = actual, lo, hi)])

p12 <- ggplot(qlong, aes(q, v, color = kind, group = kind)) +
  geom_line(linewidth = 0.9) +
  geom_errorbar(aes(ymin = lo, ymax = hi), width = 0.08, linewidth = 0.5, na.rm = TRUE) +
  geom_point(size = 2.8) +
  scale_color_manual(values = c(Predicted = COLS[["breaking"]], Actual = COLS[["fastball"]]),
                     name = NULL) +
  scale_y_continuous(labels = percent_format(accuracy = 1)) +
  labs(title = "The separation holds when checked against what actually happened",
       x = "Hitters grouped by the model's prediction on this pitch", y = "Whiff rate") +
  theme_movement() + legend_top()
save_viz(p12, "fig12_one_pitch_validation.png")

# ---- fig13: the exposure features, with and without -----------------------
ab <- as.data.table(fread(file.path(TABS, "T30_exposure_ablation.csv")))
ab <- ab[swings >= 500] # tto=5 is 4 swings in 2026 and carries no readable bias
ba <- rbind(ab[, .(tto, bias = bias_noexp,   when = "Without exposure features")],
            ab[, .(tto, bias = bias_withexp, when = "With exposure features")])
ba[, when := factor(when, levels = c("Without exposure features","With exposure features"))]

p13 <- ggplot(ba, aes(factor(tto), bias, fill = when)) +
  geom_hline(yintercept = 0, color = "grey35", linewidth = 0.5) +
  geom_col(position = position_dodge(width = 0.7), width = 0.62,
           colour = "black", linewidth = 0.3) +
  scale_fill_manual(values = c("Without exposure features" = "#000E54",
                               "With exposure features" = "#F76900"), name = NULL) +
  scale_y_continuous(labels = percent_format(accuracy = 0.1)) +
  labs(title = "Exposure Terms Flatten the Times Through Order Bias Without Removing It",
       x = "Times Through Order", y = "Predicted Minus Actual Whiff Rate") +
  theme_movement() + legend_box()
save_viz(p13, "fig13_tto_bias_ablation.png")


# #############################################################################
# PART D -- THE FIVE EXHIBITS FOR THE BODY (fig14-fig18)
# #############################################################################
cat("\n\n#### PART D: body exhibits ####\n\n")

# Hexagons for a kohonen grid. somgrid() lays points out with horizontal spacing 1 and
# row spacing sqrt(3)/2, offsetting alternate rows - that is a pointy-top hex with
# circumradius 1/sqrt(3), vertices every 60 degrees from 30. Drawing them with the wrong
# orientation leaves gaps between rows that look like a rendering fault
hex_poly <- function(cx, cy, id, r = 1/sqrt(3)) {
  ang <- seq(30, 330, by = 60) * pi / 180
  rbindlist(lapply(seq_along(cx), function(i)
    data.table(id = id[i], hx = cx[i] + r*cos(ang), hy = cy[i] + r*sin(ang))))
}

fam_file <- file.path(MODELS, "pitch_families.rds")
t34 <- file.path(TABS, "T34_pitch_families.csv")

if (!file.exists(fam_file) || !file.exists(t34)) {
  cat("  pitch_families.rds / T34 not found -- run 03_matchup.R first; skipping fig14-15\n")
} else {
  PF <- readRDS(fam_file)
  cells <- as.data.table(fread(t34))
  pts <- as.data.table(PF$som$grid$pts)[, node := .I]
  nodefam <- cells[, .(cells = .N,
                       family = as.integer(names(sort(table(family), decreasing = TRUE))[1])),
                   by = som_node]
  grid <- merge(pts, nodefam, by.x = "node", by.y = "som_node", all.x = TRUE)

  prof35 <- as.data.table(fread(file.path(TABS, "T35_family_profiles.csv")))
  fam_lab <- cells[, .N, by = .(family, pitch_type)][order(family, -N)][
    , .(types = paste(head(pitch_type, 2), collapse = "/")), by = family]
  fam_lab <- merge(fam_lab, prof35[, .(family, velo, arm)], by = "family")
  fam_lab[, lab := sprintf("F%d  %s\n%.0f mph · %.0f°", family, types, velo, arm)]

  cells[, pcl := pclass_of(pitch_type)]
  
  famtot <- cells[, .(tot = .N), by = family]
  famcls <- cells[!is.na(pcl), .N, by = .(family, pcl)][order(family, -N)][
    , .(pcl = pcl[1], share = N[1]), by = family]
  famcls <- merge(merge(famcls, famtot, by = "family"), prof35[, .(family, arm)], by = "family")
  famcls[share / tot < 0.5, pcl := NA_character_]
  RAMP <- list(FB = c("#B83C00", "#F76900", "#FFC98F"),
               BR = c("#000E54", "#7FA9E8"),
               OS = c("#136400", "#5FB23C"))
  FAMCOL <- c()
  for (k in names(RAMP)) {
    f <- famcls[pcl == k][order(-arm)]$family
    if (!length(f)) next
    sh <- grDevices::colorRampPalette(RAMP[[k]])(max(length(f), 2))[seq_along(f)]
    FAMCOL <- c(FAMCOL, setNames(sh, as.character(f)))
  }
  miss <- setdiff(as.character(sort(unique(na.omit(grid$family)))), names(FAMCOL))
  if (length(miss)) FAMCOL <- c(FAMCOL, setNames(rep(COLS[["grey"]], length(miss)), miss))

  # ---- fig14: the map --------------------------------------------------------
  hx <- hex_poly(grid$x, grid$y, grid$node)
  hx <- merge(hx, grid[, .(id = node, family, cells)], by = "id")
  hx[, famf := factor(family)]

  ctr <- grid[!is.na(family)][, {
    cx <- mean(x); cy <- mean(y)
    i <- which.min((x - cx)^2 + (y - cy)^2)
    .(x = x[i], y = y[i])
  }, by = family]
  ctr <- merge(ctr, fam_lab[, .(family, lab)], by = "family")

  NOGRID <- theme(axis.text = element_blank(), axis.ticks = element_blank(),
                  panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
                  panel.border = element_blank())

  p14 <- ggplot(hx, aes(hx, hy, group = id, fill = famf)) +
    geom_polygon(color = "white", linewidth = 0.4) +
    geom_label(data = ctr, aes(x, y, label = lab), inherit.aes = FALSE,
               size = 2.9, fontface = "bold", linewidth = 0, alpha = 0.88,
               lineheight = 1.05) +
    scale_fill_manual(values = FAMCOL, name = NULL, na.value = "grey88") +
    coord_fixed() +
    labs(title = sprintf("%d Pitch Families on an %d×%d Self-Organizing Map",
                         PF$best_k, PF$som$grid$xdim, PF$som$grid$ydim),
         subtitle = "One cell per pitcher-and-pitch-type; neighboring nodes hold similar stuff",
         x = NULL, y = NULL) +
    theme_movement() + NOGRID + theme(legend.position = "none")
  save_viz(p14, "fig14_pitch_family_map.png", width = 9, height = 8)

  # ---- fig15: one hitter projected onto the map ------------------------------
  cat("  projecting", sub(",.*", "", nm[id == BAT]$name), "onto the map...\n")
  pp <- merge(mf[season == 2026], cells[, .(pitcher, pitch_type, som_node)],
              by = c("pitcher","pitch_type"))
  pp <- pp[!is.na(som_node)]
  set.seed(495)
  pp <- pp[pp[, .I[sample(.N, min(.N, 400L))], by = som_node]$V1]
  for (v in F_BATTER) set(pp, j = v, value = cur[batter == BAT][[v]][1])
  bcb2 <- unique(cur[batter == BAT, c("pclass", F_BCLASS), with = FALSE], by = "pclass")
  pp[, (F_BCLASS) := NULL]
  pp <- merge(pp, bcb2, by = "pclass", all.x = TRUE)
  pp <- pp[complete.cases(pp[, F_FULL, with = FALSE])]
  pp[, xw := predict(m_whiff, xgb.DMatrix(as.matrix(pp[, F_FULL, with = FALSE])))]
  nodew <- pp[, .(n = .N, xw = mean(xw)), by = som_node][n >= 20]

  hx2 <- merge(hex_poly(grid$x, grid$y, grid$node),
               nodew[, .(id = som_node, xw)], by = "id")
  p15 <- ggplot(hx2, aes(hx, hy, group = id, fill = xw)) +
    geom_polygon(color = "white", linewidth = 0.4) +
    geom_label(data = ctr, aes(x, y, label = lab), inherit.aes = FALSE,
               size = 2.7, fontface = "bold", linewidth = 0, alpha = 0.82,
               lineheight = 1.05) +
    scale_fill_gradient(low = SEQ_LO, high = COLS[["fastball"]],
                        labels = percent_format(accuracy = 1), name = "Predicted whiff") +
    coord_fixed() +
    labs(title = sprintf("%s across the pitch-family space",
                         sub(",.*", "", nm[id == BAT]$name)),
         subtitle = "Each cell scored with his profile swapped onto the pitches that live there",
         x = NULL, y = NULL) +
    theme_movement() + legend_top() + NOGRID
  save_viz(p15, "fig15_hitter_on_family_map.png", width = 9, height = 8)
  cat(sprintf("    node-level predicted whiff ranges %.3f to %.3f\n",
              min(nodew$xw), max(nodew$xw)))
  rm(pp, hx, hx2); invisible(gc())
}

# ---- fig16: the pipeline schematic -----------------------------------------
bx <- data.table(
  x = c(1, 3, 5), y = 2,
  lab = c("STAGE 1\nExpected intercept\n& timing residual",
          "STAGE 2\nWhiff & contact\nfeature ladder",
          "STAGE 3\nCounterfactual arsenal\n& pitch families"),
  fill = c(COLS[["fastball"]], "#000E54", COLS[["offspeed"]]))
ar <- data.table(x = c(1.95, 3.95), xe = c(2.05, 4.05), y = 2)

p16 <- ggplot() +
  geom_tile(data = bx, aes(x, y, fill = fill), width = 1.8, height = 1.25,
            alpha = 0.22, color = NA) +
  geom_tile(data = bx, aes(x, y, color = fill), width = 1.8, height = 1.25,
            fill = NA, linewidth = 0.8) +
  geom_text(data = bx, aes(x, y, label = lab), size = 4.2, fontface = "bold",
            lineheight = 1.2) +
  geom_segment(data = ar, aes(x = x, xend = xe, y = y, yend = y),
               arrow = arrow(length = unit(0.2, "cm"), type = "closed"),
               linewidth = 0.6, color = "grey35") +
  scale_fill_identity() + scale_color_identity() +
  coord_cartesian(xlim = c(0.05, 5.95), ylim = c(1.25, 2.75)) +
  labs(title = "Three Stages, Each Producing What the Next Consumes") +
  theme_movement() +
  theme(axis.text = element_blank(), axis.ticks = element_blank(),
        axis.title = element_blank(),
        panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
        panel.border = element_blank())
save_viz(p16, "fig16_pipeline.png", width = 11, height = 3.6)

# ---- fig17: reliability diagram --------------------------------------------
tp2 <- as.data.table(arrow::read_parquet(file.path(MODELS, "test_predictions_2026.parquet")))
if (!"p_full_cal" %in% names(tp2)) {
  cat("  p_full_cal not present -- rerun 02_outcome.R for the calibrated series; skipping fig17\n")
} else {
  rel <- rbindlist(lapply(c("p_full","p_full_cal"), function(v) {
    d <- data.table(p = tp2[[v]], y = tp2$whiff)
    d[, b := cut(p, quantile(p, seq(0, 1, .05)), include.lowest = TRUE, labels = FALSE)]
    d[, .(version = fifelse(v == "p_full", "Raw", "Calibrated"),
          n = .N, pred = mean(p), actual = mean(y)), by = b]
  }))
  rel[, version := factor(version, levels = c("Raw","Calibrated"))]
  p17 <- ggplot(rel, aes(pred, actual, color = version)) +
    geom_abline(slope = 1, intercept = 0, color = "grey60", linetype = "22", linewidth = 0.5) +
    geom_line(linewidth = 0.9) + geom_point(size = 2) +
    scale_color_manual(values = c(Raw = COLS[["fastball"]], Calibrated = COLS[["offspeed"]]),
                       name = NULL) +
    scale_x_continuous(labels = percent_format(accuracy = 1)) +
    scale_y_continuous(labels = percent_format(accuracy = 1)) +
    coord_fixed() +
    labs(title = "Reliability: the model is over-confident where it is most confident",
         subtitle = "Points above the diagonal are under-prediction; below, over-prediction",
         x = "Predicted whiff rate", y = "Observed whiff rate") +
    theme_movement() + legend_top()
  save_viz(p17, "fig17_reliability.png", width = 7.5, height = 7)
}

# ---- fig18: what the borrowing actually buys, and what it does not ---------
t37 <- file.path(TABS, "T37_borrow_by_pool_depth.csv")
t38 <- file.path(TABS, "T38_family_shuffle_control.csv")
if (!file.exists(t37)) {
  cat("  T37 not found -- rerun 03_matchup.R; skipping fig18\n")
} else {
  bb <- as.data.table(fread(t37))
  bl <- melt(bb[, .(own_band, `Own pitches only` = own_only, `Blended with family` = blended)],
             id.vars = "own_band", variable.name = "method", value.name = "wRMSE")
  bl[, own_band := factor(own_band, levels = bb$own_band)]
  lab <- bb[, .(own_band = factor(own_band, levels = bb$own_band),
                y = pmax(own_only, blended),
                txt = sprintf("%+.4f\n(%s matchups)", -improvement,
                              trimws(format(matchups, big.mark = ","))))]

  if (file.exists(t38)) {
    sh <- as.data.table(fread(t38))
    if ("score" %in% names(sh)) sh <- sh[score == "unweighted"]
    gr <- sh[method == "borrow from REAL families"]$wRMSE
    gs <- sh[method == "borrow from SHUFFLED families"]$wRMSE
    if (length(gr) && length(gs))
      cat(sprintf("    control for the text: SHUFFLED families score %.5f against %.5f for real ones\n",
                  gs, gr))
  }

  p18 <- ggplot(bl, aes(own_band, wRMSE, fill = method)) +
    geom_col(position = position_dodge(width = 0.72), width = 0.66,
             color = "black", linewidth = 0.3) +
    geom_text(data = lab, aes(own_band, y, label = txt), inherit.aes = FALSE,
              vjust = -0.35, size = 2.9, fontface = "bold", lineheight = 1.05,
              color = "grey25") +
    scale_fill_manual(values = c("Own pitches only"    = "#000E54",
                                 "Blended with family" = "#F76900"), name = NULL) +
    scale_y_continuous(expand = expansion(mult = c(0, 0.16))) +
    coord_cartesian(ylim = c(min(bl$wRMSE) * 0.97, NA)) +
    labs(title = "Borrowing Helps Only Where the Pitcher's Own Data Is Lacking",
         x = "Pitcher's Own Pitches to That Platoon Side",
         y = "Weighted RMSE of Predicted Whiff Rate") +
    theme_movement() + legend_box()
  save_viz(p18, "fig18_borrow_by_depth.png", width = 9.5, height = 5.8)

  old <- file.path(FIGS, "fig18_coverage_gain.png")
  if (file.exists(old)) { file.remove(old); cat("    removed superseded fig18_coverage_gain.png\n") }
}

cat("\nall figures written to", FIGS, "\n")


# #############################################################################
# PART E -- PLAYER-LEVEL MATCHUP RESULTS (fig19-22)
# #############################################################################
cat("\n#### PART E: player-level matchup results ####\n\n")

msf <- file.path(MODELS, "matchup_scores_2026.parquet")
if (!file.exists(msf)) {
  cat("  matchup_scores_2026.parquet absent -- run Stage 3 first. Part D skipped.\n")
} else {

ms <- as.data.table(arrow::read_parquet(msf))
cat(sprintf("  %s scored matchups\n", format(nrow(ms), big.mark = ",")))

stopifnot(all(c("xWhiff_unw", "xDamage_unw", "xContact_unw") %in% names(ms)))
ms[, `:=`(xWhiff_wtd = xWhiff, xContact_wtd = xContact, xDamage_wtd = xDamage,
          xWhiff = xWhiff_unw, xContact = xContact_unw, xDamage = xDamage_unw)]

# Savant's leaderboards store names as "Last, First"
full_name <- function(x) fifelse(grepl(",", x, fixed = TRUE),
                                 paste(trimws(sub("^[^,]*,", "", x)),
                                       trimws(sub(",.*$", "", x))), x)
surname   <- function(x) fifelse(grepl(",", x, fixed = TRUE),
                                 trimws(sub(",.*$", "", x)),
                                 sub("^.*\\s", "", x))

# ---- fig21: predicted vs observed, with the noise band ----------------------
xr <- range(ms$xWhiff)
nb <- data.table(p = seq(xr[1], xr[2], length.out = 200))
nmed <- median(ms$swings)
nb[, `:=`(lo = pmax(p - 1.96 * sqrt(p * (1 - p) / nmed), 0),
          hi = pmin(p + 1.96 * sqrt(p * (1 - p) / nmed), 1))]

p21 <- ggplot() +
  geom_ribbon(data = nb, aes(x = p, ymin = lo, ymax = hi),
              fill = "#8C8C8C", alpha = 0.25) +
  geom_point(data = ms, aes(x = xWhiff, y = whiff_obs, size = swings),
             colour = "#2C5F8A", alpha = 0.28, stroke = 0) +
  geom_abline(slope = 1, intercept = 0, colour = "grey35", linewidth = 0.6) +
  geom_smooth(data = ms, aes(x = xWhiff, y = whiff_obs, weight = swings),
              method = "loess", se = FALSE, colour = "#C0392B",
              linewidth = 1.1, formula = y ~ x) +
  scale_size_area(max_size = 3.2, guide = "none") +
  scale_x_continuous(labels = percent_format(accuracy = 1)) +
  scale_y_continuous(labels = percent_format(accuracy = 1)) +
  labs(title = "Predicted Against Observed Whiff Rate, by Matchup",
       subtitle = paste0("Gray band = 95% binomial interval at the median ", nmed,
                         " swings per matchup; red = weighted loess; black = identity"),
       x = "Predicted Whiff Rate (Matchup Score)", y = "Observed Whiff Rate") +
  theme_movement()
save_viz(p21, "fig21_pred_vs_obs_noiseband.png", width = 9, height = 6.5)

# ---- fig20: one hitter against every pitcher he faced -----------------------
foc_b <- ms[, .N, by = .(batter, batter_name)][order(-N)][1]
hb <- ms[batter == foc_b$batter][order(-xDamage)]
hb[, lab := factor(surname(pitcher_name), levels = rev(surname(pitcher_name)))]
if (nrow(hb) > 24) hb <- rbind(head(hb, 12), tail(hb, 12))

p20 <- ggplot(hb, aes(x = xDamage, y = lab)) +
  geom_segment(aes(x = median(ms$xDamage), xend = xDamage, yend = lab),
               colour = "grey80", linewidth = 0.5) +
  geom_point(aes(colour = xWhiff), size = 3.2) +
  geom_vline(xintercept = median(ms$xDamage), colour = COLS[["mid"]],
             linetype = "dashed", linewidth = 0.5) +
  scale_colour_gradient2(low = "#C0392B", mid = "grey75", high = "#2C5F8A",
                         midpoint = median(ms$xWhiff),
                         name = "Predicted whiff rate", labels = percent_format(accuracy = 1)) +
  labs(title = paste0(full_name(foc_b$batter_name),
                      ": Expected Damage per Swing, by Opposing Pitcher"),
       subtitle = paste0("Dashed line = league median matchup; further right is better for the hitter\n",
                         "Color is the predicted whiff rate in the same matchup; ",
                         "red favors the hitter, blue the pitcher"),
       x = "xDamage (Expected xwOBA per Swing)", y = NULL) +
  theme_movement() + legend_box() +
  theme(legend.key.width = unit(2, "lines"))
save_viz(p20, "fig20_hitter_slate.png", width = 9, height = 7)

# ---- fig22: the hitter x pitcher grid ---------------------------------------
tb <- ms[, .N, by = .(batter, batter_name)][order(-N)][1:14]
tp <- ms[batter %in% tb$batter, .N, by = .(pitcher, pitcher_name)][order(-N)][1:14]
gr <- ms[batter %in% tb$batter & pitcher %in% tp$pitcher]
cat(sprintf("  fig22 grid: %d of %d cells filled (%.0f%%)\n",
            nrow(gr), nrow(tb) * nrow(tp), 100 * nrow(gr) / (nrow(tb) * nrow(tp))))
if (nrow(gr) > 10) {
  gr[, `:=`(bl = surname(batter_name), pl = surname(pitcher_name))]
  p22 <- ggplot(gr, aes(x = pl, y = bl, fill = xDamage)) +
    geom_tile(colour = "white", linewidth = 0.6) +
    scale_fill_gradient2(low = "#2C5F8A", mid = "grey92", high = "#C0392B",
                         midpoint = median(ms$xDamage), name = "xDamage") +
    labs(title = "Matchup Grid: Expected Damage per Swing",
         x = "Pitcher", y = "Hitter") +
    theme_movement() + legend_top() +
    theme(axis.text.x = element_text(angle = 45, hjust = 1),
          panel.grid = element_blank(), legend.key.width = unit(2, "lines"))
  save_viz(p22, "fig22_matchup_grid.png", width = 9.5, height = 7)
} else {
  cat("  fig22 skipped: the top-14 x top-14 grid holds too few scored pairs to read\n")
}

# ---- fig19: the scouting card, by pitch type --------------------------------
cardf <- file.path(TABS, "T41_matchup_cards.csv")
if (!file.exists(cardf)) {
  cat("  T41_matchup_cards.csv absent -- rerun Stage 3 to build it. fig19 skipped.\n")
} else {
  t40 <- as.data.table(fread(cardf))
  foc <- t40[pair == t40[, .(s = swings[1]), by = pair][order(-s)][1]$pair]
  setorder(foc, -usage)
  foc[, pclass := pclass_of(pitch_type)]
  foc[, cls := factor(fifelse(pclass == "FB", "Fastballs",
                      fifelse(pclass == "BR", "Breaking Balls", "Offspeed")),
                      levels = names(CLASS_COLS))]
  foc[, pt := factor(pitch_type, levels = rev(pitch_type))]

  base <- function(d, x, ttl, fmt) {
    ggplot(d, aes(x = .data[[x]], y = pt, fill = cls)) +
      geom_col(width = 0.72, colour = "black", linewidth = 0.3) +
      geom_text(aes(label = fmt(.data[[x]])), hjust = -0.15, size = 3.4,
                fontface = "bold", colour = "grey20") +
      scale_fill_manual(values = CLASS_COLS, name = NULL, drop = FALSE) +
      scale_x_continuous(expand = expansion(mult = c(0, 0.22))) +
      labs(title = ttl, x = NULL, y = NULL) +
      theme_movement(11) +
      theme(axis.text.x = element_blank(), plot.title = element_text(size = 11),
            axis.text.y = element_text(face = "bold", size = 11))
  }
  pc <- percent_format(accuracy = 0.1)
  n3 <- function(v) sprintf("%.3f", v)

  LEG19 <- legend_box(11, vertical = TRUE)
  pA <- base(foc, "usage", "Usage", pc) + LEG19
  pB <- base(foc, "xWhiff", "Predicted Whiff Rate", pc) + LEG19 +
          theme(axis.text.y = element_blank())
  pC <- base(foc, "xDamage", "xDamage per Swing", n3) + LEG19 +
          theme(axis.text.y = element_blank())

  hdr <- sprintf("%s vs. %s", full_name(foc$batter_name[1]), full_name(foc$pitcher_name[1]))

  ttl <- wrap_elements(grid::textGrob(hdr, gp = grid::gpar(fontface = "bold", fontsize = 15)))

  p19 <- ttl / (pA | pB | pC) +
    plot_layout(heights = c(0.10, 1), guides = "collect")
  save_viz(p19, "fig19_matchup_card.png", width = 11, height = 5.2)
}

}


# #############################################################################
# PART F -- THE TEN FIGURES THE THESIS ACTUALLY USES
# #############################################################################
THESIS_FIGS <- c(
  "fig08_tracking_coverage.png", # Figure 1 - monthly bat-tracking coverage
  "fig16_pipeline.png", # Figure 2 - the three-stage pipeline
  "fig07_contact_depth_by_velocity.png", # Figure 3 - contact depth against velocity
  "fig14_pitch_family_map.png", # Figure 4 - the pitch-family map
  "fig21_pred_vs_obs_noiseband.png", # Figure 5 - predicted vs observed, noise band
  "fig19_matchup_card.png", # Figure 6 - Schwarber vs. Sale
  "fig20_hitter_slate.png", # Figure 7 - one hitter's slate
  "fig22_matchup_grid.png", # Figure 8 - the hitter x pitcher grid
  "fig18_borrow_by_depth.png", # Figure 9 - borrowing gain by pool depth
  "fig13_tto_bias_ablation.png" # Figure 10 - times-through-order bias
)

TFIG <- file.path(FIGS, "thesis")
unlink(TFIG, recursive = TRUE)
dir.create(TFIG, showWarnings = FALSE, recursive = TRUE)

cat("\n#### collecting the thesis figures ####\n\n")
miss_tf <- THESIS_FIGS[!file.exists(file.path(FIGS, THESIS_FIGS))]
for (i in seq_along(THESIS_FIGS)) {
  src <- file.path(FIGS, THESIS_FIGS[i])
  if (!file.exists(src)) { cat(sprintf("  MISSING  Figure %-2d  (%s)\n", i, THESIS_FIGS[i])); next }
  file.copy(src, file.path(TFIG, sprintf("Figure %d.png", i)), overwrite = TRUE)
  cat(sprintf("  Figure %-2d  <-  %s\n", i, THESIS_FIGS[i]))
}
if (length(miss_tf))
  cat(sprintf("\n  %d of 10 missing -- those stages did not run this time.\n", length(miss_tf)))
cat("\nthesis figures written to", TFIG, "\n")

