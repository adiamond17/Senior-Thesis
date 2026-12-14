# =============================================================================
# 01_timing.R - STAGE 1: the swing-timing measure
# =============================================================================
# **Run this file second**

source("C:/Users/andre/Documents/Documents/Syracuse/SENIOR YEAR/Senior Thesis/code/00_data.R")
suppressPackageStartupMessages({ library(xgboost); library(dplyr) })
set.seed(1123)

# Features: everything knowable about the pitch before the swing
PITCH_FEAT <- c("release_speed","effective_speed","release_extension","release_spin_rate",
                "spin_axis","release_pos_x","release_pos_z","release_pos_y",
                "pfx_x","pfx_z","plate_x","plate_z","vx0","vy0","vz0","ax","ay","az",
                "sz_top","sz_bot","arm_angle","api_break_z_with_gravity",
                "api_break_x_arm","api_break_x_batter_in")

KEEP <- c("season","game_date","game_pk","at_bat_number","pitch_number","batter","pitcher",
          "pitch_type","description","balls","strikes","stand","p_throws",
          "launch_speed","launch_angle","launch_speed_angle",
          "estimated_woba_using_speedangle","bat_speed","attack_angle","swing_path_tilt",
          # The three pre-contact bat-tracking fields that were being ingested by 00_data.R
          # and then dropped here, so nothing downstream could ever use them. Coverage is
          # identical to bat_speed and attack_angle (97.4% from 2025), they describe the
          # swing rather than its result, and they are the data this project exists to use
          "swing_length","attack_direction",
          # miss_distance is not pre-contact: Statcast records it only when the bat misses,
          # so it is present on 23% of swings and its presence IS the whiff. It can never be
          # a pitch-level predictor. It is carried for ONE legitimate use - a hitter-level
          # trait, "when this batter misses, by how much", built from prior seasons only and
          # shrunk by his whiff count like every other profile term
          "miss_distance",
          "intercept_ball_minus_batter_pos_y_inches","is_swing","is_bunt","is_whiff","has_bt",
          PITCH_FEAT)

cat("loading...\n")
d <- arrow::open_dataset(SC) %>% select(all_of(unique(KEEP))) %>% collect() %>% as.data.table()
setnames(d, "intercept_ball_minus_batter_pos_y_inches", "intercept_pt")

# Times through the order, computed on all pitches before any swing filter is applied -
# counting PAs from swings alone would skip plate appearances the hitter never offered in.
# It is carried downstream but is not a predictor here: rule 3 keeps the expected-intercept
# baseline free of situation, so that the residual measures the hitter and not the context
d <- add_tto(d)
cat("times-through-order attached | swings by exposure:\n")
print(d[is_swing == TRUE & is_bunt == FALSE,
        .(swings = .N, whiff = round(mean(is_whiff), 4)), by = tto][order(tto)])

# THE SAMPLE, AND THE SELECTION PROBLEM IT USED TO CREATE

# This stage used to keep only fully tracked swings, and because everything downstream
# reads what it saves, that restriction propagated through the entire project. It is not
# innocuous. Coverage climbs from 85% in the first half-season to 97% by 2025, and the
# dropped swings differ from the kept ones in a way that reverses:

#     2023  kept-minus-dropped whiff rate  -0.0192
#     2024                                 -0.0095
#     2025                                 +0.0967
#     2026                                 +0.0820

# Pooled, those cancel to a reassuring +0.0136 and the restriction looks harmless. Per
# season it is nothing of the kind: the sign flip says the missingness mechanism changed
# as Hawk-Eye matured, so it is not missing-at-random and it does not average out

# The fix, and its logic. The restriction is unavoidable for the timing residual - you
# cannot compute a bat-ball intercept for a swing the bat was not tracked on. It is
# entirely avoidable for everything else. Whether a swing missed is recorded for all of
# them. So the sample is now every non-bunt swing with a classified pitch type, and the
# tracking requirement is confined to the one quantity that genuinely needs it:

#   - the expected-intercept model is fit on tracked swings only (it must be)
#   - timing_resid is therefore NA on untracked swings, and stays NA
#   - every other column, whiff above all, is kept for every swing

# Downstream, shrink_mean() counts non-missing values, so a hitter's whiff profile is
# estimated from all his swings while his timing profile is estimated from the tracked
# ones, each shrunk by its own sample size. b_n and b_n_trk carry the two counts

# What this does not fix: tracking loss within a hitter still biases his mechanics
# profile, because those can only ever come from tracked swings. Per-hitter coverage runs
# p05 0.865 / median 0.949, so the residual exposure is small but real, and
# 05_diagnostics.R tests whether a hitter's coverage correlates with his timing estimate
sw <- d[is_swing == TRUE & is_bunt == FALSE & !is.na(pitch_type) & pitch_type != ""]
sw[, tracked := has_bt == TRUE & !is.na(intercept_pt)]

# MISS DISTANCE IS WHIFF-ONLY - asserted here rather than believed. The downstream
# profile feature is justified entirely by this being true: if miss_distance were ever
# present on a swing that made contact, averaging it per hitter would leak contact
# information into a whiff model. Print the cross-tab so the claim is on the record, and
# stop the run if a contacted swing ever carries one
md <- sw[tracked == TRUE, .(swings = .N, with_miss_distance = sum(!is.na(miss_distance))),
         by = .(whiffed = is_whiff)][order(whiffed)]
cat("\nmiss_distance availability by outcome:\n"); print(md)

# It is not quite whiff only, which is worth knowing rather than assuming. 21 of 857,750
# contacted swings carry a miss_distance - 0.002%. Far too few to move any aggregate, but
# a feature defined as "mean miss distance when he misses" should have no exceptions at
# all, so they are cleared rather than averaged in. The descriptions are printed because
# which contacted swings they are is the difference between a tracking artifact and a
# definition mismatch, and the reader should be able to see which
n_contact <- sum(sw$tracked & !sw$is_whiff)
stray <- sw[tracked == TRUE & is_whiff == FALSE & !is.na(miss_distance)]
if (nrow(stray)) {
  cat(sprintf("\n  %d contacted swings carry a miss_distance (%.4f%% of contacted swings):\n",
              nrow(stray), 100 * nrow(stray) / n_contact))
  print(stray[, .N, by = description][order(-N)])
  # A trace is a quirk. A large share would mean the field's definition had changed, and
  # the entire case for using it as a whiff-conditional trait would need rethinking -
  # so that case is made to fail loudly rather than silently absorb a schema change
  stopifnot(nrow(stray) / n_contact < 0.001)
  sw[is_whiff == FALSE, miss_distance := NA_real_]
  cat("  cleared -- miss_distance is now whiff-only by construction\n")
}
cat(sprintf("  present on %.2f%% of whiffs\n",
            100 * md[whiffed == TRUE, with_miss_distance / swings]))

sw[, pt_code := as.integer(factor(pitch_type))]
sw[, stand_n := as.integer(stand == "R")]
sw[, phand_n := as.integer(p_throws == "R")]
MODEL_FEAT <- c(PITCH_FEAT, "pt_code", "stand_n", "phand_n")
cat(sprintf("swings: %s | bat-tracked: %s (%.2f%%)\n",
            format(nrow(sw), big.mark=","), format(sum(sw$tracked), big.mark=","),
            100*mean(sw$tracked)))

# Positions of the tracked rows. The model is fitted and scored on these; every index
# below is a position within this vector, so a row can never be scored with another
# row's prediction through a mismatched subset
ti <- which(sw$tracked)
X <- as.matrix(sw[ti, ..MODEL_FEAT])
y <- sw$intercept_pt[ti]

season_trk <- sw$season[ti]
train_p <- which(season_trk %in% c(2023, 2024, 2025))
test_p <- which(season_trk == 2026)
val_p <- sample(train_p, floor(0.15 * length(train_p)))
fit_p <- setdiff(train_p, val_p)
cat(sprintf("train %s | valid %s | test(2026) %s   [tracked swings only]\n",
            format(length(fit_p), big.mark=","), format(length(val_p), big.mark=","),
            format(length(test_p), big.mark=",")))

# ---- Expected intercept model ----------------------------------------------
# One parameter set, used for the full model and for every fold below, so the only
# thing that differs between the two scoring paths is which rows the scorer was shown
XGB_PARAMS <- list(objective = "reg:squarederror", eta = 0.05, max_depth = 7,
                   subsample = 0.8, colsample_bytree = 0.8, min_child_weight = 20,
                   nthread = 4)

cat("\nfitting E[intercept | pitch]...\n")
dfit <- xgb.DMatrix(X[fit_p, ], label = y[fit_p])
dval <- xgb.DMatrix(X[val_p, ], label = y[val_p])
m <- xgb.train(
  params = XGB_PARAMS,
  data = dfit, nrounds = 1500, watchlist = list(valid = dval),
  early_stopping_rounds = 50, print_every_n = 200, verbose = 1)

# ---- Out-of-fold scoring for the training seasons --------------------------
K <- 5
set.seed(4242)
fold     <- sample(rep_len(1:K, length(train_p)))
pred_trk <- numeric(length(y))
pred_trk[test_p] <- predict(m, xgb.DMatrix(X[test_p, , drop = FALSE]))

cat(sprintf("\nout-of-fold scoring, K = %d, over %s training-season swings\n",
            K, format(length(train_p), big.mark = ",")))
for (k in seq_len(K)) {
  hold_k <- train_p[fold == k]
  keep_k <- train_p[fold != k]
  vk <- sample(keep_k, floor(0.15 * length(keep_k)))
  fk <- setdiff(keep_k, vk)
  mk <- xgb.train(
    params = XGB_PARAMS,
    data = xgb.DMatrix(X[fk, ], label = y[fk]), nrounds = 1500,
    watchlist = list(valid = xgb.DMatrix(X[vk, ], label = y[vk])),
    early_stopping_rounds = 50, print_every_n = 500, verbose = 1)
  pred_trk[hold_k] <- predict(mk, xgb.DMatrix(X[hold_k, , drop = FALSE]))
  cat(sprintf("  fold %d/%d: %s rows scored out-of-fold, %d rounds\n",
              k, K, format(length(hold_k), big.mark = ","), mk$best_iteration))
  flush(stdout())
  rm(mk); invisible(gc())
}
stopifnot(all(pred_trk != 0))

# Scored into the tracked rows only; untracked swings keep NA, which is what makes the
# downstream shrinkage estimate mechanics from the tracked subset and whiff from all
sw[, pred_intercept := NA_real_]
set(sw, i = ti, j = "pred_intercept", value = pred_trk)
sw[, timing_resid := intercept_pt - pred_intercept]
stopifnot(identical(which(is.na(sw$timing_resid)), which(!sw$tracked)))

r2 <- function(p) 1 - sum((y[p] - pred_trk[p])^2) / sum((y[p] - mean(y[p]))^2)
cat(sprintf("\nR2  2023-25 out-of-fold %.3f | TEST 2026 %.3f\n", r2(train_p), r2(test_p)))
cat(sprintf("residual sd: %.2f in (raw intercept sd %.2f in)\n",
            sd(sw$timing_resid, na.rm = TRUE), sd(y)))

# How much the optimism was worth
pred_in <- predict(m, xgb.DMatrix(X[train_p, , drop = FALSE]))
yt <- y[train_p]
r2_in <- 1 - sum((yt - pred_in)^2) / sum((yt - mean(yt))^2)
r2_oof <- 1 - sum((yt - pred_trk[train_p])^2) / sum((yt - mean(yt))^2)
sd_in <- sd(yt - pred_in)
sd_oof <- sd(yt - pred_trk[train_p])
cat(sprintf("\n==== OPTIMISM REMOVED (2023-25 rows, scored both ways) ====\n"))
cat(sprintf("  R2          in-sample %.4f -> out-of-fold %.4f  (%+.4f)\n",
            r2_in, r2_oof, r2_oof - r2_in))
cat(sprintf("  residual sd in-sample %.4f -> out-of-fold %.4f in (%+.1f%%)\n",
            sd_in, sd_oof, 100 * (sd_oof / sd_in - 1)))
fwrite(data.table(
  quantity = c("R2", "residual_sd_inches"),
  in_sample = round(c(r2_in, sd_in), 4),
  out_of_fold = round(c(r2_oof, sd_oof), 4),
  change = round(c(r2_oof - r2_in, sd_oof - sd_in), 4),
  pct_change = round(100 * c(r2_oof / r2_in - 1, sd_oof / sd_in - 1), 2)),
  file.path(TABS, "T44_oof_vs_insample.csv"))
cat("  wrote T44_oof_vs_insample.csv\n")

cat("\ntop 12 features:\n")
imp <- xgb.importance(model = m)
print(head(imp[, .(Feature, Gain = round(Gain, 4))], 12))

# ---- Does the residual predict outcomes? (2026 holdout only) ---------------
# The residual is only useful if being early or late actually costs something. Deciles
# on a season the model never saw: whiff rate should be worst at both extremes (a
# U-shape), because a swing can miss by being too far out front or too far behind
cat("\n==== VALIDATION on 2026 holdout ====\n")
te <- sw[ti[test_p]] # tracked 2026 swings: the only rows with a residual to decile
te[, dec := cut(timing_resid, quantile(timing_resid, seq(0, 1, .1)),
                include.lowest = TRUE, labels = paste0("D", 1:10))]
val <- te[, .(swings = .N,
              resid_mid = round(median(timing_resid), 1),
              whiff_pct = round(100*mean(is_whiff), 1),
              exit_velo = round(mean(launch_speed, na.rm = TRUE), 1),
              barrel_pct = round(100*mean(launch_speed_angle == 6, na.rm = TRUE), 1),
              xwoba = round(mean(estimated_woba_using_speedangle, na.rm = TRUE), 3)),
          by = dec][order(dec)]
print(val)
fwrite(val, file.path(TABS, "T15_timing_residual_deciles_2026.csv"))

# ---- Is timing a stable hitter trait? --------------------------------------
cat("\n==== RELIABILITY: is timing a hitter trait? ====\n")
# Tracked swings only - an untracked swing has no residual to be reliable about
trk <- sw[tracked == TRUE]
bs <- trk[, .(n = .N, mean_resid = mean(timing_resid), sd_resid = sd(timing_resid)),
          by = .(batter, season)]
yoy <- merge(bs[season < 2026], bs[season > 2023][, .(batter, season_next = season,
                                                      mean_next = mean_resid, n_next = n)],
             by = "batter", allow.cartesian = TRUE)[season_next == season + 1]

rel <- rbindlist(lapply(c(100, 200, 400), function(thr) {
  s <- yoy[n >= thr & n_next >= thr]
  data.table(min_swings = thr, pairs = nrow(s),
             r_year_over_year = round(cor(s$mean_resid, s$mean_next), 3))
}))
print(rel)

# split-half within season, as a cleaner reliability estimate
sh <- trk[, .(half = ifelse(seq_len(.N) %% 2 == 0, "a", "b"), timing_resid),
          by = .(batter, season)][, .(m = mean(timing_resid), n = .N),
                                  by = .(batter, season, half)]
shw <- dcast(sh, batter + season ~ half, value.var = c("m", "n"))
shw <- shw[n_a >= 100 & n_b >= 100]
r_half <- cor(shw$m_a, shw$m_b)
cat(sprintf("\nsplit-half r = %.3f over %d batter-seasons (>=100 swings per half)\n",
            r_half, nrow(shw)))
cat(sprintf("Spearman-Brown full-sample reliability = %.3f\n", 2*r_half/(1 + r_half)))

cat("\nspread of batter timing means (2026, >=200 swings):\n")
b26 <- bs[season == 2026 & n >= 200]
print(round(quantile(b26$mean_resid, c(.05,.25,.5,.75,.95)), 2))

# ---- Save -------------------------------------------------------------------
# `tracked` is saved so every downstream stage can see, rather than infer, which rows
# carry swing mechanics. bat_speed / attack_angle / swing_path_tilt / timing_resid are
# NA exactly where it is false
xgb.save(m, file.path(MODELS, "intercept_model.xgb"))
arrow::write_parquet(
  sw[, .(season, game_pk, at_bat_number, pitch_number, batter, pitcher, pitch_type,
         balls, strikes, stand, p_throws, description, is_whiff, tracked,
         tto, tto_cap, prior_pitches_game,
         intercept_pt, pred_intercept, timing_resid, bat_speed, attack_angle,
         swing_path_tilt, swing_length, attack_direction, miss_distance,
         launch_speed, launch_angle, launch_speed_angle,
         estimated_woba_using_speedangle)],
  file.path(MODELS, "swings_scored.parquet"), compression = "zstd")
cat(sprintf("\nsaved %s swings (%s tracked, %s with timing_resid)\n",
            format(nrow(sw), big.mark=","), format(sum(sw$tracked), big.mark=","),
            format(sum(!is.na(sw$timing_resid)), big.mark=",")))
fwrite(rel, file.path(TABS, "T16_timing_reliability.csv"))
cat("\nsaved intercept_model.xgb + swings_scored.parquet\n")

