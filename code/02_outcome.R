# =============================================================================
# 02_outcome.R - STAGE 2: predicting swing outcomes
# =============================================================================
# **Run this file third**

source("C:/Users/andre/Documents/Documents/Syracuse/SENIOR YEAR/Senior Thesis/code/00_data.R")
suppressPackageStartupMessages({ library(xgboost); library(lme4); library(dplyr) })

# Rscript block-buffers stdout when it is piped to a file, so a crash discards whatever
# had not been flushed and the log appears to stop pages earlier than it really did.
# Every progress line goes through say(), which flushes, so the log always shows the last
# thing that actually completed
say <- function(...) { cat(sprintf(...)); flush(stdout()) }
lap <- function(tag) say("    [%s] %s\n", format(Sys.time(), "%H:%M:%S"), tag)
t_all <- Sys.time()


# #############################################################################
# PART A -- BOOSTED OUTCOME MODELS
# #############################################################################
set.seed(2026)
t0 <- Sys.time()

say("\n#### PART A: boosted outcome models ####\n\nloading...\n")
d <- load_swings()
say("swings: %s\n", format(nrow(d), big.mark = ","))

say("\nbuilding leakage-free profiles...\n")
mod <- build_model_frame(d)
rm(d); invisible(gc())

F_BT_NEW <- c(F_BT_NEW_BAT, F_BT_MISS_BAT, F_BT_MISS_PIT)
wo <- function(x) setdiff(x, F_BT_NEW)

SETS <- list(
  "1. pitch + context" = F_PITCH,
  "2. + batter overall profile" = c(F_PITCH, wo(F_BATTER)),
  "3. + batter profile by class" = c(F_PITCH, wo(F_BATTER), wo(F_BCLASS)),
  "4. + pitcher profile" = c(F_PITCH, wo(F_BATTER), wo(F_BCLASS), wo(F_PITCHER)),
  "5. + swing shape (len/dir/tilt)" = c(F_PITCH, wo(F_BATTER), wo(F_BCLASS), wo(F_PITCHER),
                                           F_BT_NEW_BAT),
  "6. + miss distance, hitter side" = c(F_PITCH, wo(F_BATTER), wo(F_BCLASS), wo(F_PITCHER),
                                           F_BT_NEW_BAT, F_BT_MISS_BAT),
  "7. + miss distance, pitcher (full)" = F_FULL)

# A rung that silently equals the one below it means a feature group went missing from the
# frame rather than earning nothing - a bug that would read as a finding
stopifnot(all(diff(lengths(SETS)) > 0))
say("\nladder rungs (features each): %s\n", paste(lengths(SETS), collapse = " -> "))

tr <- mod[season %in% c(2024, 2025)]
te <- mod[season == 2026]
rm(mod); invisible(gc())
say("\ntrain %s (2024-25) | test %s (2026)\n",
    format(nrow(tr), big.mark = ","), format(nrow(te), big.mark = ","))

# ---- CHECKPOINTING ---------------------------------------------------------
CKPT <- file.path(MODELS, "ckpt")
dir.create(CKPT, showWarnings = FALSE, recursive = TRUE)

TUNE <- list(eta = 0.05, max_depth = 6, subsample = 0.8, colsample_bytree = 0.8,
             min_child_weight = 50, nthread = 4, early_stopping = 40L)

ck_sig <- function(feats) list(
  ntr = nrow(tr), nte = nrow(te), nf = length(feats),
  tune = TUNE,
  src = as.character(file.mtime(file.path(MODELS, "swings_scored.parquet"))))

ck_get <- function(tag, feats, need = character()) {
  f <- file.path(CKPT, paste0(tag, ".rds"))
  if (!file.exists(f)) return(NULL)
  x <- tryCatch(readRDS(f), error = function(e) NULL)
  if (is.null(x) || !identical(x$sig, ck_sig(feats))) return(NULL)
  if (length(need) && !all(need %in% names(x$val))) return(NULL)
  x$val
}
ck_put <- function(tag, feats, val) {
  saveRDS(list(sig = ck_sig(feats), val = val), file.path(CKPT, paste0(tag, ".rds")))
}

run <- function(feats, label, target, obj, nrounds = 2000) {
  vi <- sample(nrow(tr), floor(0.15 * nrow(tr)))
  Xtr <- as.matrix(tr[-vi, ..feats]); Xv <- as.matrix(tr[vi, ..feats]); Xte <- as.matrix(te[, ..feats])
  m <- xgb.train(
    params = c(TUNE[c("eta","max_depth","subsample","colsample_bytree",
                      "min_child_weight","nthread")],
               list(objective = obj,
                    eval_metric = if (obj == "binary:logistic") "logloss" else "rmse")),
    data = xgb.DMatrix(Xtr, label = tr[[target]][-vi]), nrounds = nrounds,
    watchlist = list(v = xgb.DMatrix(Xv, label = tr[[target]][vi])),
    early_stopping_rounds = TUNE$early_stopping, verbose = 0)
  p <- predict(m, xgb.DMatrix(Xte))
  # Predictions on the validation rows are kept too. They are the only out-of-sample data
  # that is not the test season, which makes them the one honest place to fit a calibrator:
  # the booster never trained on them, and using 2026 would mean fitting a correction on
  # the test set and then reporting the test set as corrected
  pv <- predict(m, xgb.DMatrix(Xv))
  # Importance is taken here, while the booster handle is certainly live. Pulling it out
  # later - after other fits and their garbage collections - is what xgboost 1.7 does
  # not reliably survive
  imp <- xgb.importance(model = m)
  list(model = m, pred = p, best = m$best_iteration, label = label, feats = feats, imp = imp,
       pred_val = pv, y_val = tr[[target]][vi])
}

# ---- A1. P(whiff | swing) ---------------------------------------------------
say("\n==== A1. P(whiff | swing), tested on 2026 ====\n")
base_rate <- mean(te$whiff)

res <- vector("list", length(SETS))
for (i in seq_along(SETS)) {
  nm <- names(SETS)[i]
  cached <- ck_get(sprintf("whiff_%d", i), SETS[[i]],
                   need = c("pred","best","imp","pred_val","y_val"))
  if (!is.null(cached)) {
    res[[i]] <- cached
    lap(sprintf("whiff %d/%d: RESUMED from checkpoint (%d rounds, AUC %.4f)",
                i, length(SETS), cached$best, auc(te$whiff, cached$pred)))
    next
  }
  lap(sprintf("whiff %d/%d: %s (%d features)", i, length(SETS), nm, length(SETS[[i]])))
  set.seed(2026L + i)
  res[[i]] <- run(SETS[[i]], nm, "whiff", "binary:logistic")
  lap(sprintf("whiff %d/%d done: %d rounds, AUC %.4f", i, length(SETS),
              res[[i]]$best, auc(te$whiff, res[[i]]$pred)))
  if (i == length(SETS)) {
    xgb.save(res[[i]]$model, file.path(MODELS, "whiff_model.xgb"))
    lap("whiff_model.xgb saved")
  }
  ck_put(sprintf("whiff_%d", i), SETS[[i]],
         res[[i]][c("pred","best","label","feats","imp","pred_val","y_val")])
  res[[i]]$model <- NULL
  invisible(gc())
}

w_tab <- rbindlist(lapply(res, function(r) data.table(
  features = r$label, n_feat = length(r$feats), rounds = r$best,
  AUC = round(auc(te$whiff, r$pred), 4),
  logloss = round(logloss(te$whiff, r$pred), 5))))
w_tab[, AUC_gain_vs_pitch_only := round(AUC - AUC[1], 4)]
print(w_tab); flush(stdout())
say("\n2026 whiff base rate: %.3f | intercept-only logloss: %.5f\n",
    base_rate, logloss(te$whiff, rep(base_rate, nrow(te))))

# The last rung, not a hardcoded index. This read res[[4]] while the ladder had four
# rungs, which was correct then and silently wrong the moment it grew to seven: the
# booster written to disk is res[[length(SETS)]] (see the fitting loop), so a fixed 4
# here would report one model's statistics while Stage 3 scored with another
full <- res[[length(SETS)]]
say("\ntop 15 features, full model:\n")
print(head(full$imp[, .(Feature, Gain = round(Gain, 4))], 15)); flush(stdout())

# The profile block can only help where the profile is actually well estimated
# Break the lift out by how much prior history the hitter has
say("\nAUC by depth of batter profile history (pitch-only vs full):\n")
te[, p_pitch_only := res[[1]]$pred]
te[, p_full := full$pred]
te[, hist_bucket := cut(b_n, c(-1, 0, 200, 600, 1500, Inf),
                        labels = c("none","1-200","201-600","601-1500","1500+"))]
print(te[, .(swings = .N,
             auc_pitch_only = round(auc(whiff, p_pitch_only), 4),
             auc_full = round(auc(whiff, p_full), 4),
             gain = round(auc(whiff, p_full) - auc(whiff, p_pitch_only), 4)),
         by = hist_bucket][order(hist_bucket)]); flush(stdout())

# CALIBRATION BY DECILE. The model is well behaved through D8 and over-confident at the
# top: D9 and D10 run several points high. That residual over-prediction is roughly
# constant in level, survives every rung, and is not caused by the exposure features
say("\ncalibration (2026, full model):\n")
te[, p_whiff := full$pred]
te[, pb := cut(p_whiff, quantile(p_whiff, seq(0, 1, .1)), include.lowest = TRUE,
               labels = paste0("D", 1:10))]
print(te[, .(swings = .N, predicted = round(mean(p_whiff), 3),
             actual = round(mean(whiff), 3)), by = pb][order(pb)]); flush(stdout())

# ---- POST-HOC CALIBRATION --------
say("\n==== calibration: over-confidence, or a different season? ====\n")
lo <- function(p) { p <- pmin(pmax(p, 1e-6), 1 - 1e-6); log(p / (1 - p)) }

dec_tab <- function(y, p, lab) {
  d <- data.table(y = y, p = p)
  d[, dec := cut(p, quantile(p, seq(0, 1, .1)), include.lowest = TRUE, labels = paste0("D", 1:10))]
  d[, .(sample = lab, n = .N, predicted = round(mean(p), 4), actual = round(mean(y), 4),
        bias = round(mean(p) - mean(y), 4)), by = dec][order(dec)]
}
cal_cmp <- rbind(dec_tab(full$y_val, full$pred_val, "validation (2024-25, held out)"),
                 dec_tab(te$whiff,   full$pred,     "test (2026)"))
print(dcast(cal_cmp, dec ~ sample, value.var = "bias")); flush(stdout())

bias_val <- mean(full$pred_val) - mean(full$y_val)
bias_te <- mean(full$pred) - mean(te$whiff)
say("\n  overall bias on validation : %+.4f\n", bias_val)
say("  overall bias on 2026       : %+.4f\n", bias_te)
say("  -> %s\n", if (abs(bias_val) > 0.5 * abs(bias_te))
      "the bias is present OUT OF SAMPLE within the training seasons: genuine over-confidence"
    else
      "validation is comparatively calibrated: the 2026 bias is mostly a SEASON difference")

# Platt scaling: two parameters on the log-odds scale, fitted on ~100k validation rows, so
# it cannot overfit. Deliberately not isotonic - a monotone step function has far more
# freedom and would absorb season-specific noise that will not reproduce
platt <- glm(y ~ x, data = data.table(y = full$y_val, x = lo(full$pred_val)),
             family = binomial)
say("\n  Platt coefficients (fitted on validation only): intercept %+.4f | slope %.4f\n",
    coef(platt)[1], coef(platt)[2])
say("  slope < 1 means the raw predictions are too EXTREME and get pulled toward the middle.\n")

te[, p_full_cal := predict(platt, newdata = data.table(x = lo(full$pred)), type = "response")]

cal_res <- data.table(
  version = c("raw", "Platt-calibrated"),
  bias = round(c(mean(full$pred) - mean(te$whiff), mean(te$p_full_cal) - mean(te$whiff)), 5),
  logloss = round(c(logloss(te$whiff, full$pred), logloss(te$whiff, te$p_full_cal)), 5),
  AUC = round(c(auc(te$whiff, full$pred), auc(te$whiff, te$p_full_cal)), 4))
say("\n==== effect on 2026, which the calibrator never saw ====\n")
print(cal_res); flush(stdout())
say("\n  AUC is unchanged by construction -- Platt is monotone, so it cannot reorder anything.\n")
say("  Calibration is the only thing that can move. If bias and logloss do not improve,\n")
say("  the miscalibration is not learnable from the training seasons and should be\n")
say("  reported as a season-shift limitation rather than patched.\n")

say("\n  calibrated bias by decile of the RAW prediction:\n")
print(dec_tab(te$whiff, te$p_full_cal, "2026 calibrated")); flush(stdout())

fwrite(cal_res, file.path(TABS, "T39_calibration.csv"))
saveRDS(list(coef = coef(platt), fitted_on = "validation rows of the 2024-25 training split",
             n = length(full$y_val), bias_val = bias_val, bias_te = bias_te),
        file.path(MODELS, "whiff_calibrator.rds"))

# CALIBRATION BY EXPOSURE
say("\ncalibration by times through the order (2026, full model):\n")
tto_tab <- te[, .(swings = .N, predicted = round(mean(p_whiff), 4),
                  actual = round(mean(whiff), 4),
                  bias = round(mean(p_whiff) - mean(whiff), 4)), by = tto][order(tto)]
print(tto_tab); flush(stdout())
say("overall 2026 bias: %+.4f\n", mean(te$p_whiff) - mean(te$whiff))
fwrite(tto_tab, file.path(TABS, "T29_times_through_order.csv"))

stopifnot(file.exists(file.path(MODELS, "whiff_model.xgb")))

# ---- A2. contact quality | ball in play -------------------------------------
say("\n==== A2. xwOBA on contact, tested on 2026 ====\n")
trc <- tr[in_play == TRUE & !is.na(estimated_woba_using_speedangle)]
tec <- te[in_play == TRUE & !is.na(estimated_woba_using_speedangle)]
say("train %s | test %s batted balls\n",
    format(nrow(trc), big.mark = ","), format(nrow(tec), big.mark = ","))

run_c <- function(feats, label) {
  vi <- sample(nrow(trc), floor(0.15 * nrow(trc)))
  m <- xgb.train(
    params = c(TUNE[c("eta","max_depth","subsample","colsample_bytree",
                      "min_child_weight","nthread")],
               list(objective = "reg:squarederror")),
    data = xgb.DMatrix(as.matrix(trc[-vi, ..feats]),
                       label = trc$estimated_woba_using_speedangle[-vi]),
    nrounds = 800,
    watchlist = list(v = xgb.DMatrix(as.matrix(trc[vi, ..feats]),
                                     label = trc$estimated_woba_using_speedangle[vi])),
    early_stopping_rounds = TUNE$early_stopping, verbose = 0)
  p <- predict(m, xgb.DMatrix(as.matrix(tec[, ..feats])))
  y <- tec$estimated_woba_using_speedangle
  data.table(features = label, rounds = m$best_iteration,
             RMSE = round(sqrt(mean((y - p)^2)), 5),
             R2 = round(1 - sum((y - p)^2)/sum((y - mean(y))^2), 4))
}
c_list <- vector("list", length(SETS))
for (i in seq_along(SETS)) {
  cached <- ck_get(sprintf("contact_%d", i), SETS[[i]])
  if (!is.null(cached)) {
    c_list[[i]] <- cached
    lap(sprintf("contact %d/%d: RESUMED from checkpoint (%d rounds)", i, length(SETS), cached$rounds))
    next
  }
  lap(sprintf("contact %d/%d: %s", i, length(SETS), names(SETS)[i]))
  set.seed(3026L + i)
  c_list[[i]] <- run_c(SETS[[i]], names(SETS)[i])
  ck_put(sprintf("contact_%d", i), SETS[[i]], c_list[[i]])
  invisible(gc())
}
c_tab <- rbindlist(c_list)
print(c_tab); flush(stdout())

# Persist 2026 predictions from every rung so downstream evaluations never refit
arrow::write_parquet(
  data.table(game_pk = te$game_pk, at_bat_number = te$at_bat_number,
             pitch_number = te$pitch_number, batter = te$batter, pitcher = te$pitcher,
             pitch_type = te$pitch_type, pclass = te$pclass, whiff = te$whiff,
             b_n = te$b_n, bc_n = te$bc_n,
             release_speed = te$release_speed, plate_x = te$plate_x, plate_z = te$plate_z,
             zone = te$zone, balls = te$balls, strikes = te$strikes,
             stand = te$stand, p_throws = te$p_throws,
             tto = te$tto, tto_cap = te$tto_cap, prior_pitches_game = te$prior_pitches_game,
             p_pitch = res[[1]]$pred, p_bat = res[[2]]$pred,
             ## p_full tracks `full` above (the last rung), never a fixed index.
             p_batclass = res[[3]]$pred, p_full = full$pred,
             ## Both versions persisted. p_full stays the raw model output so Stage 3's
             ## reload check still compares like with like; p_full_cal is available to any
             ## analysis that wants the corrected scale.
             p_full_cal = te$p_full_cal),
  file.path(MODELS, "test_predictions_2026.parquet"), compression = "zstd")

fwrite(w_tab, file.path(TABS, "T17_whiff_model_2026.csv"))
fwrite(c_tab, file.path(TABS, "T18_contact_model_2026.csv"))
say("\nPart A complete: whiff_model.xgb + T17/T18/T29  (%.1f min)\n",
    as.numeric(difftime(Sys.time(), t0, units = "mins")))

rm(tr, te, trc, tec, res, full, c_list); invisible(gc())


# #############################################################################
# PART B -- HIERARCHICAL MODEL
# #############################################################################

# Part A predicts well but cannot tell you how much of whiff variation belongs to the
# hitter, to the pitcher, or to the pitch. This fits the same outcome as a hierarchical
# logistic regression with crossed random effects so those quantities are estimated
# directly, with uncertainty

# The key term is the random slope on pitch class within batter:
#    (1 + pclass | batter)

set.seed(515)
t0 <- Sys.time()
say("\n\n#### PART B: hierarchical model ####\n\n")

N_SAMPLE <- 150000

# Only the handful of pitch columns this specification uses. glmer builds its own
# interpretable terms rather than consuming the whole characteristic set
say("loading...\n")
d <- load_swings(pitch_cols = c("plate_x","plate_z","release_speed",
                                "pfx_x","pfx_z","sz_top","sz_bot"))

# glmer cannot carry NA predictors the way xgboost can, so this drops a handful of rows
# Parts A and C keep. The samples are therefore NOT identical across parts; the count is
# printed below so the difference is on the record rather than discovered later
n_pre <- nrow(d)
d <- d[!is.na(plate_x) & !is.na(plate_z) & !is.na(release_speed)]
say("dropped %d rows with missing location/velocity that Parts A and C retain\n",
    n_pre - nrow(d))
d[, pclass := factor(pclass, levels = c("FB","BR","OS"))]

# Distance outside the strike zone - one interpretable location term instead of a
# raw coordinate, since whiff risk rises with how far off the plate a pitch is
d[, zdist := pmax(0, abs(plate_x) - 0.83)]
d[, vdist := pmax(0, plate_z - sz_top, sz_bot - plate_z)]
d[, out_of_zone := sqrt(zdist^2 + vdist^2)]
d[, height_rel  := (plate_z - (sz_bot + sz_top)/2) / (sz_top - sz_bot)]
d[, same_hand   := as.integer(stand == p_throws)]
d[, two_strikes := as.integer(strikes == 2)]
# Exposure as a factor rather than a slope: the per-time-through odds ratios are directly
# quotable, and nothing justifies assuming the effect is linear in exposure. The top level
# is 4+ because a fifth time through occurs 14 times in four seasons; the pooling rule and
# its justification live with TTO_CAP in 00_data.R
d[, tto_f := factor(tto_cap, levels = 1:TTO_CAP)]

z <- function(x) as.numeric(scale(x))
for (v in c("release_speed","pfx_x","pfx_z","out_of_zone","height_rel","plate_x"))
  set(d, j = paste0("z_", v), value = z(d[[v]]))

tr_all <- d[season %in% c(2024, 2025)]
te     <- d[season == 2026]
tr <- tr_all[sample(.N, min(N_SAMPLE, .N))]
say("fit sample %s of %s train swings | test %s\n",
    format(nrow(tr), big.mark=","), format(nrow(tr_all), big.mark=","),
    format(nrow(te), big.mark=","))
say("batters %d | pitchers %d\n", uniqueN(tr$batter), uniqueN(tr$pitcher))

# ---- models ----
# nAGQ = 0 uses a faster penalised-IRLS approximation to the likelihood. Standard for
# large crossed designs; slightly less exact than full Laplace but tractable here
f_base <- whiff ~ z_release_speed + z_pfx_x + z_pfx_z + z_out_of_zone + z_height_rel +
                  z_plate_x + pclass + two_strikes + same_hand + tto_f

# glmer fits are the expensive un-cached part of this stage - roughly 35 minutes each,
# three of them - so they are checkpointed on the same terms as the boosted models. A
# merMod is a plain S4 object with no external pointer, so saveRDS round-trips it safely
# (unlike an xgb.Booster). The signature picks up the fit sample size, so changing
# N_SAMPLE or rerunning Stage 1 invalidates them automatically
fit_glmer <- function(tag, form, dat = tr) {
  # nrow(dat) joins the key so a fit on a SUBSET cannot be resumed as if it were the
  # full-sample fit - m4 below deliberately uses fewer rows
  key <- c(all.vars(form), paste0("nrows", nrow(dat)))
  cached <- ck_get(tag, key)
  if (!is.null(cached)) { lap(sprintf("%s: RESUMED from checkpoint", tag)); return(cached) }
  tt <- system.time(mm <- glmer(form, data = dat, family = binomial, nAGQ = 0,
                                control = glmerControl(optimizer = "bobyqa")))
  say("  %.1f min\n", tt[["elapsed"]]/60)
  ck_put(tag, key, mm)
  mm
}

say("\n[1] intercepts only: (1|batter) + (1|pitcher)\n")
m1 <- fit_glmer("glmer_m1", update(f_base, . ~ . + (1 | batter) + (1 | pitcher)))

say("\n[2] + batter random slope on pitch class: (1 + pclass | batter) + (1|pitcher)\n")
m2 <- fit_glmer("glmer_m2", update(f_base, . ~ . + (1 + pclass | batter) + (1 | pitcher)))

# [3] CURVATURE
say("\n[3] + quadratic location/movement terms (tests whether curvature inflates the\n")
say("    batter variance components)\n")
f_curv <- update(f_base, . ~ . + I(z_plate_x^2) + I(z_height_rel^2) +
                   I(z_release_speed^2) + I(z_pfx_x^2) + I(z_pfx_z^2))
m3 <- fit_glmer("glmer_m3", update(f_curv, . ~ . + (1 + pclass | batter) + (1 | pitcher)))

# [4] WITHIN-PLATE-APPEARANCE DEPENDENCE
say("\n[4] one randomly chosen pitch per plate appearance (removes within-PA dependence)\n")
tr[, pa_id := paste(game_pk, at_bat_number)]
set.seed(808)
tr_pa <- tr[tr[, .I[sample(.N, 1L)], by = pa_id]$V1]
say("    %s rows -> %s independent plate appearances\n",
    format(nrow(tr), big.mark=","), format(nrow(tr_pa), big.mark=","))
m4 <- fit_glmer("glmer_m4", update(f_base, . ~ . + (1 + pclass | batter) + (1 | pitcher)),
                dat = tr_pa)

say("\n==== does curvature change the variance components? ====\n")
vc2 <- as.data.table(VarCorr(m2))[, .(grp, var1, var2, sd_linear = round(sdcor, 4))]
vc3 <- as.data.table(VarCorr(m3))[, .(grp, var1, var2, sd_curved = round(sdcor, 4))]
vcc <- merge(vc2, vc3, by = c("grp","var1","var2"), all = TRUE, sort = FALSE)
vcc[, pct_change := round(100*(sd_curved - sd_linear)/sd_linear, 1)]
print(vcc); flush(stdout())
say("\n  LRT, linear vs curved fixed effects:\n")
print(anova(m2, m3)); flush(stdout())
say("\n  VERDICT: %s\n",
    if (max(abs(vcc$pct_change), na.rm = TRUE) < 10)
      "components move <10% -- the thesis claim is robust to the misspecification"
    else
      "components move materially -- the linear specification was inflating them, report the curved fit")

# THE STABILITY RANGE
# Profile and bootstrap intervals on a variance component cost hours on a model this size
# and were not run, so the SDs are point estimates. But three fits now exist under
# genuinely different assumptions - linear fixed effects, curved fixed effects, and one
# independent pitch per plate appearance - and the spread across them is an honest
# sensitivity range even though it is not a confidence interval. Say which it is
say("\n==== variance components across all three specifications ====\n")
vc4 <- as.data.table(VarCorr(m4))[, .(grp, var1, var2, sd_oneperPA = round(sdcor, 4))]
vca <- merge(vcc[, .(grp, var1, var2, sd_linear, sd_curved)], vc4,
             by = c("grp","var1","var2"), all = TRUE, sort = FALSE)
vca[, range_pct := round(100*(pmax(sd_linear, sd_curved, sd_oneperPA, na.rm = TRUE) -
                              pmin(sd_linear, sd_curved, sd_oneperPA, na.rm = TRUE)) /
                         sd_linear, 1)]
print(vca); flush(stdout())
say("\n  This is a SENSITIVITY RANGE across specifications, NOT a confidence interval.\n")
say("  %s\n",
    if (max(vca$range_pct, na.rm = TRUE) < 15)
      "All three agree within 15% -- the between-hitter variation is not an artefact of either assumption."
    else
      "The specifications disagree materially -- report the range, not a single SD.")

# CONVERGENCE AND SINGULARITY
say("\n==== convergence diagnostics ====\n")
for (nm in c("m1","m2","m3","m4")) {
  mm <- get(nm)
  cw <- mm@optinfo$conv$lme4$messages
  say("  %s: singular = %-5s | optimizer = %-7s | warnings = %s\n",
      nm, isSingular(mm), mm@optinfo$optimizer,
      if (is.null(cw)) "none" else paste(cw, collapse = "; "))
}

say("\n==== does the pitch-class slope earn its place? ====\n")
print(anova(m1, m2)); flush(stdout())

say("\n==== variance components ====\n")
print(VarCorr(m2)); flush(stdout())

vc <- as.data.table(VarCorr(m2))
say("\nbetween-player SD on the log-odds scale:\n")
print(vc[, .(group = grp, term = var1, term2 = var2, sd = round(sdcor, 4))]); flush(stdout())

say("\n==== fixed effects ====\n")
fe <- summary(m2)$coefficients
print(round(fe, 4)); flush(stdout())

say("\n==== odds ratios (95%% Wald) ====\n")
or <- data.table(term = rownames(fe), OR = exp(fe[,1]),
                 lo = exp(fe[,1] - 1.96*fe[,2]), hi = exp(fe[,1] + 1.96*fe[,2]))
print(or[, .(term, OR = round(OR,3), lo = round(lo,3), hi = round(hi,3))]); flush(stdout())

# ---- holdout comparison ----
# allow.new.levels: players unseen in the fit sample fall back to the fixed effects,
# which is the correct partial-pooling behaviour for an unknown player
p1 <- predict(m1, newdata = te, type = "response", allow.new.levels = TRUE)
p2 <- predict(m2, newdata = te, type = "response", allow.new.levels = TRUE)
p3 <- predict(m3, newdata = te, type = "response", allow.new.levels = TRUE)
cmp <- data.table(
  model = c("H1 random intercepts", "H2 + pitch-class slope", "H3 + curved fixed effects"),
  AUC = round(c(auc(te$whiff, p1), auc(te$whiff, p2), auc(te$whiff, p3)), 4),
  logloss = round(c(logloss(te$whiff, p1), logloss(te$whiff, p2), logloss(te$whiff, p3)), 5))
say("\n==== 2026 holdout, hierarchical models ====\n")
print(cmp); flush(stdout())

# Read the boosted model's score from the table Part A just wrote rather than quoting a
# number typed in by hand. A hard-coded constant here was from a pre-exposure run and
# would have silently misreported the comparison after any refit
t17 <- file.path(TABS, "T17_whiff_model_2026.csv")
if (file.exists(t17)) {
  x <- as.data.table(fread(t17))[.N]
  say("\n(for reference, XGBoost full model from Part A: AUC %.4f, logloss %.5f)\n",
      x$AUC, x$logloss)
} else say("\n(T17 not found -- run Part A first for the boosted-model comparison)\n")

fwrite(cmp, file.path(TABS, "T19_hierarchical_holdout.csv"))

fwrite(vca, file.path(TABS, "T20_variance_components.csv"))
saveRDS(m2, file.path(MODELS, "glmer_whiff.rds"))
saveRDS(m3, file.path(MODELS, "glmer_whiff_curved.rds"))
say("\nPart B complete: glmer_whiff.rds + T19/T20  (%.1f min)\n",
    as.numeric(difftime(Sys.time(), t0, units = "mins")))

rm(d, tr, tr_pa, tr_all, te, m1, m2, m3, m4, p1, p2, p3); invisible(gc())


# #############################################################################
# PART C -- CONDITIONAL-ON-PITCH EVALUATION
# #############################################################################

say("\n\n#### PART C: conditional-on-pitch evaluation ####\n\n")
t0 <- Sys.time()

p <- as.data.table(arrow::read_parquet(file.path(MODELS, "test_predictions_2026.parquet")))
say("2026 test swings: %s\n", format(nrow(p), big.mark = ","))

MODS <- c("p_pitch" = "1. pitch + context", "p_bat" = "2. + batter overall",
          "p_batclass" = "3. + batter by class", "p_full" = "4. + pitcher (full)")

# ---- define "the same pitch" ------------------------------------------------
p[, velo_bin := round(release_speed / 3) * 3]
p <- p[!is.na(velo_bin) & !is.na(zone)]
# Stance belongs in the key. Statcast's zone is defined from the catcher's view, not
# relative to the batter, so the shadow zones pool mirror-image pitches: zone 11 is
# up-and-IN to a right-handed hitter and up-and-AWAY to a left-handed one (35,046 RHH
# and 51,663 LHH swings land in it). Without stance a "bin" could contain two pitches a
# hitter experiences as opposites, and the within-bin AUC would credit the model for
# separating handedness rather than hitters. Adding it costs absolute discrimination
# (0.6858 -> 0.6784 for pitch-only) and raises the gain attributable to the hitter
# (0.0290 -> 0.0311), which is the direction that matters
p[, bin := paste(pitch_type, velo_bin, zone, strikes, stand, sep = "|")]

# A bin is usable only if it holds both outcomes and enough swings to rank within
bstat <- p[, .(n = .N, whiffs = sum(whiff)), by = bin]
good <- bstat[n >= 30 & whiffs >= 3 & (n - whiffs) >= 3, bin]
pb <- p[bin %in% good]
say("usable bins: %s | swings retained: %s (%.1f%% of test)\n",
    format(length(good), big.mark=","), format(nrow(pb), big.mark=","),
    100*nrow(pb)/nrow(p))
say("median swings per bin: %d\n", as.integer(median(bstat[bin %in% good]$n)))

# ---- pooled within-bin AUC --------------------------------------------------
# Pool by concordant pairs rather than averaging bin AUCs, so a bin with 500 swings
# counts more than one with 30. This is a stratified concordance index
pair_stats <- function(y, s) {
  n1 <- as.numeric(sum(y == 1)); n0 <- as.numeric(sum(y == 0))
  if (n1 == 0 || n0 == 0) return(c(conc = NA_real_, pairs = 0))
  r <- rank(s)
  conc <- sum(r[y == 1]) - n1 * (n1 + 1) / 2
  c(conc = conc, pairs = n1 * n0)
}

res <- rbindlist(lapply(names(MODS), function(m) {
  st <- pb[, as.list(pair_stats(whiff, get(m))), by = bin]
  st <- st[pairs > 0]
  data.table(model = MODS[[m]],
             within_bin_AUC = round(sum(st$conc) / sum(st$pairs), 4),
             mean_bin_AUC = round(mean(st$conc / st$pairs), 4),
             bins = nrow(st))
}))
res[, gain_vs_pitch_only := round(within_bin_AUC - within_bin_AUC[1], 4)]
say("\n==== CONDITIONAL-ON-PITCH: can the model rank HITTERS? ====\n")
print(res); flush(stdout())
say("\n0.500 = cannot distinguish hitters facing the same pitch.\n")

# ---- how much does the model separate hitters on an identical pitch? --------
say("\n==== spread of predicted whiff probability WITHIN a bin ====\n")
spread <- pb[, .(n = .N,
                 sd_pitch = sd(p_pitch), sd_full = sd(p_full),
                 rng_pitch = quantile(p_pitch, .9) - quantile(p_pitch, .1),
                 rng_full = quantile(p_full, .9) - quantile(p_full, .1)), by = bin]
say("  median within-bin SD   : pitch-only %.4f | full %.4f  (%.1fx)\n",
    median(spread$sd_pitch), median(spread$sd_full),
    median(spread$sd_full)/median(spread$sd_pitch))
say("  median within-bin P10-P90: pitch-only %.4f | full %.4f  (%.1fx)\n",
    median(spread$rng_pitch), median(spread$rng_full),
    median(spread$rng_full)/median(spread$rng_pitch))

# ---- does it work better where the profile is deep? ------------------------
say("\n==== within-bin AUC by depth of batter history ====\n")
pb[, hist := cut(b_n, c(-1, 0, 200, 600, 1500, Inf),
                 labels = c("none","1-200","201-600","601-1500","1500+"))]
hb <- rbindlist(lapply(levels(pb$hist), function(h) {
  s <- pb[hist == h]
  if (nrow(s) < 500) return(NULL)
  a <- function(m) { st <- s[, as.list(pair_stats(whiff, get(m))), by = bin][pairs > 0]
                     sum(st$conc)/sum(st$pairs) }
  data.table(history = h, swings = nrow(s),
             pitch_only = round(a("p_pitch"), 4), full = round(a("p_full"), 4),
             gain = round(a("p_full") - a("p_pitch"), 4))
}))
print(hb); flush(stdout())

# ---- a worked example: one pitch, every hitter ------------------------------
say("\n==== worked example: the most common single pitch bin ====\n")
top_bin <- bstat[bin %in% good][order(-n)][1]
ex <- pb[bin == top_bin$bin]
say("bin: %s  (pitch type | velo | zone | strikes | stance), n = %d\n",
    top_bin$bin, nrow(ex))
bh <- ex[, .(swings = .N, pred_whiff = mean(p_full), actual = mean(whiff)),
         by = batter][swings >= 5][order(-pred_whiff)]
say("hitters with >=5 swings on this pitch: %d\n", nrow(bh))
say("model's predicted whiff rate ranges %.3f to %.3f across them\n",
    min(bh$pred_whiff), max(bh$pred_whiff))
say("\n  5 most vulnerable (model):\n"); print(head(bh[, .(batter, swings,
      pred_whiff = round(pred_whiff,3), actual = round(actual,3))], 5))
say("\n  5 least vulnerable (model):\n"); print(tail(bh[, .(batter, swings,
      pred_whiff = round(pred_whiff,3), actual = round(actual,3))], 5))

fwrite(res, file.path(TABS, "T21_conditional_on_pitch_auc.csv"))
fwrite(hb,  file.path(TABS, "T22_conditional_auc_by_history.csv"))
say("\nPart C complete: T21/T22  (%.1f min)\n",
    as.numeric(difftime(Sys.time(), t0, units = "mins")))

say("\n==== STAGE 2 COMPLETE in %.1f min ====\n",
    as.numeric(difftime(Sys.time(), t_all, units = "mins")))

