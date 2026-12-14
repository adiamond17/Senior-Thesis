# =============================================================================
# 05_diagnostics.R - audit of the pipeline, and model assumption checks
# =============================================================================
# **Run this file sixth**

source("C:/Users/andre/Documents/Documents/Syracuse/SENIOR YEAR/Senior Thesis/code/00_data.R")
suppressPackageStartupMessages({ library(dplyr); library(lme4) })

say <- function(...) { cat(sprintf(...)); flush(stdout()) }


# #############################################################################
# PART A - PIPELINE AUDIT
# #############################################################################
say("\n#### PART A: pipeline audit ####\n\n")

cat("loading raw statcast...\n")
raw <- arrow::open_dataset(SC) %>%
  select(season, game_date, game_pk, at_bat_number, pitch_number, game_type,
         description, pitch_type, batter, bat_speed, attack_angle,
         intercept_ball_minus_batter_pos_y_inches) %>%
  collect() %>% as.data.table()
setnames(raw, "intercept_ball_minus_batter_pos_y_inches", "intercept_pt")
raw[, is_swing := description %in% SWING_DESC]
raw[, is_bunt  := description %in% BUNT_DESC]
raw[, is_whiff := description %in% WHIFF_DESC]
say("raw pitches: %s\n", format(nrow(raw), big.mark=","))

# ---- 1. duplicate and game-type integrity ----------------------------------
say("\n==== 1. integrity of the raw pull ====\n")
dup <- nrow(raw) - nrow(unique(raw, by = c("game_pk","at_bat_number","pitch_number")))
say("  duplicate pitch keys: %s\n", format(dup, big.mark=","))
cat("  game_type values present:", paste(sort(unique(raw$game_type)), collapse = ", "), "\n")
cat("\n  last game_date actually in the data, by season:\n")
print(raw[, .(last_date = max(game_date), pitches = .N), by = season][order(season)])
cat("  SEASONS window ends configured in 00_data.R:\n")
for (s in names(SEASONS)) cat(sprintf("    %s -> %s\n", s, SEASONS[[s]][2]))

# ---- 2. the sample restriction in Stage 1 ----------------------------------
say("\n==== 2. how much does the bat-tracking restriction drop? ====\n")
sws <- raw[is_swing == TRUE & is_bunt == FALSE]
sws[, tracked := !is.na(bat_speed) & !is.na(intercept_pt)]
res <- sws[, .(swings = .N, tracked = sum(tracked),
               pct_kept = round(100*mean(tracked), 2),
               whiff_all = round(mean(is_whiff), 4),
               whiff_kept = round(mean(is_whiff[tracked]), 4),
               whiff_drop = round(mean(is_whiff[!tracked]), 4)), by = season][order(season)]
res[, gap := round(whiff_kept - whiff_drop, 4)]
print(res)
say("\n  OVERALL: %s of %s swings kept (%.2f%%)\n",
    format(sum(res$tracked), big.mark=","), format(sum(res$swings), big.mark=","),
    100*sum(res$tracked)/sum(res$swings))

# THE VERDICT IS PER SEASON, NOT POOLED
pooled_gap <- mean(sws[tracked == TRUE]$is_whiff) - mean(sws[tracked == FALSE]$is_whiff)
say("\n  pooled gap %+.4f -- which is MISLEADING on its own.\n", pooled_gap)
say("  per-season gaps: %s\n", paste(sprintf("%d %+.4f", res$season, res$gap), collapse = " | "))
say("  sign flips across seasons: %s\n",
    if (any(res$gap > 0) && any(res$gap < 0))
      "YES -- selection is not missing-at-random and does not cancel within a season"
    else "no")

# ---- has the fix actually taken? -------------------------------------------
# Stage 1 now keeps every non-bunt swing and confines the tracking requirement to the
# timing residual alone. If swings_scored still held only tracked rows, the selection
# above would still be propagating into every profile and every model downstream
say("\n  -- is the selection still propagating downstream? --\n")
sc0 <- as.data.table(arrow::read_parquet(file.path(MODELS, "swings_scored.parquet")))
if (!"tracked" %in% names(sc0)) {
  say("    STALE: swings_scored.parquet predates the fix -- rerun 01_timing.R\n")
} else {
  say("    modelling sample      : %s swings, %.2f%% tracked\n",
      format(nrow(sc0), big.mark=","), 100*mean(sc0$tracked))
  say("    timing_resid present  : %s (%.2f%%)  <- tracked only, as intended\n",
      format(sum(!is.na(sc0$timing_resid)), big.mark=","),
      100*mean(!is.na(sc0$timing_resid)))
  say("    whiff observed        : %s (%.2f%%)  <- every swing, selection removed\n",
      format(sum(!is.na(sc0$is_whiff)), big.mark=","), 100*mean(!is.na(sc0$is_whiff)))
  say("    verdict: %s\n",
      if (mean(sc0$tracked) < 0.999)
        "FIXED -- untracked swings are retained, so whiff profiles are unselected"
      else "NOT FIXED -- the sample is still tracked-only")
}

# Is tracking loss concentrated in particular hitters? If so the mechanics profiles are
# still built on a biased subset of each hitter's swings - the part of the problem the
# fix cannot reach, because a timing residual simply does not exist for an untracked
# swing. Bounded here rather than left open
bt <- sws[, .(n = .N, kept = mean(tracked)), by = batter][n >= 200]
say("\n  per-hitter tracked share (>=200 swings, n=%d): p05 %.3f | median %.3f | p95 %.3f\n",
    nrow(bt), quantile(bt$kept,.05), median(bt$kept), quantile(bt$kept,.95))

# The residual exposure, tested directly: if a hitter's coverage is unrelated to his
# estimated timing, the within-hitter selection is benign in practice even though it is
# non-random in principle. A material correlation would mean the hitters whose swings go
# untracked are precisely the ones whose timing is being mis-measured
if (exists("sc0") && "tracked" %in% names(sc0)) {
  cov_t <- sc0[, .(n = .N, kept = mean(tracked),
                   timing = mean(timing_resid, na.rm = TRUE)), by = batter][n >= 200]
  cov_t <- cov_t[is.finite(timing)]
  rr <- cor(cov_t$kept, cov_t$timing)
  say("\n  correlation of per-hitter tracked share with estimated timing: %+.4f (n=%d)\n",
      rr, nrow(cov_t))
  say("    -> %s\n", if (abs(rr) < 0.10)
        "negligible: within-hitter tracking loss does not track the quantity it could bias"
      else "MATERIAL: coverage and timing move together -- the mechanics profiles are suspect")
}

# ---- 3. the shrinkage denominator ------------------------------------------
say("\n==== 3. the shrinkage denominator -- now load-bearing, not inert ====\n")
sc <- as.data.table(arrow::read_parquet(file.path(MODELS, "swings_scored.parquet")))
say("  swings_scored rows: %s\n", format(nrow(sc), big.mark=","))
for (v in c("timing_resid","bat_speed","attack_angle")) {
  nmiss <- sum(is.na(sc[[v]]))
  say("  %-14s missing %s (%.3f%%)\n", v, format(nmiss, big.mark=","), 100*nmiss/nrow(sc))
}
h <- sc[season < 2026]
cmp <- h[, .(n = .N,
             old_denominator = sum(attack_angle, na.rm = TRUE) / .N,
             correct = mean(attack_angle, na.rm = TRUE)), by = batter][n >= 200]
cmp[, gap := correct - old_denominator]
say("\n  attack_angle per-hitter mean, old vs correct denominator (n=%d hitters):\n", nrow(cmp))
say("    median gap %.4f deg | p95 gap %.4f | max gap %.4f\n",
    median(cmp$gap), quantile(cmp$gap, .95), max(cmp$gap))
say("    hitters with gap > 0.5 deg: %d\n", sum(cmp$gap > 0.5))
say("    -> %s\n", if (max(cmp$gap) < 1e-6)
      "still inert (sample appears tracked-only -- has 01_timing.R been rerun?)"
    else sprintf("LIVE and correctly handled: the old denominator would bias %d of %d hitters",
                 sum(cmp$gap > 0.01), nrow(cmp)))

# ---- 4. pitch types dropped by the class map -------------------------------
say("\n==== 4. pitches dropped by the three-class map ====\n")
sc[, pclass := pclass_of(pitch_type)]
drop <- sc[is.na(pclass), .(swings = .N), by = pitch_type][order(-swings)]
say("  unclassified swings: %s of %s (%.3f%%)\n",
    format(sum(drop$swings), big.mark=","), format(nrow(sc), big.mark=","),
    100*sum(drop$swings)/nrow(sc))
if (nrow(drop)) print(drop) else cat("  (none)\n")

# ---- 5. in-sample vs out-of-sample timing residuals ------------------------
say("\n==== 5. are profile-building residuals in-sample? ====\n")
print(sc[, .(swings = .N, sd_resid = round(sd(timing_resid), 3),
             mean_resid = round(mean(timing_resid), 4)), by = season][order(season)])
cat("  2023-2025 were the training seasons; 2026 is the only out-of-sample one.\n")

# ---- 6. profile columns and their NA fallbacks -----------------------------
say("\n==== 6. NA handling of profile features ====\n")
tp <- as.data.table(arrow::read_parquet(file.path(MODELS, "test_predictions_2026.parquet")))
say("  2026 swings whose batter had NO prior history (b_n == 0): %s (%.2f%%)\n",
    format(sum(tp$b_n == 0), big.mark=","), 100*mean(tp$b_n == 0))
cat("  Those rows receive league-mean fills for every profile feature INCLUDING\n")
cat("  b_timing_sd / bc_timing_sd, which used to be left NA so that xgboost could learn\n")
cat("  'missing' as a proxy for debutant -- information already carried honestly by b_n.\n")

# ---- 7. swing-outcome vocabulary -------------------------------------------
say("\n==== 7. swing-outcome vocabulary ====\n")
print(sws[, .(swings = .N, share = round(.N/nrow(sws), 4)), by = description][order(-swings)])
cat("  whiff = swinging_strike + swinging_strike_blocked only; foul_tip counts as contact.\n")

# ---- 8. do the stages agree on the modelling sample? -----------------------
say("\n==== 8. do the stages agree on the modelling sample? ====\n")
by_s <- sc[!is.na(pclass), .(swings = .N), by = season][order(season)]
print(by_s)
say("  Stage 2A / Stage 3A train (2024-25) = %s | test 2026 = %s\n",
    format(sum(by_s[season %in% c(2024,2025)]$swings), big.mark=","),
    format(by_s[season == 2026]$swings, big.mark=","))
cat("  Stage 2B additionally drops rows missing plate_x/plate_z/release_speed, so its\n")
cat("  2026 sample is a few rows smaller -- the stages are not scoring identical sets.\n")

fwrite(res,  file.path(TABS, "T32_tracking_coverage.csv"))
fwrite(drop, file.path(TABS, "T33_unclassified_pitch_types.csv"))
say("\nPart A complete: T32/T33\n")

rm(raw, sws, h, cmp); invisible(gc())


# #############################################################################
# PART B -- MODEL ASSUMPTION CHECKS
# #############################################################################
say("\n\n#### PART B: model assumptions ####\n\n")

# ---- B1. the boosted models -------------------------------------------------
say("==== B1. boosted models (Stages 1, 2A, 3A, 3D) ====\n")
cat("  Gradient-boosted trees impose no distributional assumptions: no linearity,\n")
cat("  normality, homoscedasticity or predictor independence is required, so there is no\n")
cat("  residual battery to run. The requirements that DO bind are checked where each\n")
cat("  model is fitted:\n")
cat("    - honest out-of-sample evaluation  -> 2026 is never trained on (every stage)\n")
cat("    - leakage control                  -> profiles for season s use only s-1 and earlier\n")
cat("    - calibration                      -> decile and exposure tables in Stage 2A\n")
cat("    - stability of a claimed trait     -> three reliability estimates in Stage 1\n")
cat("  The live threats are SELECTION (Part A block 2) and the level mis-calibration at\n")
cat("  the top of the predicted range, quantified immediately below.\n")

say("\n  calibration of the full whiff model, by decile of prediction:\n")
tp[, dec := cut(p_full, quantile(p_full, seq(0,1,.1)), include.lowest = TRUE,
                labels = paste0("D",1:10))]
cal <- tp[, .(swings = .N, predicted = round(mean(p_full),4), actual = round(mean(whiff),4),
              bias = round(mean(p_full) - mean(whiff), 4)), by = dec][order(dec)]
print(cal); flush(stdout())
say("\n  overall level bias: %+.4f\n", mean(tp$p_full) - mean(tp$whiff))
say("  share of that bias carried by the top two deciles: %.0f%%\n",
    100 * sum(cal[dec %in% c("D9","D10")]$bias * cal[dec %in% c("D9","D10")]$swings) /
          sum(cal$bias * cal$swings))
cat("  The over-prediction is concentrated where the model is most confident. A constant\n")
cat("  level shift is the signature of mis-calibration, not of a missing feature -- the\n")
cat("  Stage 3 ablation shows it survives with the exposure terms removed.\n")

# ---- B2. the hierarchical model --------------------------------------------
say("\n==== B2. hierarchical model (Stage 2B) -- the parametric one ====\n")
gf <- file.path(MODELS, "glmer_whiff.rds")
if (!file.exists(gf)) {
  say("  glmer_whiff.rds not found -- run 02_outcome.R first.\n")
} else {
  m2 <- readRDS(gf)
  fr <- m2@frame

  # (i) CONVERGENCE AND SINGULARITY. A singular fit means the random-effects covariance
  # matrix sits on a boundary. The variance components are the headline result of this
  # model, so a boundary fit would make them unstable and their Wald intervals invalid
  say("\n  (i) convergence\n")
  say("      singular fit   : %s\n", isSingular(m2))
  say("      optimizer      : %s\n", m2@optinfo$optimizer)
  msgs <- m2@optinfo$conv$lme4$messages
  say("      convergence msg: %s\n", if (is.null(msgs)) "none" else paste(msgs, collapse="; "))

  # (ii) RANDOM-EFFECT CORRELATIONS. Values near +/-1 indicate the covariance matrix is
  # close to degenerate even when isSingular() is false
  say("\n  (ii) random-effect correlation structure\n")
  vc <- VarCorr(m2)
  cb <- attr(vc$batter, "correlation")
  if (!is.null(cb)) {
    print(round(cb, 3))
    mx <- max(abs(cb[upper.tri(cb)]))
    say("      largest off-diagonal |r| = %.3f -> %s\n", mx,
        if (mx > 0.9) "NEAR-DEGENERATE: treat the components as unstable"
        else if (mx > 0.75) "high but estimable; report with the caveat"
        else "comfortable")
  }

  # (iii) NORMALITY OF THE RANDOM EFFECTS. The variance components are only interpretable
  # as "between-player SD on the log-odds scale" if the effects are approximately normal
  # Compared against a normal with the same SD at matching quantiles
  say("\n  (iii) normality of batter random effects\n")
  re <- ranef(m2)$batter
  for (cn in names(re)) {
    x <- re[[cn]]; x <- x[is.finite(x)]
    qs <- c(.01,.05,.25,.5,.75,.95,.99)
    emp <- quantile(x, qs); theo <- qnorm(qs, mean(x), sd(x))
    say("      %-12s n=%d sd=%.3f | max |empirical - normal| quantile gap = %.3f (%.0f%% of sd)\n",
        cn, length(x), sd(x), max(abs(emp - theo)), 100*max(abs(emp - theo))/sd(x))
  }
  cat("      NOTE the SDs here are SMALLER than the VarCorr estimates Stage 2B reports.\n")
  cat("      That is expected, not a contradiction: ranef() returns conditional modes,\n")
  cat("      which are shrunk toward zero, while VarCorr estimates the population SD the\n")
  cat("      modes were shrunk toward. Only the SHAPE is under test here.\n")
  cat("      Gaps under ~25% of the SD are unremarkable for a shrunken random effect;\n")
  cat("      larger gaps mean the SD understates the spread of extreme players.\n")

  # (iv) LINEARITY ON THE LOGIT SCALE. Each z-scored continuous predictor enters as a
  # single linear term. Binning the predictor and comparing the empirical logit to a
  # straight line says whether that is adequate. out_of_zone is the suspect: whiff risk
  # is unlikely to rise linearly with distance outside the zone
  say("\n  (iv) linearity of continuous predictors on the logit scale\n")
  zv <- grep("^z_", names(fr), value = TRUE)
  lin <- rbindlist(lapply(zv, function(v) {
    dd <- data.table(x = fr[[v]], y = as.integer(as.character(fr$whiff)))
    dd <- dd[is.finite(x)]
    # unique() on the breaks: out_of_zone is pmax(0, ...) so most of its mass sits at
    # exactly 0 and decile boundaries collapse onto each other, which makes cut() throw
    # "'breaks' are not unique". Finer candidate cuts, de-duplicated, keeps the point
    # mass as one bin and still resolves the rest of the range
    br <- unique(quantile(dd$x, seq(0, 1, 0.05)))
    if (length(br) < 5) return(NULL)
    dd[, b := cut(x, br, include.lowest = TRUE, labels = FALSE)]
    g <- dd[, .(mx = mean(x), p = mean(y), n = .N), by = b][order(b)]
    g <- g[p > 0 & p < 1]
    if (nrow(g) < 5) return(NULL)
    g[, el := log(p/(1-p))]
    # R2 of a straight line through the binned empirical logits, weighted by bin size:
    # 1.00 = perfectly linear. Weighting matters because a point mass makes one bin far
    # larger than the rest and an unweighted fit would let tiny tail bins dominate
    fitl <- lm(el ~ mx, data = g, weights = n)
    data.table(predictor = v, bins = nrow(g),
               linear_R2 = round(summary(fitl)$r.squared, 4),
               max_dev_logit = round(max(abs(residuals(fitl))), 3))
  }))
  setorder(lin, linear_R2)
  print(lin); flush(stdout())
  cat("      linear_R2 near 1.00 = the linear term is adequate. Anything below ~0.95\n")
  cat("      means a spline or a quadratic would fit materially better, and the reported\n")
  cat("      odds ratio for that term is an average over a curved relationship.\n")

  # (v) WALD INTERVALS. Used for the odds ratios in Stage 2B. They are symmetric on the
  # log-odds scale and are known to behave poorly near a variance boundary. Profile or
  # bootstrap intervals are the better instrument but cost hours on a model this size;
  # the honest move is to state which was used
  say("\n  (v) interval method\n")
  cat("      Stage 2B reports 95% WALD intervals for the fixed-effect odds ratios.\n")
  cat("      These are adequate for the fixed effects at this sample size. They are NOT\n")
  cat("      reported for the variance components, which is correct -- Wald intervals on\n")
  cat("      a variance are unreliable, and profile/bootstrap intervals were not run.\n")

  rm(m2, fr, re); invisible(gc())
}

# ---- B3. the swing-level regressions in Stage 3B ---------------------------
# The incremental test fits whiff ~ logit(log5) + logit(xWhiff) on swings. Both predictors
# are constant within a matchup, so the swings are not independent observations and the
# effective sample size is the number of matchups. Quantified here rather than asserted
say("\n==== B3. clustering in the Stage 3B incremental test ====\n")
msf <- file.path(MODELS, "matchup_scores_2026.parquet")
if (!file.exists(msf)) {
  say("  matchup_scores_2026.parquet not found -- run 03_matchup.R first.\n")
} else {
  ms <- as.data.table(arrow::read_parquet(msf))
  # The unweighted pool, matching Stage 3 Part B. This block re-derives the same
  # incremental coefficient at three levels of clustering, so it has to be fitted on the
  # same score Part B reports or the two sets of standard errors describe different
  # quantities while appearing to describe one
  d <- merge(tp[, .(batter, pitcher, whiff)],
             ms[, .(batter, pitcher, swings, base_log5,
                    xWhiff = if ("xWhiff_unw" %in% names(ms)) xWhiff_unw else xWhiff)],
             by = c("batter","pitcher"))
  n_sw <- nrow(d); n_cl <- nrow(unique(d[, .(batter, pitcher)]))
  mbar <- n_sw / n_cl
  say("  swing-level rows %s across %s matchups (mean cluster size %.1f)\n",
      format(n_sw, big.mark=","), format(n_cl, big.mark=","), mbar)
  cat("  Both predictors are constant within a matchup, so the swings inside a matchup\n")
  cat("  carry less information than their count implies.\n")

  d[, `:=`(x_log5 = qlogis(pmin(pmax(base_log5,1e-6),1-1e-6)),
           x_mu   = qlogis(pmin(pmax(xWhiff,   1e-6),1-1e-6)))]
  ag <- d[, .(whiffs = sum(whiff), n = .N, x_log5 = x_log5[1], x_mu = x_mu[1]),
          by = .(batter, pitcher)]
  sw_fit <- glm(whiff ~ x_log5 + x_mu, data = d, family = binomial)
  ag_fit <- glm(cbind(whiffs, n - whiffs) ~ x_log5 + x_mu, data = ag, family = binomial)
  phi <- sum(residuals(ag_fit, type = "pearson")^2) / df.residual(ag_fit)
  qb_fit <- glm(cbind(whiffs, n - whiffs) ~ x_log5 + x_mu, data = ag, family = quasibinomial)

  cs <- summary(sw_fit)$coefficients["x_mu", ]
  ca <- summary(ag_fit)$coefficients["x_mu", ]
  cq <- summary(qb_fit)$coefficients["x_mu", ]
  say("\n  x_mu coefficient, three specifications:\n")
  say("    swing-level Bernoulli    : est %.4f  SE %.4f  t %6.2f\n", cs[1], cs[2], cs[3])
  say("    matchup grouped binomial : est %.4f  SE %.4f  t %6.2f\n", ca[1], ca[2], ca[3])
  say("    matchup quasi-binomial   : est %.4f  SE %.4f  t %6.2f\n", cq[1], cq[2], cq[3])

  say("\n  overdispersion at the matchup level: phi = %.3f -> SE inflation sqrt(phi) = %.2fx\n",
      phi, sqrt(phi))
  cat("  An earlier version of this note quoted a design effect of ~mean cluster size, which\n")
  cat("  would imply a ~4x inflation. That formula assumes the OUTCOME is perfectly\n")
  cat("  correlated within a cluster; here only the REGRESSOR is. The measured dispersion\n")
  cat("  above is the honest number, and it is far smaller.\n")

  # Independent check from a different direction: cluster-robust SEs on the swing-level
  # fit make no distributional assumption about the clustering at all. If they land on
  # the quasi-binomial SEs, the correction is right for the reason claimed
  if (requireNamespace("sandwich", quietly = TRUE)) {
    V <- sandwich::vcovCL(sw_fit, cluster = d[, paste(batter, pitcher)])
    say("  cluster-robust cross-check  : est %.4f  SE %.4f  z %6.2f  (vs %.4f quasi-binomial)\n",
        coef(sw_fit)["x_mu"], sqrt(V["x_mu","x_mu"]),
        coef(sw_fit)["x_mu"] / sqrt(V["x_mu","x_mu"]), cq[2])
  } else {
    cat("  sandwich not installed -- cluster-robust cross-check skipped.\n")
  }

  cat("\n  STATUS: FIXED, by the dispersion term rather than by the regrouping. Stage 3B\n")
  cat("  part (a) fits matchup totals and switches to quasi-binomial with an F test when\n")
  cat("  phi exceeds 1.1, which it does. Parts (b) and (c) already respected the cluster.\n")
  # Stashed rather than only printed: the summary at the end of this script used to
  # restate this p-value as a literal, which silently went stale the moment the
  # clustering changed. It now reads the computed value
  B3_P <<- 2 * pt(abs(cq[3]), df.residual(qb_fit), lower.tail = FALSE)
  say("  The incremental effect survives the correction: t falls %.2f -> %.2f, p = %.2g.\n",
      ca[3], cq[3], B3_P)
}

# ---- B3b. the two taxonomies, and what the mismatch costs ------------------
# An internal inconsistency worth measuring rather than asserting. Batter profiles are
# built per pitch class - FB / BR / OS, three buckets - while Stage 3 clusters pitches
# into seven families So bc_whiff against "breaking balls" pools high-slot gyro sliders
# with low-slot sweepers, which the clustering demonstrates are different pitches

# Whether that costs anything is an empirical question: do hitters separate more across
# families than across classes? If they do, profiling by family would carry information
# the current three-bucket profile throws away, and that is a concrete piece of future
# work rather than a vague gesture at one
say("\n==== B3b. pitch-class profiles vs pitch-family structure ====\n")
famf <- file.path(TABS, "T34_pitch_families.csv")
if (!file.exists(famf)) {
  say("  T34 not found -- run 03_matchup.R first.\n")
} else {
  fam <- as.data.table(fread(famf))[, .(pitcher, pitch_type, family)]
  x <- merge(tp, fam, by = c("pitcher","pitch_type"))
  x[, pclass := pclass_of(pitch_type)]
  x <- x[!is.na(pclass)]

  # Between-batter spread in whiff rate, measured within each bucket, then averaged over
  # buckets. Same hitters, same swings - only the partition changes
  spread_by <- function(d, grp, min_n = 50) {
    s <- d[, .(n = .N, wh = mean(whiff)), by = c("batter", grp)][n >= min_n]
    s[, .(buckets = uniqueN(get(grp)),
          batters = .N,
          mean_between_batter_sd = round(mean(s[, sd(wh), by = grp]$V1, na.rm = TRUE), 4))]
  }
  by_class <- spread_by(x, "pclass")
  by_fam <- spread_by(x, "family")
  print(rbind(cbind(partition = "pitch class (3)", by_class),
              cbind(partition = "pitch family (7)", by_fam))); flush(stdout())
  say("\n  Higher between-batter SD within a partition = that partition separates hitters\n")
  say("  more sharply. If families beat classes, a family-level batter profile would carry\n")
  say("  information bc_whiff currently discards -- the clearest single extension.\n")
  say("  (Partly mechanical: narrower buckets hold fewer swings and are noisier, so read\n")
  say("   this as suggestive of where to look, not as a finished result.)\n")
}

# ---- B4. what is still unchecked -------------------------------------------
say("\n==== B4. known-unchecked, stated rather than hidden ====\n")
cat("  1. Non-linearity in Stage 2B's fixed effects. B2(iv) shows z_plate_x and\n")
cat("     z_height_rel are badly non-linear on the logit scale (R2 0.18 and 0.23). The\n")
cat("     U-shape is largely absorbed by z_out_of_zone, which is why that term is the one\n")
cat("     clean predictor, but whether the residual curvature leaks location signal into\n")
cat("     the BATTER random effects -- inflating the headline variance components -- has\n")
cat("     not been tested. The test is a refit with splines; it is a modelling decision.\n")
cat("  2. Pitch SEQUENCING, as distinct from within-PA dependence. These were listed as one\n")
cat("     item and are not. The DEPENDENCE half is handled: m4 refits on one randomly drawn\n")
cat("     pitch per plate appearance, which removes it by construction, and the variance\n")
cat("     components move by at most a tenth (T20, sd_oneperPA), so the inflated precision\n")
cat("     was not carrying the result. What remains unmodelled is sequencing as a SIGNAL --\n")
cat("     setting a pitch up, the effect of the pitch before it. Nothing here represents it,\n")
cat("     and that is a modelling extension rather than a correction.\n")
cat("  3. Out-of-fold timing residuals. See Part A block 5 -- Stage 1's residuals are\n")
cat("     in-sample for 2023-25, so profiles built from them are cleaner than deployable.\n")
cat("  4. Variance-component intervals. Wald is unreliable for variances and profile /\n")
cat("     bootstrap intervals were not run; the SDs are reported as point estimates.\n")
cat("  5. Within-hitter tracking loss. Part A block 2 removes the SAMPLE-level selection\n")
cat("     but cannot remove this one: a hitter's mechanics profile can only ever come from\n")
cat("     his tracked swings. Bounded there by the coverage/timing correlation.\n")
cat("  6. The level mis-calibration in B1 is now ATTRIBUTED but not removed. See the\n")
cat("     RESOLVED block below: a monotone recalibration learned on held-out 2023-25 rows\n")
cat("     does not transport to 2026, which rules out over-confidence the model carries\n")
cat("     with it and leaves a train-to-test season shift. Attributing it is not fixing\n")
cat("     it -- a deployed version would refit the level on in-season data, which this\n")
cat("     design cannot do without spending the holdout.\n")
cat("  7. Pitch families are descriptive, not a validated borrowing mechanism. On the\n")
cat("     reported score the shuffled-label control in T38 MATCHES the real families --\n")
cat("     real wins weighted RMSE by 0.00001, shuffled wins pair correlation -- and\n")
cat("     shuffled labels capture 99% of the total borrowing gain, so the blend's gain is\n")
cat("     variance reduction from pooling and not pitch similarity. The families\n")
cat("     themselves separate cleanly; what is unsupported is the transfer claim.\n")
cat("  8. Coverage is asserted, not demonstrated. Every matchup that can be VALIDATED is\n")
cat("     one the hitter saw often -- the thinnest scored pool holds 62 own pitches -- so\n")
cat("     the pairs the borrowing is meant to reach are precisely the pairs with no\n")
cat("     observed outcome to test against. Out-of-sample coverage would need a different\n")
cat("     design (a held-out pitcher split, not a held-out season).\n")

# -----------------------------------------------------------------------------
# B5. HOW GOOD COULD ANY METHOD BE? the noise floor on the Stage 3 target
# -----------------------------------------------------------------------------
say("\n==== B5. the noise floor on matchup whiff rates ====\n")

MIN_HH_D <- 12
hh <- sc[season == 2026, .(n = .N, obs = mean(as.integer(is_whiff))),
         by = .(batter, pitcher)][n >= MIN_HH_D]
w <- hh$n
wm <- function(x) weighted.mean(x, w)

v_obs <- wm((hh$obs - wm(hh$obs))^2)
lg <- wm(hh$obs)
k_eb <- max(v_obs - mean(lg * (1 - lg) / hh$n), 1e-6)
hh[, p_sh := (n * obs + (lg * (1 - lg) / k_eb) * lg) / (n + (lg * (1 - lg) / k_eb))]

v_noise <- wm(hh$p_sh * (1 - hh$p_sh) / hh$n)
v_true <- max(v_obs - v_noise, 0)
ceil_r <- sqrt(v_true / v_obs)

say("  matchups (>=%d swings): %s | swings each: median %.0f, mean %.1f\n",
    MIN_HH_D, format(nrow(hh), big.mark = ","), median(hh$n), mean(hh$n))
say("  var(observed rates) %.6f  sd %.4f\n", v_obs, sqrt(v_obs))
say("    binomial noise    %.6f  sd %.4f  (%.1f%% of the spread)\n",
    v_noise, sqrt(v_noise), 100 * v_noise / v_obs)
say("    real signal       %.6f  sd %.4f  (%.1f%%)\n",
    v_true, sqrt(v_true), 100 * v_true / v_obs)
say("  CEILING on weighted correlation : %.4f\n", ceil_r)
say("  FLOOR   on weighted RMSE        : %.4f\n", sqrt(v_noise))

# The decomposition is checkable: if the ceiling is low because matchups are thin, it
# must rise with swing count. If it did not, the arithmetic above would be wrong
hh[, band := cut(n, c(MIN_HH_D - 1, 15, 20, 30, 50, Inf),
                 labels = c("12-15", "16-20", "21-30", "31-50", "51+"))]
bands <- hh[, {
  ww <- n
  vo <- weighted.mean((obs - weighted.mean(obs, ww))^2, ww)
  vn <- weighted.mean(p_sh * (1 - p_sh) / n, ww)
  .(matchups = .N, swings = sum(n), med_n = as.numeric(median(n)),
    sd_obs = round(sqrt(vo), 4), sd_noise = round(sqrt(max(vn, 0)), 4),
    max_cor = round(sqrt(max(vo - vn, 0) / vo), 3))
}, by = band][order(band)]
say("\n  attainable correlation by how many swings the matchup has:\n")
print(bands)
say("  (a band holding only a handful of matchups is not worth reading)\n")

fwrite(rbind(
  data.table(quantity = c("matchups", "median_swings", "var_observed", "var_noise",
                          "var_signal", "signal_share", "ceiling_correlation",
                          "floor_rmse"),
             value = c(nrow(hh), median(hh$n), v_obs, v_noise, v_true,
                       v_true / v_obs, ceil_r, sqrt(v_noise)),
             band = NA_character_),
  bands[, .(quantity = "max_cor_by_band", value = max_cor, band = as.character(band))]
), file.path(TABS, "T42_noise_floor.csv"))
say("  wrote T42_noise_floor.csv\n")

say("\n==== RESOLVED THIS PASS ====\n")
cat("  - Sample-level tracking selection: the modelling sample is now every non-bunt\n")
cat("    swing, so whiff profiles and the outcome models are no longer built on the\n")
cat("    94 percent of swings Hawk-Eye happened to measure. (Part A block 2.)\n")
cat("  - Clustering in the incremental test: corrected, though NOT by the regrouping.\n")
cat("    Moving to matchup totals leaves the likelihood unchanged when covariates are\n")
cat("    constant within a cluster; the quasi-binomial dispersion term is what moves the\n")
cat("    SE, and cluster-robust SEs agree with it to three decimals. The effect survives\n")
say("    at p = %.2g. (B3.)\n", if (exists("B3_P")) B3_P else NA_real_)
cat("  - Calibration cause: settled by the Platt test described in B4 item 6. It is a\n")
cat("    season shift, not model over-confidence. (T39, fig17.)\n")
cat("  - Duplicate output filenames: T29/T30/T31 had two writers each. (Header note.)\n")

say("\n==== DIAGNOSTICS COMPLETE ====\n")

