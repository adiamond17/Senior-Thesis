# =============================================================================
# 08_thesis_tables.R - the thirty tables the thesis actually uses
# =============================================================================
# **Run this file last.** It computes nothing new and fits no model: it reads what
# stages 01-06 already wrote into output/summary_stats and assembles a folder whose
# file names match the paper's own table numbering.
#
# This is the table-side twin of PART F at the foot of 04_figures.R. The reasoning is
# the same. TABS/ holds 48 T-tables; the paper uses 30 of them, under numbers that bear
# no relation to the Tnn names. Collecting them in code rather than by hand means the
# folder cannot drift: every rerun rebuilds it from scratch, so a table that changed
# upstream cannot be left behind in its old form.
#
# What the folder is, and is not. Each file holds the DATA BEHIND a thesis table, in the
# pipeline's own form -- raw column names, unrounded numbers, no percent signs. It is not
# a retyped replica of the Word formatting. Retyping would mean copying computed numbers
# by hand into code, which is exactly the drift this file exists to prevent.
#
# Three tables are assembled here because the paper merges or reshapes a source:
#   Table 12  derived from T34 (family composition is a roll-up, never written as a table)
#   Table 20  T20 plus the bootstrap interval from T45
#   Table 23  T48 transposed into the paper's quantity-by-outcome layout
# Four more are set down as literals because they are prose, not output: Tables 4, 6, 8
# and 9 state a rule, a ladder, three definitions and a handedness convention. Nothing in
# the pipeline writes them, so they are typed here, where at least they live with the
# code. Table 6's feature counts are read off T17 rather than retyped.
#
# It is safe to run at any time. Missing inputs are reported, not fatal: stage 06
# (bootstrap) is an overnight job, so Table 20's interval columns may legitimately be
# absent on a machine that has not run it.

source("C:/Users/andre/Documents/Documents/Syracuse/SENIOR YEAR/Senior Thesis/code/00_data.R")

TTAB <- file.path(TABS, "thesis")
unlink(TTAB, recursive = TRUE)
dir.create(TTAB, showWarnings = FALSE, recursive = TRUE)

got <- function(f) file.exists(file.path(TABS, f))
rd  <- function(f) as.data.table(fread(file.path(TABS, f)))

status <- data.table(n = integer(), source = character(), ok = logical())
put <- function(n, dt, src) {
  fwrite(dt, file.path(TTAB, sprintf("Table %d.csv", n)))
  status <<- rbind(status, data.table(n = n, source = src, ok = TRUE))
}
skip <- function(n, src) status <<- rbind(status, data.table(n = n, source = src, ok = FALSE))


# #############################################################################
# PART A - THE 1:1 TABLES
# #############################################################################
## Each of these is one T-table copied under its thesis number, nothing else.
COPY <- c(
  "1"  = "T01_coverage_by_season.csv",         # season coverage of the Statcast pull
  "2"  = "T32_tracking_coverage.csv",          # kept-vs-dropped whiff gap
  "3"  = "T13_modeling_unit_sparsity.csv",     # why hitter x pitcher x pitch is empty
  "5"  = "T16_timing_reliability.csv",         # year-over-year residual reliability
  "7"  = "T39_calibration.csv",                # raw vs calibrated whiff model
  "10" = "T40_som_grid_sensitivity.csv",       # SOM grid-size sweep
  "11" = "T35_family_profiles.csv",            # the seven family profiles
  "13" = "T36_borrow_shrinkage_sweep.csv",     # the K sweep
  "14" = "T46_propensity_weight_check.csv",    # propensity-weighted pool check
  "15" = "T15_timing_residual_deciles_2026.csv", # residual deciles on the holdout
  "16" = "T17_whiff_model_2026.csv",           # whiff model across the feature ladder
  "17" = "T22_conditional_auc_by_history.csv", # AUC by depth of batter history
  "18" = "T21_conditional_on_pitch_auc.csv",   # AUC conditional on the pitch
  "19" = "T18_contact_model_2026.csv",         # the contact-quality ladder
  "21" = "T19_hierarchical_holdout.csv",       # H1-H4 hierarchical specifications
  "22" = "T24_matchup_validation.csv",         # matchup score against its baselines
  "24" = "T43_preseason_vs_conditional.csv",   # preseason arsenal vs conditional
  "25" = "T26_incremental_cv.csv",             # incremental CV, log5 vs matchup
  "26" = "T25_scouting_card_example.csv",      # Schwarber vs Sale card
  "27" = "T47_damage_validation.csv",          # xDamage against its baselines
  "28" = "T37_borrow_by_pool_depth.csv",       # borrowing gain by pool depth
  "29" = "T38_family_shuffle_control.csv",     # the label-shuffle control
  "30" = "T30_exposure_ablation.csv"           # exposure ablation by times through order
)

for (k in names(COPY)) {
  n <- as.integer(k); f <- COPY[[k]]
  if (!got(f)) { skip(n, f); next }
  put(n, rd(f), f)
}


# #############################################################################
# PART B - THE THREE ASSEMBLED TABLES
# #############################################################################

# ---- Table 12: pitch families against the Statcast classification ----------
## The paper reports, per family, how many pitches it holds, what share come from
## left-handers, and which Statcast labels make it up. That roll-up is never written as
## a table of its own, so it is rebuilt from the cell-level T34. Labels below 5% of a
## family are dropped -- the point is what a family IS, not its full tail.
if (got("T34_pitch_families.csv")) {
  fam <- rd("T34_pitch_families.csv")
  comp <- fam[, .(n = sum(n)), by = .(family, pitch_type)]
  comp[, share := n / sum(n), by = family]
  comp <- comp[share >= 0.05][order(family, -share)]
  comp <- comp[, .(composition = paste(sprintf("%s %.0f%%", pitch_type, 100 * share),
                                       collapse = ", ")), by = family]
  t12 <- fam[, .(pitches = sum(n), lh_share = round(sum(n[p_throws == "L"]) / sum(n), 3)),
             by = family][order(family)]
  t12 <- merge(t12, comp, by = "family", sort = TRUE)
  put(12, t12, "built from T34_pitch_families.csv")
} else skip(12, "T34_pitch_families.csv")

# ---- Table 20: variance components, with the bootstrap interval ------------
## T20 carries the point estimates under three fitting choices; T45 carries the
## bootstrap interval for the linear fit. The paper prints them as one table. T45 is
## stage 06 output, so its columns are filled only when that overnight job has run.
if (got("T20_variance_components.csv")) {
  v <- rd("T20_variance_components.csv")
  lab <- c("(Intercept)" = "intercept", "pclassBR" = "breaking balls", "pclassOS" = "offspeed")
  nm <- function(x) ifelse(is.na(lab[x]), x, lab[x])
  v[, term := ifelse(is.na(var2) | var2 == "",
                     ifelse(var1 == "(Intercept)", "Intercept", paste0("Slope, ", nm(var1))),
                     sprintf("Cor(%s, %s)", nm(var1), nm(var2)))]
  v[, c("var1", "var2") := NULL]
  setcolorder(v, c("grp", "term"))
  if (got("T45_variance_bootstrap.csv")) {
    b <- rd("T45_variance_bootstrap.csv")
    ## T45's last row is a derived contrast with no counterpart in T20; positional
    ## alignment over the first nrow(v) rows is the match, and is checked, not assumed.
    if (nrow(b) >= nrow(v) && all(abs(b$point[seq_len(nrow(v))] - v$sd_linear) < 1e-6)) {
      v[, c("ci_lo", "ci_hi") := b[seq_len(nrow(v)), .(ci_lo, ci_hi)]]
    } else {
      cat("  note: T45 does not line up with T20 -- interval columns left off Table 20\n")
    }
  } else {
    cat("  note: T45 absent (stage 06 not run) -- Table 20 has no interval columns\n")
  }
  put(20, v, "T20_variance_components.csv + T45_variance_bootstrap.csv")
} else skip(20, "T20_variance_components.csv")

# ---- Table 23: the noise floor, whiff against xDamage ----------------------
## T48 holds one row per outcome and one column per quantity. The paper reads it the
## other way round, quantity by outcome, so that whiff and xDamage sit side by side.
if (got("T48_damage_noise_floor.csv")) {
  f <- rd("T48_damage_noise_floor.csv")
  qn <- c(pairs = "Matchups", median_n = "Median swings per matchup",
          var_observed = "Observed variance", var_noise = "Sampling variance",
          var_signal = "Signal variance", signal_share = "Signal share",
          ceiling_correlation = "Ceiling on pair correlation",
          floor_rmse = "Floor on weighted RMSE")
  t23 <- data.table(quantity = unname(qn))
  for (r in seq_len(nrow(f))) {
    out <- gsub(" \\(.*\\)$", "", f$outcome[r])
    t23[[out]] <- as.numeric(f[r, names(qn), with = FALSE])
  }
  put(23, t23, "T48_damage_noise_floor.csv, transposed")
} else skip(23, "T48_damage_noise_floor.csv")


# #############################################################################
# PART C - THE FOUR TABLES THE PIPELINE DOES NOT WRITE
# #############################################################################
## These state conventions rather than results. They are set down here so the folder is
## complete and so that changing one means changing code, not a Word file.

# ---- Table 4: the leakage rule in practice ---------------------------------
put(4, data.table(
  swings_in         = c(2024L, 2025L, 2026L),
  profile_built_from = c("2023", "2023-2024", "2023-2025")),
  "fixed -- states the leakage rule")

# ---- Table 6: the feature ladder -------------------------------------------
## The rung names are the convention; the counts are whatever the fitted models used,
## so they are read off T17 rather than retyped.
lad <- c("Pitch and situation", "Batter overall profile", "Batter profile by pitch class",
         "Pitcher profile", "Swing shape: length, direction, tilt",
         "Miss distance, hitter side", "Miss distance, pitcher side")
t6 <- data.table(rung = seq_along(lad), adds = lad, features = NA_integer_)
if (got("T17_whiff_model_2026.csv")) {
  nf <- rd("T17_whiff_model_2026.csv")$n_feat
  if (length(nf) == nrow(t6)) t6[, features := as.integer(nf)]
  else cat("  note: T17 has", length(nf), "rungs, not", nrow(t6),
           "-- Table 6 feature counts left blank\n")
} else cat("  note: T17 absent -- Table 6 feature counts left blank\n")
put(6, t6, "fixed rung names + feature counts from T17")

# ---- Table 8: what the three quantities mean -------------------------------
put(8, data.table(
  quantity   = c("xWhiff", "xContact", "xDamage"),
  definition = c("the chance the swing is a swing and miss",
                 "how productive the batted ball is, conditional on contact being made",
                 "expected offensive production per swing"),
  scale      = c("Probability, 0-1", "xwOBA", "xwOBA per swing")),
  "fixed -- definitions")

# ---- Table 9: handedness treatment of each clustering variable -------------
put(9, data.table(
  variable  = c("Arm angle", "Arm-side HB", "IVB, release height",
                "Release side", "Batter-relative break"),
  behavior  = c("Neutral (R median 37.8 deg, L 39.0 deg)",
                "Already normalized by Statcast", "Neutral",
                "Signed (R -1.88, L +2.07)", "Flips sign with the hitter"),
  treatment = c("Raw", "Raw", "Raw", "Mirrored", "Excluded")),
  "fixed -- handedness convention")


# #############################################################################
# PART D - REPORT
# #############################################################################
cat("\n#### collecting the thesis tables ####\n\n")
setorder(status, n)
for (i in seq_len(nrow(status)))
  cat(sprintf("  %s Table %-2d  <-  %s\n",
              if (status$ok[i]) " " else "MISSING", status$n[i], status$source[i]))

bad <- status[ok == FALSE]
if (nrow(bad))
  cat(sprintf("\n  %d of 30 missing -- those stages did not run this time.\n", nrow(bad)))
cat(sprintf("\n%d thesis tables written to %s\n", nrow(status[ok == TRUE]), TTAB))
