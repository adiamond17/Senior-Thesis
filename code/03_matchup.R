# =============================================================================
# 03_matchup.R - STAGE 3: the matchup scouting profile
# =============================================================================
# **Run this file fourth**

source("C:/Users/andre/Documents/Documents/Syracuse/SENIOR YEAR/Senior Thesis/code/00_data.R")
suppressPackageStartupMessages({
  library(xgboost); library(dplyr)
  library(kohonen); library(aweSOM); library(cluster); library(clusterSim)
})

say <- function(...) { cat(sprintf(...)); flush(stdout()) }
t_all <- Sys.time()


# #############################################################################
# PART A0 - PITCH FAMILIES
# #############################################################################

# Why: Part A scores a matchup by sampling the pitcher's actual pitches to the batter's
# platoon side. That needs enough of them, and a left-handed starter facing mostly
# right-handed hitters can miss the floor: Sale drew 300 swings from lefties in all of
# 2026, his biggest single pitch type only 112. September callups, low-leverage relievers
# and hard-platooned arms return nothing at all today

# The fix is to let a thin pitcher borrow pitches from pitchers who throw the same stuff,
# weighted to match his own arsenal. That needs a definition of "the same stuff"

# WHAT IS CLUSTERED, and why it is not pitchers. A pitcher is a mixture of pitches. Two
# pitchers can look alike overall while one throws 60% sliders and the other 30%, and
# pooling them blurs exactly the arsenal composition this stage exists to represent. So
# the unit is the PITCH - one row per (pitcher, pitch type) - and a pitcher becomes a
# usage-weighted distribution over families. Strictly more information than one label per
# pitcher, and it composes with the existing sampler unchanged

# HANDEDNESS, verified against the data before any of this was written, because getting
# it wrong makes handedness the dominant axis and yields two of every family:

#   arm_angle             NEUTRAL (R median 37.8, L 39.0; both 0-85 from horizontal) -> raw
#   api_break_x_arm       ALREADY ARM-NORMALISED (CH: L 1.159 / R 1.182, no flip)    -> raw
#   pfx_z, release_pos_z  NEUTRAL (FF: L 1.294 / R 1.304)                            -> raw
#   release_pos_x         SIGNED  (R -1.88, L +2.07)                                 -> MIRROR
#   api_break_x_batter_in BATTER-RELATIVE (flips sign with stance)                   -> EXCLUDE

# Statcast already ships the mirrored horizontal break as api_break_x_arm, so the only
# hand-rolled transform is release_pos_x. api_break_x_batter_in is deliberately excluded:
# it flips with the hitter, so the same pitcher's same changeup would land in two families
# depending on who was standing there. It stays a model feature, where batter-relative is
# exactly what is wanted

# LEAKAGE. Families are defined on pitch CHARACTERISTICS only - no outcomes enter the
# clustering at any point - so building them across the modelled seasons is unsupervised
# structure over features the outcome model already sees, not leakage
set.seed(358)
t0 <- Sys.time()
say("\n#### PART A0: pitch families ####\n\n")

MIN_CELL <- 25
PP_VELO <- 75
NOVELTY_PT <- c("EP")
GRID <- 8
SEASONS_C <- c(2024, 2025, 2026)

say("aggregating pitch characteristics to (pitcher, pitch type) cells...\n")
# dplyr:: qualified throughout: clusterSim and aweSOM both export a `select`, and whichever
# loads last wins. The prior SAL 358 script worked around this with `select <- dplyr::select`
# at the top; naming the namespace is the version that cannot be broken by load order
cells <- arrow::open_dataset(SC) %>%
  dplyr::filter(season %in% SEASONS_C, !is.na(pitch_type), pitch_type != "") %>%
  dplyr::select(pitcher, p_throws, pitch_type, release_speed, pfx_z, api_break_x_arm,
                arm_angle, release_extension, release_pos_z, release_pos_x, release_spin_rate) %>%
  dplyr::collect() %>% as.data.table()

# The one hand-rolled mirror. Everything else is already handedness-neutral
cells[, rel_x_mir := fifelse(p_throws == "L", -release_pos_x, release_pos_x)]

# pfx_z and api_break_x_arm ship in feet Reported raw they come out near 1, which reads
# as a plausible-looking number and is wrong by a factor of twelve: a four-seamer's 1.318
# is 15.8 inches of induced vertical break, which is what the pitch actually has and what
# any reader of this table expects to see. The x12 is cosmetic for the clustering itself,
# since scale() standardises each column, but T34/T35 and anything quoting them are only
# interpretable in inches
cells <- cells[, .(
  n = .N,
  velo = mean(release_speed, na.rm = TRUE),
  ivb = mean(pfx_z, na.rm = TRUE) * 12, # feet -> inches
  hb = mean(api_break_x_arm, na.rm = TRUE) * 12, # feet -> inches
  arm_angle = mean(arm_angle, na.rm = TRUE),
  ext = mean(release_extension, na.rm = TRUE),
  rel_z = mean(release_pos_z, na.rm = TRUE),
  rel_x = mean(rel_x_mir, na.rm = TRUE),
  spin = mean(release_spin_rate, na.rm = TRUE)
), by = .(pitcher, p_throws, pitch_type)]

FAM_FEATS <- c("velo","ivb","hb","arm_angle","ext","rel_z","rel_x","spin")

setorder(cells, pitcher, pitch_type)

say("  cells before filtering : %s\n", format(nrow(cells), big.mark = ","))

# ---- who counts as a pitcher at all ---------------------------------------
# Two kinds of pitch were shaping the map without belonging on it.

# Position players mopping up a blowout throw 50-something mph from a position player's
# slot. 56 of them appear here against 1,133 real pitchers, and the separation is
# not subtle: their median workload across the three seasons is 50 pitches against 1,240
# for everyone else, a 25-fold gap. The rule is at the PITCHER level - if his fastest
# pitch type averages under PP_VELO he is not pitching - because a cell-level velocity
# floor would also clip a real pitcher's 69 mph curveball, which is a legitimate pitch and
# stays. The line is insensitive: moving it from 70 to 80 moves the count from 50 pitchers
# to 60, so nothing turns on where exactly it sits

# Novelty pitches: An eephus is not an arsenal pitch a hitter prepares for, and only two
# pitchers who clear the velocity rule throw one at all

# Together: 70 cells and 3,770 pitches, 0.18% of the clustering sample. They had been
# forming a family of their own - a 55 mph bucket of eephuses, knuckleballs and generic
# "fastballs" whose only function was to consume a seventh of the family budget and force
# the figure's color key to special-case it. Excluding them here, BEFORE cells_all is
# taken, keeps them out of the family map entirely, so they are never lent into another
# pitcher's borrowed pool. Their own pitches still populate their own pool; downstream
# code already treats an unlabelled pitch as unborrowable rather than as an error
cells[, top_velo := max(velo, na.rm = TRUE), by = pitcher]
drop_i <- cells$top_velo < PP_VELO | cells$pitch_type %in% NOVELTY_PT
say("  excluded as non-pitching: %d cells | %s pitches | %d pitchers (%.2f%% of pitches)\n",
    sum(drop_i), format(sum(cells$n[drop_i]), big.mark = ","),
    uniqueN(cells$pitcher[drop_i]), 100 * sum(cells$n[drop_i]) / sum(cells$n))
if (any(drop_i))
  print(cells[drop_i, .(cells = .N, pitches = sum(n), velo = round(mean(velo), 1)),
              by = pitch_type][order(-pitches)])
cells <- cells[!drop_i][, top_velo := NULL]
say("  cells after exclusion  : %s\n", format(nrow(cells), big.mark = ","))

cells_all <- copy(cells) # kept: thin cells still need a family later
cells <- cells[n >= MIN_CELL]
say("  cells with n >= %d     : %s  (%s pitchers)\n", MIN_CELL,
    format(nrow(cells), big.mark = ","), format(uniqueN(cells$pitcher), big.mark = ","))

ok <- complete.cases(cells[, ..FAM_FEATS])
if (any(!ok)) {
  say("  dropping %d cells with an incomplete feature vector:\n", sum(!ok))
  print(cells[!ok, .N, by = pitch_type][order(-N)])
}
cells <- cells[ok]
say("  clusterable cells      : %s\n\n", format(nrow(cells), big.mark = ","))

# Sanity: mirroring should have collapsed the handedness difference in the horizontal
# terms. If L and R still disagree the clustering will be about handedness, not shape
say("==== mirroring sanity check, cell level ====\n")
print(cells[, .(cells = .N,
                hb    = round(mean(hb), 3),
                rel_x = round(mean(rel_x), 3),
                arm   = round(mean(arm_angle), 1),
                ivb   = round(mean(ivb), 3)), by = p_throws]); flush(stdout())
say("  hb / rel_x / arm / ivb should all be close between L and R.\n\n")

# ---- the SOM ----------------------------------------------------------------
Xf <- scale(as.matrix(cells[, ..FAM_FEATS]))
say("==== SOM: %dx%d hexagonal on %s cells x %d features ====\n",
    GRID, GRID, format(nrow(Xf), big.mark = ","), ncol(Xf))
# GRID SENSITIVITY: The 8x8 map has a topographic error around 0.51, meaning more than
# half of cells have their two best-matching units non-adjacent - high, and worth being
# explicit about rather than quietly reporting the map as if it were faithful. The sweep
# below shows the trade: fewer nodes preserve topology better and resolve less

# GRID stays pinned at 8 regardless, and the reason matters: the map is superclustered
# down to K_FAM families before anything uses it, so resolution affects the FIGURE far
# more than the pooling. The sweep is published so a reader can see the cost rather than
# take 8x8 on trust
say("  grid sensitivity (topology vs resolution):\n")
gsweep <- rbindlist(lapply(c(6, 8, 10, 12), function(g) {
  ii <- aweSOM::somInit(Xf, g, g, method = "pca.sample")
  ss <- kohonen::som(Xf, grid = kohonen::somgrid(g, g, "hexagonal"), rlen = 500,
                     alpha = c(0.05, 0.01), dist.fcts = "sumofsquares", init = ii)
  q <- aweSOM::somQuality(ss, Xf)
  data.table(grid = sprintf("%dx%d", g, g), nodes = g*g,
             quant_err = round(q$err.quant, 3),
             pct_var = round(q$err.varratio, 2),
             topo_err = round(q$err.topo, 4))
}))
print(gsweep); flush(stdout())
fwrite(gsweep, file.path(TABS, "T40_som_grid_sensitivity.csv"))

som_init <- aweSOM::somInit(Xf, GRID, GRID, method = "pca.sample")
som <- kohonen::som(Xf, grid = kohonen::somgrid(GRID, GRID, "hexagonal"),
                    rlen = 500, alpha = c(0.05, 0.01),
                    dist.fcts = "sumofsquares", init = som_init)
print(aweSOM::somQuality(som, Xf)); flush(stdout())

# ---- supercluster the codebook ---------------------------------------------
codes <- som$codes[[1]]
max_k <- 12
say("\n==== choosing k ====\n")
sil <- sapply(2:max_k, function(k) mean(silhouette(pam(codes, k)$clustering, dist(codes))[, 3]))
wss <- sapply(2:max_k, function(k) pam(codes, k)$objective[1])
dbi <- sapply(2:max_k, function(k) index.DB(codes, pam(codes, k)$clustering)$DB)
for (k in 2:max_k)
  say("  k = %2d | silhouette %.3f | WSS %8.1f | Davies-Bouldin %.3f\n",
      k, sil[k-1], wss[k-1], dbi[k-1])
k_sil <- which.max(sil) + 1; k_db <- which.min(dbi) + 1
k_elbow <- if (length(wss) >= 4) which.min(diff(diff(wss))) + 2 else NA_integer_
say("\n  silhouette optimum : %d\n  Davies-Bouldin     : %d\n  elbow (2nd diff)   : %s\n",
    k_sil, k_db, ifelse(is.na(k_elbow), "n/a", k_elbow))

# At k = 7 the solution separates:
#   1  high-slot breaking   arm 48.3, IVB -0.31   CU 284 / SL 243
#   2  lower-slot sliders   arm 34.8, HB  -0.58   SL 486 / ST 377 <- sweepers land here
#   3  sidearm & submarine  arm  2.9, rel_z 4.20
#   4  arm-side fastballs   arm 30.7, HB   1.04   SI 497 / FF 506 <- sink
#   5  offspeed             spin 1590             CH 511 / FS 162
#   6  riding fastballs     arm 45.8, IVB  1.21   FF 492          <- ride
#   7  junk                 velo 55.3             EP 37 / FA 30

K_FAM <- 7L

best_k <- if (is.na(K_FAM)) k_sil else K_FAM
say("\n*** using k = %d (%s) ***\n\n", best_k,
    if (is.na(K_FAM)) "silhouette optimum" else "pinned via K_FAM; silhouette surface is flat")
superclust <- pam(codes, best_k)
cells[, som_node := som$unit.classif]
cells[, family   := superclust$clustering[som$unit.classif]]

# ---- do the families mean anything? ----------------------------------------
say("==== family profiles ====\n")
fam_prof <- cells[, .(cells = .N, pitches = sum(n),
                      velo = round(mean(velo), 1), ivb = round(mean(ivb), 2),
                      hb = round(mean(hb), 2), arm = round(mean(arm_angle), 1),
                      ext = round(mean(ext), 2), rel_z = round(mean(rel_z), 2),
                      spin = round(mean(spin))), by = family][order(family)]
print(fam_prof); flush(stdout())

say("\n==== family vs pitch type: do families SPLIT the taxonomy? ====\n")
print(dcast(cells[, .N, by = .(family, pitch_type)], family ~ pitch_type,
            value.var = "N", fill = 0)); flush(stdout())
say("\n  A family that is exactly one pitch type reproduces the taxonomy and adds nothing.\n")
say("  A family that SPLITS a type (FF into ride vs flat) is the value being added.\n")

cvf <- function(x) sd(x) / mean(x)
say("\n  cluster-size CV (cells): %.3f | by pitches: %.3f\n",
    cvf(fam_prof$cells), cvf(fam_prof$pitches))

say("\n==== handedness balance within families ====\n")
# Families must not be handedness-segregated. One that is nearly all-L or all-R means the
# mirroring failed and the family encodes which arm threw it rather than what it does
print(cells[, .(cells = .N, pct_L = round(100*mean(p_throws == "L"), 1)),
            by = family][order(family)]); flush(stdout())
say("  League is about 30%% left-handed; a family far from that is suspect.\n")

# ---- give every cell a family ----------------------------------------------
fam_ctr <- as.matrix(cells[, lapply(.SD, mean), by = family,
                           .SDcols = FAM_FEATS][order(family)][, ..FAM_FEATS])
thin <- cells_all[!cells, on = c("pitcher","pitch_type")]
thin <- thin[complete.cases(thin[, ..FAM_FEATS])]
if (nrow(thin)) {
  Xt <- scale(as.matrix(thin[, ..FAM_FEATS]),
              center = attr(Xf, "scaled:center"), scale = attr(Xf, "scaled:scale"))
  Ct <- scale(fam_ctr, center = attr(Xf, "scaled:center"), scale = attr(Xf, "scaled:scale"))
  thin[, family := apply(Xt, 1, function(r) which.min(colSums((t(Ct) - r)^2)))]
  thin[, som_node := NA_integer_]
  say("\n  %s thin cells (<%d pitches) assigned by nearest centroid\n",
      format(nrow(thin), big.mark = ","), MIN_CELL)
}
fam_map <- rbind(cells[, .(pitcher, pitch_type, family)],
                 if (nrow(thin)) thin[, .(pitcher, pitch_type, family)] else NULL)
say("  family map covers %s (pitcher, pitch type) cells\n", format(nrow(fam_map), big.mark = ","))

fwrite(cells[, .(pitcher, p_throws, pitch_type, n, velo, ivb, hb, arm_angle, ext,
                 rel_z, rel_x, spin, som_node, family)],
       file.path(TABS, "T34_pitch_families.csv"))
fwrite(fam_prof, file.path(TABS, "T35_family_profiles.csv"))
saveRDS(list(som = som, superclust = superclust, best_k = best_k, feats = FAM_FEATS,
             centers = fam_ctr, scale_center = attr(Xf, "scaled:center"),
             scale_scale = attr(Xf, "scaled:scale"), fam_map = fam_map),
        file.path(MODELS, "pitch_families.rds"))
say("\nPart A0 complete: %d families, T34/T35 + pitch_families.rds (%.1f min)\n",
    best_k, as.numeric(difftime(Sys.time(), t0, units = "mins")))
rm(cells_all, thin, Xf, codes); invisible(gc())


# #############################################################################
# PART A - THE MATCHUP SCORE
# #############################################################################

# Stages 1-2 produce a pitch-level forecast: given this hitter's profile and this pitch,
# what happens. A scouting report needs one level up - given this hitter and this
# pitcher, what happens across everything that pitcher actually throws.

# How the arsenal is weighted, and why:
#
# The obvious approach is to build a "representative" pitch per type (mean velocity, mean
# movement, mean location) and weight those by usage share. That fails, badly. Location is
# the dominant predictor in Stage 2, and averaging location over a season puts every
# representative pitch near the middle of the plate - a place real pitchers deliberately
# avoid. The averaged arsenal is a pitcher who does not exist and whiffs nobody

# Instead this scores the pitcher's ACTUAL pitches under a counterfactual batter:

#   take every pitch P threw in 2026 to batters of B's handedness, leave the pitch
#   exactly as thrown, swap B's profile in for the batter who really faced it, and
#   average the model's predictions

# This preserves the real joint distribution of velocity, movement, location and count,
# and the arsenal weighting falls out for free - a pitcher who throws 40% sliders
# contributes 40% sliders to his own sample. No separate weighting step, and no
# opportunity to get the weights wrong

# Two controls make it a genuine forecast rather than a restatement of what happened:
#   - handedness: only P's pitches to batters who hit from B's side, because pitchers
#     locate and sequence differently by platoon side
#   - exclusion: P's pitches to B himself are dropped from the sample, so a matchup
#     score never contains the matchup it is asked to predict

# THREE OUTCOMES:
#   xWhiff  = P(whiff | swing)
#   xContact= E[xwOBA | ball in play]
#   xDamage = P(in play | swing) x E[xwOBA | ball in play]

set.seed(495)
t0 <- Sys.time()
say("\n#### PART A: the matchup score ####\n\n")

N_SAMP <- 120 # pitches sampled per matchup; 120 x ~4k pairs keeps one predict() call sane
MIN_HH <- 12 # swings a real matchup needs before its observed rate is worth scoring against

# The old MIN_POOL of 40 is gone. It existed because a thin pitcher could not be scored at
# all; with borrowing he can, so the floor drops to MIN_OWN (10) - just enough that the
# score still contains the pitcher rather than being a pure family average. MIN_OWN and
# K_BORROW are defined with the sampler below

say("loading...\n")
d <- load_swings()
say("rebuilding leakage-free profiles...\n")
mod <- build_model_frame(d)
rm(d); invisible(gc())

FULL <- F_FULL
tr <- mod[season %in% c(2024, 2025)]
te <- mod[season == 2026]
rm(mod); invisible(gc())
say("train %s (2024-25) | test %s (2026)\n",
    format(nrow(tr), big.mark=","), format(nrow(te), big.mark=","))

# ---- the three models -------------------------------------------------------
say("\nloading whiff model from Stage 2 and verifying feature reconstruction...\n")
m_whiff <- xgb.load(file.path(MODELS, "whiff_model.xgb"))
te[, xwhiff := predict(m_whiff, xgb.DMatrix(as.matrix(te[, ..FULL])))]

chk <- as.data.table(arrow::read_parquet(file.path(MODELS, "test_predictions_2026.parquet")))
chk <- merge(te[, .(game_pk, at_bat_number, pitch_number, xwhiff)],
             chk[, .(game_pk, at_bat_number, pitch_number, p_full)],
             by = c("game_pk","at_bat_number","pitch_number"))
r_chk <- cor(chk$xwhiff, chk$p_full)
say("  reloaded-vs-stored prediction correlation: %.6f (max abs diff %.2e)\n",
    r_chk, max(abs(chk$xwhiff - chk$p_full)))
if (r_chk < 0.9999) stop("whiff model reload does not reproduce Stage 2's predictions -- feature order mismatch")
rm(chk); invisible(gc())

fit <- function(target, obj, dat, nrounds = 1500) {
  vi <- sample(nrow(dat), floor(0.15 * nrow(dat)))
  xgb.train(
    params = list(objective = obj, eta = 0.05, max_depth = 6, subsample = 0.8,
                  colsample_bytree = 0.8, min_child_weight = 50, nthread = 4,
                  eval_metric = if (obj == "binary:logistic") "logloss" else "rmse"),
    data = xgb.DMatrix(as.matrix(dat[-vi, ..FULL]), label = dat[[target]][-vi]),
    nrounds = nrounds,
    watchlist = list(v = xgb.DMatrix(as.matrix(dat[vi, ..FULL]), label = dat[[target]][vi])),
    early_stopping_rounds = 40, verbose = 0)
}

say("\nfitting P(in play | swing)...\n")
tr[, inplay_i := as.integer(in_play)]
m_inplay <- fit("inplay_i", "binary:logistic", tr)
say("  %d rounds\n", m_inplay$best_iteration)

say("fitting E[xwOBA | ball in play]...\n")
trc <- tr[in_play == TRUE & !is.na(estimated_woba_using_speedangle)]
m_con <- fit("estimated_woba_using_speedangle", "reg:squarederror", trc)
say("  %d rounds on %s batted balls\n", m_con$best_iteration, format(nrow(trc), big.mark=","))

# Sanity: both new models must beat their intercept on 2026 before being composed
te[, inplay_i := as.integer(in_play)]
Xte <- xgb.DMatrix(as.matrix(te[, ..FULL]))
te[, xinplay := predict(m_inplay, Xte)]
te[, xcon    := predict(m_con, Xte)]
tec <- te[in_play == TRUE & !is.na(estimated_woba_using_speedangle)]
say("  2026 check: in-play AUC %.4f | contact R2 %.4f\n",
    auc(te$inplay_i, te$xinplay),
    1 - sum((tec$estimated_woba_using_speedangle - tec$xcon)^2) /
        sum((tec$estimated_woba_using_speedangle - mean(tec$estimated_woba_using_speedangle))^2))
te[, xdamage := xinplay * xcon]

# Part A2 rebuilds the counterfactual pool from 2024-25 pitches, so the training rows
# have to survive the clean-up here. Only the columns the scorer actually reads are
# kept: holding the whole training frame alongside te and its pools would roughly triple
# Part A's peak memory to carry columns nothing downstream touches
trp <- tr[, unique(c(F_PITCH, F_PITCHER, "pclass", "pitch_type",
                     "pitcher", "batter", "stand")), with = FALSE]
rm(Xte, tec, trc, tr); invisible(gc())

# ---- arsenal table (T23) ----------------------------------------------------
# One row per pitcher x pitch type: usage share plus the stuff characteristics that
# define the pitch. This is the clustering input - a later stage can k-means or
# hand-group these rows and the matchup engine below will accept the result unmodified
say("\nbuilding 2026 arsenal table...\n")
ars <- te[, .(n = .N,
              velo = mean(release_speed, na.rm = TRUE),
              spin = mean(release_spin_rate, na.rm = TRUE),
              pfx_x = mean(pfx_x, na.rm = TRUE),
              pfx_z = mean(pfx_z, na.rm = TRUE),
              ext = mean(release_extension, na.rm = TRUE),
              arm_angle = mean(arm_angle, na.rm = TRUE),
              zone_rate = mean(zone <= 9, na.rm = TRUE),
              whiff_obs = mean(whiff)),
          by = .(pitcher, p_throws, pitch_type, pclass)]
ars[, usage := n / sum(n), by = pitcher]
ars[, tot := sum(n), by = pitcher]
ars <- ars[tot >= 200]
ars[, tot := NULL]
setorder(ars, pitcher, -usage)
say("  %s pitcher x pitch-type rows across %s pitchers (>=200 swings faced)\n",
    format(nrow(ars), big.mark=","), format(uniqueN(ars$pitcher), big.mark=","))

# ---- the matchup score engine -----------------------------------------------
bo26 <- unique(te[, c("batter", F_BATTER), with = FALSE], by = "batter")
bc26 <- unique(te[, c("batter", "pclass", F_BCLASS), with = FALSE], by = c("batter","pclass"))

# Attach the family label from Part A0 to every 2026 pitch
te <- merge(te, fam_map, by = c("pitcher","pitch_type"), all.x = TRUE)
say("  pitches with a family label: %s of %s (%.2f%%)\n",
    format(sum(!is.na(te$family)), big.mark=","), format(nrow(te), big.mark=","),
    100*mean(!is.na(te$family)))

CF_KEEP <- c(F_PITCH, F_PITCHER, "pclass", "pitch_type")

# Two indexes over the same rows: the pitcher's OWN pitches to a platoon side, and all
# pitches of a family to that side regardless of who threw them. Borrowing draws from the
# second while matching the shape of the first
key_own <- paste(te$pitcher, te$stand, sep = "_")
pools <- split(te[, ..CF_KEEP], key_own)
pool_batter <- split(te$batter, key_own)

te_pitcher <- te$pitcher
te_batter <- te$batter
teC <- te[, ..CF_KEEP]

# The family index is rebuilt from a vector rather than hard-wired
build_fam_index <- function(fam_vec) {
  list(rows = split(seq_len(nrow(te)), paste(fam_vec, te$stand, sep = "_")),
       pool = split(fam_vec, key_own))
}
FAMIDX <- build_fam_index(te$family)
fam_rows <- FAMIDX$rows
pool_family <- FAMIDX$pool

# ---- swing-propensity weights: removing OTHER hitters' plate discipline ----
say("\nbuilding leakage-free swing-propensity weights...\n")
sp_raw <- arrow::open_dataset(SC) %>%
  dplyr::filter(season < 2026, !is.na(zone)) %>%
  dplyr::select(batter, zone, strikes, description) %>%
  dplyr::collect() %>% as.data.table()
sp_raw[, oz    := as.integer(zone > 9)]
sp_raw[, swung := as.integer(description %in% SWING_DESC)]

# One shrinkage constant per (oz, strikes) cell, estimated the same way as every other k
# in the project: within-batter variance over between-batter variance of the means
k_cell <- sp_raw[, .(k = est_k(swung, batter, min_n = 30)), by = .(oz, strikes)]
lg_cell <- sp_raw[, .(lg = mean(swung)), by = .(oz, strikes)]
sp <- sp_raw[, .(n = .N, sw = sum(swung)), by = .(batter, oz, strikes)]
sp <- merge(merge(sp, lg_cell, by = c("oz","strikes")), k_cell, by = c("oz","strikes"))
sp[, p_swing := (sw + k * lg) / (n + k)]
say("  propensity cells: %s over %s batters | league swing rate by cell:\n",
    format(nrow(sp), big.mark=","), format(uniqueN(sp$batter), big.mark=","))
print(dcast(lg_cell, oz ~ strikes, value.var = "lg")[, lapply(.SD, function(z)
  if (is.numeric(z)) round(z, 4) else z)]); flush(stdout())
rm(sp_raw); invisible(gc())

# A hitter with no prior record falls back to the league rate for that cell, which makes
# his weights flat - the old unweighted behavior, correctly, for a hitter I know nothing about
sp_lookup <- sp[, .(cf_batter = batter, oz, strikes, p_swing)]
setkey(sp_lookup, cf_batter, oz, strikes)
LG_SWING  <- lg_cell[, .(oz, strikes, lg)]
setkey(LG_SWING, oz, strikes)

# K_BORROW is the shrinkage constant: a pitcher's own pool is worth its own size, the
# borrowed pool is worth K_BORROW pitches
K_BORROW <- 100
MIN_OWN  <- 10

# Draw a borrowed sample shaped like P's own arsenal: for each family, a share of the
# draw equal to that family's share of HIS pitches to this side. Pitches thrown by P
# himself are excluded (they are the "own" pool), and so are pitches thrown to B by
# anyone - borrowing B's own swing decisions against similar stuff would leak exactly
# the thing being predicted
draw_borrowed <- function(P, S, B, usage, n_total) {
  idx <- integer(0)
  for (f in names(usage)) {
    want <- round(usage[[f]] * n_total)
    if (want < 1L) next
    cand <- fam_rows[[paste(f, S, sep = "_")]]
    if (is.null(cand)) next
    cand <- cand[te_pitcher[cand] != P & te_batter[cand] != B]
    if (!length(cand)) next
    idx <- c(idx, if (length(cand) > want) sample(cand, want) else cand)
  }
  idx
}

score_matchups <- function(pairs, n_samp = N_SAMP, keep_detail = FALSE) {
  meta <- vector("list", nrow(pairs))
  cf <- rbindlist(lapply(seq_len(nrow(pairs)), function(i) {
    P <- pairs$pitcher[i]; S <- pairs$stand[i]; B <- pairs$batter[i]
    key  <- paste(P, S, sep = "_")
    pool <- pools[[key]]
    if (is.null(pool)) return(NULL)
    ok <- pool_batter[[key]] != B
    n_own <- sum(ok)
    if (n_own < MIN_OWN) return(NULL)

    # own draw
    idx <- which(ok)
    if (length(idx) > n_samp) idx <- sample(idx, n_samp)
    own <- cbind(pair = i, src = "own", cf_batter = B, pool[idx])

    # borrowed draw, shaped by his usage over families on this platoon side
    fv <- pool_family[[key]][ok]
    fv <- fv[!is.na(fv)]
    bor <- NULL
    if (length(fv)) {
      usage <- prop.table(table(fv))
      bidx  <- draw_borrowed(P, S, B, usage, n_samp)
      if (length(bidx)) bor <- cbind(pair = i, src = "borrow", cf_batter = B, teC[bidx])
    }
    # n_own is the number available, not the number sampled: the shrinkage weight must
    # reflect how much real evidence exists, not how much of it I chose to score
    meta[[i]] <<- data.table(pair = i, n_own = n_own,
                             n_borrow = if (is.null(bor)) 0L else nrow(bor))
    rbind(own, bor)
  }))
  if (is.null(cf) || !nrow(cf)) return(NULL)
  meta <- rbindlist(meta)

  # swap in the counterfactual batter's profile; everything else is the pitch as thrown
  cf <- merge(cf, bo26, by.x = "cf_batter", by.y = "batter", all.x = TRUE)
  cf <- merge(cf, bc26, by.x = c("cf_batter","pclass"), by.y = c("batter","pclass"), all.x = TRUE)
  cf <- cf[!is.na(b_whiff) & !is.na(bc_whiff)]

  X <- xgb.DMatrix(as.matrix(cf[, ..FULL]))
  cf[, `:=`(xwhiff = predict(m_whiff, X),
            xinplay = predict(m_inplay, X),
            xcon = predict(m_con, X))]
  cf[, xdamage := xinplay * xcon]

  # Attach this hitter's own swing propensity for each pooled pitch. Unknown hitters and
  # unseen cells fall back to the league rate, which makes their weights flat
  cf[, oz := as.integer(zone > 9)]
  cf[, w  := sp_lookup[.(cf$cf_batter, cf$oz, cf$strikes), p_swing]]
  cf[is.na(w), w := LG_SWING[.(cf[is.na(w)]$oz, cf[is.na(w)]$strikes), lg]]
  cf[is.na(w), w := 1]

  # xContact is E[xwOBA | ball in play], so averaging it over pitches answers a question
  # nobody asked - it weights pitches the hitter would rarely put in play equally with
  # ones he would. Weighting by P(in play) makes it the arsenal's expected damage given
  # contact actually happens. xDamage is unaffected: it is already a per-pitch mean
  
  agg <- cf[, .(nscored = .N,
                xWhiff = weighted.mean(xwhiff, w),
                xContact = sum(w * xinplay * xcon) / sum(w * xinplay),
                xDamage = weighted.mean(xdamage, w),
                xWhiff_unw = mean(xwhiff),
                xContact_unw = sum(xinplay * xcon) / sum(xinplay),
                xDamage_unw = mean(xdamage),
                oz_raw = mean(oz),
                oz_wt = weighted.mean(oz, w)), by = .(pair, src)]
  # `ww`, not `w`: cf already carries a column called w (the per-pitch swing weight), and
  # two different things one letter apart in the same function is how mistakes get made
  MEAS <- c("nscored","xWhiff","xContact","xDamage",
            "xWhiff_unw","xContact_unw","xDamage_unw","oz_raw","oz_wt")
  ww <- dcast(agg, pair ~ src, value.var = MEAS)
  for (v in paste0(MEAS, "_borrow")) if (!v %in% names(ww)) ww[, (v) := NA_real_]
  ww <- merge(ww, meta, by = "pair")

  ww[, wt := fifelse(is.na(xWhiff_borrow), 1, n_own / (n_own + K_BORROW))]
  for (m in c("xWhiff","xContact","xDamage",
              "xWhiff_unw","xContact_unw","xDamage_unw")) {
    o <- paste0(m, "_own"); b <- paste0(m, "_borrow")
    ww[, (m) := wt * get(o) + (1 - wt) * fifelse(is.na(get(b)), get(o), get(b))]
  }
  ww[, pitches_scored := nscored_own + fifelse(is.na(nscored_borrow), 0, nscored_borrow)]
  # Pool composition before and after reweighting
  ww[, `:=`(oz_pool = oz_raw_own, oz_pool_wt = oz_wt_own)]

  res <- cbind(pairs[ww$pair], ww[, .(pitches_scored, n_own, n_borrow, wt,
                                      xWhiff, xContact, xDamage,
                                      xWhiff_unw, xContact_unw, xDamage_unw,
                                      oz_pool, oz_pool_wt,
                                      xWhiff_own, xWhiff_borrow,
                                      xWhiff_unw_own, xWhiff_unw_borrow,
                                      xContact_own, xContact_borrow,
                                      xDamage_own, xDamage_borrow,
                                      xContact_unw_own, xContact_unw_borrow,
                                      xDamage_unw_own, xDamage_unw_borrow)])
  if (keep_detail) attr(res, "detail") <- cf
  res
}

# ---- validation -------------------------------------------------------------
say("\nscoring 2026 head-to-head matchups...\n")
hh <- te[, .(swings = .N, whiff_obs = mean(whiff),
             stand = stand[1],
             b_whiff = b_whiff[1], p_whiff = p_whiff[1]),
         by = .(batter, pitcher)][swings >= MIN_HH]
say("  matchups with >=%d swings: %s\n", MIN_HH, format(nrow(hh), big.mark=","))

t_sc <- system.time(ms <- score_matchups(hh))
say("  scored %s matchups in %.1f min\n", format(nrow(ms), big.mark=","), t_sc[["elapsed"]]/60)
say("  borrowing: %s matchups drew cluster-mates | median own-weight %.3f\n",
    format(sum(ms$n_borrow > 0), big.mark=","), median(ms$wt))

# THE CONTROL, scored now while the pools are live. Families are permuted across cells,
# preserving the size distribution but destroying their meaning, and the identical
# machinery is re-pointed at them. If borrowing from random pitchers does as well as
# borrowing from similar ones, the clustering captures nothing and the whole idea is decoration
say("\n  scoring the shuffled-label control...\n")
set.seed(999)
shuf_map <- copy(fam_map)[, family := sample(family)]
te_shuf <- shuf_map[te[, .(pitcher, pitch_type)], on = c("pitcher","pitch_type")]$family
I2 <- build_fam_index(te_shuf)
fam_rows <- I2$rows; pool_family <- I2$pool
ms_shuf <- score_matchups(hh)
fam_rows <- FAMIDX$rows; pool_family <- FAMIDX$pool
say("  control scored: %s matchups\n", format(nrow(ms_shuf), big.mark=","))
arrow::write_parquet(ms_shuf, file.path(MODELS, "matchup_scores_shuffled_2026.parquet"),
                     compression = "zstd")
rm(I2, te_shuf, shuf_map); invisible(gc())

lg <- mean(te$whiff)
lo <- function(p) log(pmin(pmax(p, 1e-6), 1-1e-6) / (1 - pmin(pmax(p, 1e-6), 1-1e-6)))
ms[, base_bat := b_whiff]
ms[, base_pit := p_whiff]
ms[, base_log5 := plogis(lo(b_whiff) + lo(p_whiff) - lo(lg))]

wcor <- function(x, y, w) { mx <- weighted.mean(x, w); my <- weighted.mean(y, w)
  sum(w*(x-mx)*(y-my)) / sqrt(sum(w*(x-mx)^2) * sum(w*(y-my)^2)) }
wrmse <- function(x, y, w) sqrt(weighted.mean((x - y)^2, w))

# Pair-level correlation is attenuated by sampling noise in whiff_obs (median ~20 swings),
# identically for every method, so the ranking is fair even though the levels are modest
# Swing-level logloss is the unattenuated version: assign each swing its matchup's score
sw <- merge(te[, .(batter, pitcher, whiff)], ms[, .(batter, pitcher, xWhiff, xWhiff_unw,
                                                    base_bat, base_pit, base_log5)],
            by = c("batter","pitcher"))
say("  swing-level validation rows: %s\n", format(nrow(sw), big.mark=","))

# Both versions of the pool are scored, and the unweighted one is not a curiosity: the
# counterfactual pool is built from `te`, which holds swings only, so every pitch in it
# was already chosen by the hitter who faced it. Weighting those pitches again by
# P(this hitter swings) applies the same selection twice. Row 5 is the version without
# that second application. Which of the two is better is settled below rather than
# asserted here, and both are reported whichever way it falls
val <- rbindlist(lapply(c("base_bat","base_pit","base_log5","xWhiff","xWhiff_unw"), function(m)
  data.table(method = c(base_bat = "1. batter prior only", base_pit = "2. pitcher prior only",
                        base_log5 = "3. log5 (both, no interaction)",
                        xWhiff = "4. matchup score (propensity-weighted pool)",
                        xWhiff_unw = "5. matchup score (unweighted pool)")[m],
             pair_wcor = round(wcor(ms[[m]], ms$whiff_obs, ms$swings), 4),
             pair_wRMSE = round(wrmse(ms[[m]], ms$whiff_obs, ms$swings), 5),
             swing_AUC = round(auc(sw$whiff, sw[[m]]), 4),
             swing_logloss = round(logloss(sw$whiff, sw[[m]]), 5))))
say("\n==== DOES THE MATCHUP SCORE BEAT THE OBVIOUS ALTERNATIVES? ====\n")
print(val); flush(stdout())
say("\n2026 whiff base rate %.4f | intercept-only swing logloss %.5f\n",
    lg, logloss(sw$whiff, rep(lg, nrow(sw))))

# ---- DO THE SWING-PROPENSITY WEIGHTS EARN THEIR PLACE? ----------------------
# The weights exist to re-shape the pool to this hitter's own swing decisions. The test
# they have to pass is stated in one line: the weighted pool's out-of-zone share should
# sit closer to what the hitter actually swung at than the raw pool's does. If it sits
# further away, the correction is pushing in the wrong direction and the honest thing is
# to print that, not to keep the weights because they were effortful to build
val_oz <- merge(te[, .(batter, pitcher, oz = as.integer(zone > 9))],
                ms[, .(batter, pitcher)], by = c("batter","pitcher"))[, mean(oz, na.rm = TRUE)]
oz_raw <- weighted.mean(ms$oz_pool, ms$swings)
oz_wtd <- weighted.mean(ms$oz_pool_wt, ms$swings)
say("\n==== DO THE SWING-PROPENSITY WEIGHTS EARN THEIR PLACE? ====\n")
say("  out-of-zone share the hitter ACTUALLY swung at : %.4f   <- the target\n", val_oz)
say("  pool out-of-zone share, raw                    : %.4f   (off by %+.4f)\n",
    oz_raw, oz_raw - val_oz)
say("  pool out-of-zone share, propensity-weighted    : %.4f   (off by %+.4f)\n",
    oz_wtd, oz_wtd - val_oz)
say("  -> weighting moves the pool %s the target\n",
    if (abs(oz_wtd - val_oz) < abs(oz_raw - val_oz)) "TOWARDS" else "AWAY FROM")

b_wtd <- weighted.mean(ms$xWhiff - ms$whiff_obs, ms$swings)
b_unw <- weighted.mean(ms$xWhiff_unw - ms$whiff_obs, ms$swings)
say("\n  level bias (predicted - observed), weighted by swings:\n")
say("    propensity-weighted pool : %+.5f\n", b_wtd)
say("    unweighted pool          : %+.5f\n", b_unw)

wcmp <- data.table(
  version = c("propensity-weighted pool", "unweighted pool"),
  pair_wcor = round(c(wcor(ms$xWhiff, ms$whiff_obs, ms$swings),
                       wcor(ms$xWhiff_unw, ms$whiff_obs, ms$swings)), 4),
  pair_wRMSE = round(c(wrmse(ms$xWhiff, ms$whiff_obs, ms$swings),
                       wrmse(ms$xWhiff_unw, ms$whiff_obs, ms$swings)), 5),
  swing_AUC = round(c(auc(sw$whiff, sw$xWhiff), auc(sw$whiff, sw$xWhiff_unw)), 4),
  level_bias = round(c(b_wtd, b_unw), 5),
  oz_share = round(c(oz_wtd, oz_raw), 4),
  oz_target = round(val_oz, 4))
print(wcmp); flush(stdout())
fwrite(wcmp, file.path(TABS, "T46_propensity_weight_check.csv"))
say("  wrote T46_propensity_weight_check.csv\n")

# Deciles of the reported score
say("\n==== calibration of the matchup score (deciles of the unweighted pool) ====\n")
ms[, dec := cut(xWhiff_unw, quantile(xWhiff_unw, seq(0, 1, .1)), include.lowest = TRUE,
                labels = paste0("D", 1:10))]
print(ms[, .(matchups = .N, swings = sum(swings),
             predicted = round(weighted.mean(xWhiff_unw, swings), 4),
             actual = round(weighted.mean(whiff_obs, swings), 4)), by = dec][order(dec)])
flush(stdout())

say("\n==== spread of xDamage across matchups ====\n")
say("  xWhiff   P10-P90: %.4f - %.4f\n",
    quantile(ms$xWhiff_unw, .1), quantile(ms$xWhiff_unw, .9))
say("  xDamage  P10-P90: %.4f - %.4f  (%.2fx)\n", quantile(ms$xDamage_unw, .1),
    quantile(ms$xDamage_unw, .9),
    quantile(ms$xDamage_unw, .9) / quantile(ms$xDamage_unw, .1))

# ---- a worked scouting card -------------------------------------------------
nm <- rbind(
  unique(as.data.table(arrow::read_parquet(file.path(LB, "bat_tracking_leaderboard.parquet")))[
    player_type == "batter", .(id, name)], by = "id"),
  unique(as.data.table(arrow::read_parquet(file.path(LB, "swing_timing_pitcher_x_pitchtype.parquet")))[
    , .(id, name)], by = "id"))
nm <- unique(nm, by = "id")
nmap <- setNames(nm$name, as.character(nm$id))
pname <- function(id) { v <- unname(nmap[as.character(id)]); fifelse(is.na(v), as.character(id), v) }

ms[, `:=`(batter_name = pname(batter), pitcher_name = pname(pitcher))]
setorder(ms, -swings)

card <- ms[1, .(batter, pitcher, stand, swings, whiff_obs, batter_name, pitcher_name)]
say("\n==== WORKED SCOUTING CARD ====\n%s  vs  %s   (%d actual swings in 2026)\n",
    card$batter_name, card$pitcher_name, card$swings)
det <- score_matchups(card, n_samp = 100000, keep_detail = TRUE)

dd  <- attr(det, "detail")[src == "own"]
brk <- dd[, .(usage = .N/nrow(dd), velo = mean(release_speed),
              xWhiff = mean(xwhiff), xContact = sum(xinplay * xcon) / sum(xinplay),
              xDamage = mean(xdamage)), by = pitch_type][order(-usage)]
print(brk[, .(pitch_type, usage = round(usage,3), velo = round(velo,1),
              xWhiff = round(xWhiff,3), xContact = round(xContact,3), xDamage = round(xDamage,3))])
flush(stdout())

say("\n  arsenal-weighted: xWhiff %.3f | xContact %.3f | xDamage %.3f\n",
    det$xWhiff_unw, det$xContact_unw, det$xDamage_unw)
say("  actually observed whiff rate in this matchup: %.3f\n", card$whiff_obs)

# ---- per-pitch cards for the player-level results ---------------------------
CARD_N <- 400
CARD_SAMP <- 1000
cards <- ms[1:min(CARD_N, nrow(ms)),
            .(batter, pitcher, stand, swings, whiff_obs, batter_name, pitcher_name)]
say("\nbuilding per-pitch cards for the top %d matchups by swings...\n", nrow(cards))
t_cd <- system.time({
  cdet <- score_matchups(cards, n_samp = CARD_SAMP, keep_detail = TRUE)
  # own pool only, for the same reason the worked card used it: the borrowed half is a
  # shrinkage device for thin pools, and reporting it as this pitcher's usage would be
  # false. The blended arsenal-level score is attached separately below
  cd <- attr(cdet, "detail")[src == "own"]
  t40 <- cd[, .(pitches = .N,
                 velo = mean(release_speed),
                 xWhiff = mean(xwhiff),
                 xContact = sum(xinplay * xcon) / sum(xinplay),
                 xDamage = mean(xdamage)), by = .(pair, pitch_type)]
})
t40[, usage := pitches / sum(pitches), by = pair]
# `pair` indexes rows of `cards`, and score_matchups drops pairs it cannot score, so the
# index is attached after the call rather than carried through it
cards[, pair := .I]
t40 <- merge(t40, cards, by = "pair")
# the blended matchup-level score each card belongs to, so no figure has to re-derive it
# Unweighted on both sides of the merge. The per-pitch-type columns in t40 are plain
# means over the pool; taking the arsenal-level totals from the weighted columns made
# T41's own rows and its totals two different quantities
t40 <- merge(t40, cdet[, .(batter, pitcher,
                           xWhiff_all = xWhiff_unw, xContact_all = xContact_unw,
                           xDamage_all = xDamage_unw, n_own, n_borrow, wt)],
             by = c("batter", "pitcher"), all.x = TRUE)
setorder(t40, pair, -usage)
fwrite(t40, file.path(TABS, "T41_matchup_cards.csv"))
say("  %d matchups, %d matchup x pitch-type rows, %.1f min\n",
    uniqueN(t40$pair), nrow(t40), t_cd[["elapsed"]]/60)
rm(cdet, cd); invisible(gc())

say("\n==== most and least favourable matchups for the HITTER (xDamage) ====\n")
top <- ms[swings >= 20]
setorder(top, -xDamage_unw)
show <- function(x) x[, .(batter = batter_name, pitcher = pitcher_name, swings,
                          xWhiff = round(xWhiff_unw,3), xDamage = round(xDamage_unw,3),
                          obs_whiff = round(whiff_obs,3))]
say("\n  hitter-favourable:\n"); print(show(head(top, 8)))
say("\n  pitcher-favourable:\n"); print(show(tail(top, 8)))

fwrite(ars, file.path(TABS, "T23_pitcher_arsenal_2026.csv"))
fwrite(val, file.path(TABS, "T24_matchup_validation.csv"))
fwrite(brk, file.path(TABS, "T25_scouting_card_example.csv"))
arrow::write_parquet(ms, file.path(MODELS, "matchup_scores_2026.parquet"), compression = "zstd")
xgb.save(m_inplay, file.path(MODELS, "inplay_model.xgb"))
xgb.save(m_con,    file.path(MODELS, "contact_model.xgb"))
say("\nPart A complete: T23/T24/T25/T41 + matchup_scores + inplay/contact models (%.1f min)\n",
    as.numeric(difftime(Sys.time(), t0, units = "mins")))


# #############################################################################
# PART A2 -- THE PRESEASON SCORE: arsenals built through 2025
# #############################################################################

# Part A scores each 2026 matchup from the pitches that pitcher actually threw in 2026.
# Every hitter input is leakage-free, but the POOL is not a forecast: it is drawn from
# the season being predicted. A reader is entitled to ask whether the score would have
# worked in March, before any of those pitches existed, and the honest answer is that
# Part A cannot say

# This part answers it. Nothing changes except where the pool comes from - 2024-25
# instead of 2026. The hitter profiles are the same leakage-free ones, the three models
# are the same fitted objects, and score_matchups() is reused unmodified: the pool-side
# objects it reads are globals, so they are rebound here and restored afterwards, exactly
# as the shuffled-label control above does with the family index

say("\n#### PART A2: the preseason score (arsenals through 2025) ####\n\n")
t_pre0 <- Sys.time()

trp <- merge(trp, fam_map, by = c("pitcher", "pitch_type"), all.x = TRUE)
say("  2024-25 pool: %s pitches | %s pitchers | family label on %.2f%%\n",
    format(nrow(trp), big.mark = ","), format(uniqueN(trp$pitcher), big.mark = ","),
    100 * mean(!is.na(trp$family)))

SAVE26 <- list(pools = pools, pool_batter = pool_batter, pool_family = pool_family,
               fam_rows = fam_rows, te_pitcher = te_pitcher, te_batter = te_batter,
               teC = teC)

key_pre <- paste(trp$pitcher, trp$stand, sep = "_")
pools <- split(trp[, ..CF_KEEP], key_pre)
pool_batter <- split(trp$batter, key_pre)
pool_family <- split(trp$family, key_pre)
fam_rows <- split(seq_len(nrow(trp)), paste(trp$family, trp$stand, sep = "_"))
te_pitcher <- trp$pitcher
te_batter <- trp$batter
teC <- trp[, ..CF_KEEP]

t_ps <- system.time(ms_pre <- score_matchups(hh))
say("  scored %s of %s matchups in %.1f min (%.1f%% coverage)\n",
    format(nrow(ms_pre), big.mark = ","), format(nrow(hh), big.mark = ","),
    t_ps[["elapsed"]] / 60, 100 * nrow(ms_pre) / nrow(hh))

pools <- SAVE26$pools; pool_batter <- SAVE26$pool_batter
pool_family <- SAVE26$pool_family; fam_rows <- SAVE26$fam_rows
te_pitcher <- SAVE26$te_pitcher; te_batter <- SAVE26$te_batter; teC <- SAVE26$teC
rm(SAVE26, key_pre); invisible(gc())

# ---- like-for-like comparison on the matchups both can score ----------------
cmp <- merge(ms[, .(batter, pitcher, swings, whiff_obs, base_log5,
                    xWhiff_cond = xWhiff_unw, xDamage_cond = xDamage_unw)],
             ms_pre[, .(batter, pitcher, xWhiff_pre = xWhiff_unw, xDamage_pre = xDamage_unw,
                        n_own_pre = n_own, wt_pre = wt)],
             by = c("batter", "pitcher"))
say("\n  matchups scored by BOTH: %s (%.1f%% of the %s in Part A)\n",
    format(nrow(cmp), big.mark = ","), 100 * nrow(cmp) / nrow(ms),
    format(nrow(ms), big.mark = ","))
say("  dropped for want of a 2024-25 arsenal: %s\n",
    format(nrow(ms) - nrow(cmp), big.mark = ","))
say("  agreement between the two scores: r = %.4f\n",
    cor(cmp$xWhiff_cond, cmp$xWhiff_pre))

sw_c <- merge(te[, .(batter, pitcher, whiff)], cmp, by = c("batter", "pitcher"))
pre_val <- rbindlist(lapply(c("base_log5", "xWhiff_cond", "xWhiff_pre"), function(m)
  data.table(method = c(base_log5 = "1. log5 (preseason by construction)",
                        xWhiff_cond = "2. matchup score, 2026 arsenals (conditional)",
                        xWhiff_pre = "3. matchup score, 2024-25 arsenals (preseason)")[m],
             matchups = nrow(cmp),
             pair_wcor = round(wcor(cmp[[m]], cmp$whiff_obs, cmp$swings), 4),
             pair_wRMSE = round(wrmse(cmp[[m]], cmp$whiff_obs, cmp$swings), 5),
             swing_AUC = round(auc(sw_c$whiff, sw_c[[m]]), 4),
             swing_logloss = round(logloss(sw_c$whiff, sw_c[[m]]), 5))))
say("\n==== WHAT DOES KNOWING THE 2026 PITCHES ACTUALLY BUY? ====\n")
print(pre_val); flush(stdout())
say("\n  The gap between rows 2 and 3 is the part of Part A's result that depends on\n")
say("  having seen the season it predicts. Row 3 is the number a preseason user would get.\n")

fwrite(pre_val, file.path(TABS, "T43_preseason_vs_conditional.csv"))
arrow::write_parquet(ms_pre, file.path(MODELS, "matchup_scores_preseason_2026.parquet"),
                     compression = "zstd")
say("\nPart A2 complete: T43 + matchup_scores_preseason (%.1f min)\n",
    as.numeric(difftime(Sys.time(), t_pre0, units = "mins")))
rm(ms_pre, cmp, sw_c, trp); invisible(gc())


# trp is already gone - Part A2 drops it as its last act
rm(te, ms, sw, pools, pool_batter, bo26, bc26, m_inplay, m_con, dd, det)
invisible(gc())


# #############################################################################
# PART B - DOES THE SCORE ADD ANYTHING BEYOND log5?
# #############################################################################

# Part A asked whether the arsenal-weighted score beats log5 outright. It does not.
# But that framing is unfair to the structural model and unfair to this thesis' claim:

#   log5 combines two realized aggregate rates (each hitter's and pitcher's own whiff
#   rate, measured on their own swings). The matchup score reconstructs the rate from
#   pitch-level components and never uses those aggregates. Asking the reconstruction to
#   beat the aggregates alone asks it to re-derive information it deliberately discarded
set.seed(1127)
t0 <- Sys.time()
say("\n\n#### PART B: incremental value over log5 ####\n\n")

ms <- as.data.table(arrow::read_parquet(file.path(MODELS, "matchup_scores_2026.parquet")))
sw <- as.data.table(arrow::read_parquet(file.path(MODELS, "test_predictions_2026.parquet")))
say("matchups %s | 2026 swings %s\n",
    format(nrow(ms), big.mark=","), format(nrow(sw), big.mark=","))

stopifnot(all(c("xWhiff_unw", "xDamage_unw", "xContact_unw") %in% names(ms)))
ms[, `:=`(xWhiff_wtd = xWhiff, xContact_wtd = xContact, xDamage_wtd = xDamage,
          xWhiff = xWhiff_unw, xContact = xContact_unw, xDamage = xDamage_unw)]
say("Part B reports the UNWEIGHTED pool as the matchup score (see T46).\n")

lo <- function(p) { p <- pmin(pmax(p, 1e-6), 1 - 1e-6); log(p / (1 - p)) }

# How much room is there to add? If the two scores are near-collinear across matchups the
# increment is bounded by construction and that is worth knowing before testing it
say("\ncorrelation across matchups, log5 vs matchup score: %.4f\n",
    cor(ms$base_log5, ms$xWhiff))
say("SD of logit(log5) %.4f | SD of logit(xWhiff) %.4f | SD of the residual %.4f\n",
    sd(lo(ms$base_log5)), sd(lo(ms$xWhiff)),
    sd(residuals(lm(lo(xWhiff) ~ lo(base_log5), data = ms))))

d <- merge(sw[, .(batter, pitcher, whiff, zone)],
           ms[, .(batter, pitcher, swings, whiff_obs, base_log5, xWhiff, xDamage,
                  b_whiff, p_whiff, batter_name, pitcher_name)],
           by = c("batter","pitcher"))
d[, `:=`(x_log5 = lo(base_log5), x_mu = lo(xWhiff))]
say("swing-level rows: %s\n", format(nrow(d), big.mark=","))

# ---- (a) the test, fitted at the unit where rows are independent -----------
say("\n==== (a) does logit(xWhiff) earn its place on top of log5? ====\n")
ag <- d[, .(whiffs = sum(whiff), n = .N,
            x_log5 = x_log5[1], x_mu = x_mu[1]), by = .(batter, pitcher)]
stopifnot(nrow(ag) == uniqueN(d[, .(batter, pitcher)]), sum(ag$n) == nrow(d))
say("  fitted on %s matchups (%s swings), not on the swings directly\n",
    format(nrow(ag), big.mark=","), format(sum(ag$n), big.mark=","))

g0 <- glm(cbind(whiffs, n - whiffs) ~ x_log5,        data = ag, family = binomial)
g1 <- glm(cbind(whiffs, n - whiffs) ~ x_log5 + x_mu, data = ag, family = binomial)

# OVERDISPERSION
phi <- sum(residuals(g1, type = "pearson")^2) / df.residual(g1)
say("  overdispersion phi = %.3f  -> %s\n", phi,
    if (phi > 1.1) "OVERDISPERSED: using quasi-binomial with an F test"
    else "within binomial expectation: the LRT stands")

if (phi > 1.1) {
  q0 <- glm(cbind(whiffs, n - whiffs) ~ x_log5,        data = ag, family = quasibinomial)
  q1 <- glm(cbind(whiffs, n - whiffs) ~ x_log5 + x_mu, data = ag, family = quasibinomial)
  print(anova(q0, q1, test = "F")); flush(stdout())
  say("\ncoefficients (quasi-binomial, dispersion-corrected SEs):\n")
  print(round(summary(q1)$coefficients, 4)); flush(stdout())
  a_fit <- q1
} else {
  print(anova(g0, g1, test = "LRT")); flush(stdout())
  say("\ncoefficients:\n")
  print(round(summary(g1)$coefficients, 4)); flush(stdout())
  say("\nAIC: log5 only %.1f | + matchup score %.1f  (change %.1f)\n",
      AIC(g0), AIC(g1), AIC(g1) - AIC(g0))
  a_fit <- g1
}

# Reverse direction: does log5 still earn its place on top of the matchup score? If both
# increments survive, the two carry genuinely different information
g2 <- glm(cbind(whiffs, n - whiffs) ~ x_mu, data = ag, family = binomial)
say("\nreverse check -- log5 added on top of the matchup score:\n")
print(anova(g2, g1, test = "LRT")); flush(stdout())

say("\n-- for the record: the swing-level fit this replaced --\n")
m1 <- glm(whiff ~ x_log5 + x_mu, data = d, family = binomial)
se_naive <- summary(m1)$coefficients["x_mu", "Std. Error"]
se_grp   <- summary(a_fit)$coefficients["x_mu", "Std. Error"]
say("   x_mu SE: swing-level %.4f | matchup-level %.4f  (understated %.2fx)\n",
    se_naive, se_grp, se_grp / se_naive)
if (requireNamespace("sandwich", quietly = TRUE)) {
  cl    <- as.integer(factor(paste(d$batter, d$pitcher)))
  se_cl <- sqrt(diag(sandwich::vcovCL(m1, cluster = cl)))["x_mu"]
  say("   cluster-robust SE on the swing-level fit: %.4f (%.2fx the naive one)\n",
      se_cl, se_cl / se_naive)
  say("   -- it lands near the matchup-level SE, as it should; the two agree.\n")
}

# ---- (b) cross-validated, held out by matchup ------------------------------
say("\n==== (b) 5-fold CV, held out by matchup ====\n")
pairs <- unique(d[, .(batter, pitcher)])
pairs[, fold := sample(rep(1:5, length.out = .N))]
d <- merge(d, pairs, by = c("batter","pitcher"))

cv <- rbindlist(lapply(1:5, function(k) {
  trn <- d[fold != k]; tst <- d[fold == k]
  f0 <- glm(whiff ~ x_log5, data = trn, family = binomial)
  f1 <- glm(whiff ~ x_log5 + x_mu, data = trn, family = binomial)
  f2 <- glm(whiff ~ x_mu, data = trn, family = binomial)
  p0 <- predict(f0, tst, type = "response")
  p1 <- predict(f1, tst, type = "response")
  p2 <- predict(f2, tst, type = "response")
  data.table(fold = k, n = nrow(tst),
             ll_log5 = logloss(tst$whiff, p0), ll_both = logloss(tst$whiff, p1),
             ll_mu = logloss(tst$whiff, p2),
             auc_log5 = auc(tst$whiff, p0), auc_both = auc(tst$whiff, p1),
             auc_mu = auc(tst$whiff, p2))
}))
cvs <- cv[, .(logloss_log5 = round(weighted.mean(ll_log5, n), 5),
              logloss_matchup = round(weighted.mean(ll_mu, n), 5),
              logloss_both = round(weighted.mean(ll_both, n), 5),
              AUC_log5 = round(weighted.mean(auc_log5, n), 4),
              AUC_matchup = round(weighted.mean(auc_mu, n), 4),
              AUC_both = round(weighted.mean(auc_both, n), 4))]
print(cvs); flush(stdout())
say("\nlogloss improvement from adding the matchup score: %.5f\n",
    cvs$logloss_log5 - cvs$logloss_both)
say("AUC improvement from adding the matchup score:     %+.4f\n",
    cvs$AUC_both - cvs$AUC_log5)
say("\nper-fold, so the improvement can be checked for consistency rather than averaged away:\n")
print(cv[, .(fold, n, d_logloss = round(ll_log5 - ll_both, 5),
             d_AUC = round(auc_both - auc_log5, 4))]); flush(stdout())

# ---- (c) pair level --------------------------------------
say("\n==== (c) pair-level weighted regression ====\n")
pm0 <- lm(whiff_obs ~ base_log5,          data = ms, weights = swings)
pm1 <- lm(whiff_obs ~ base_log5 + xWhiff, data = ms, weights = swings)
print(round(summary(pm1)$coefficients, 5)); flush(stdout())
say("\nweighted R2: log5 only %.4f | + matchup score %.4f  (change %+.4f)\n",
    summary(pm0)$r.squared, summary(pm1)$r.squared,
    summary(pm1)$r.squared - summary(pm0)$r.squared)
print(anova(pm0, pm1)); flush(stdout())

# ---- the diagnosis, as a falsifiable check ---------------------------------
say("\n==== is the failure really swing-decision selection? ====\n")
chase <- sw[, .(chase = mean(zone > 9, na.rm = TRUE), n_sw = .N), by = batter][n_sw >= 200]
ms2 <- merge(ms, chase, by = "batter")
ms2[, err := xWhiff - whiff_obs]
say("batters with >=200 swings: %s | league chase share %.4f\n",
    format(nrow(chase), big.mark=","), mean(chase$chase))
say("\ncorrelation of (predicted - actual) with the hitter's own chase rate: %.4f\n",
    cor(ms2$err, ms2$chase))
say("PREDICTED BY THE DIAGNOSIS: negative. Disciplined hitters swing at tamer pitches than\n")
say("the pool implies, so the model should OVER-predict them; chasers the reverse.\n")

ms2[, cq := cut(chase, quantile(chase, seq(0, 1, .2)), include.lowest = TRUE,
                labels = paste0("Q", 1:5))]
say("\nby quintile of hitter chase rate (Q1 = most disciplined):\n")
print(ms2[, .(matchups = .N, chase = round(mean(chase), 4),
              predicted = round(weighted.mean(xWhiff, swings), 4),
              actual = round(weighted.mean(whiff_obs, swings), 4),
              error = round(weighted.mean(err, swings), 4)), by = cq][order(cq)])
flush(stdout())

# Same test for log5, which should show no such pattern: its inputs are measured on each
# hitter's own swings, so it never imports anyone else's discipline. A much weaker
# correlation here is what makes the mechanism specific rather than a generic artifact
ms2[, err5 := base_log5 - whiff_obs]
say("\nsame correlation for log5 (expected ~0 if the mechanism is specific): %.4f\n",
    cor(ms2$err5, ms2$chase))

fwrite(cvs, file.path(TABS, "T26_incremental_cv.csv"))
fwrite(ms2[, .(matchups = .N, chase = round(mean(chase), 4),
               predicted = round(weighted.mean(xWhiff, swings), 4),
               actual = round(weighted.mean(whiff_obs, swings), 4),
               error = round(weighted.mean(err, swings), 4)), by = cq][order(cq)],
       file.path(TABS, "T27_chase_selection_diagnosis.csv"))
say("\nPart B complete: T26/T27  (%.1f min)\n",
    as.numeric(difftime(Sys.time(), t0, units = "mins")))

rm(d, ag, cv, ms2, g0, g1, g2, m1, pm0, pm1); invisible(gc())


# #############################################################################
# PART C - WHERE DOES THE OVER-PREDICTION LIVE?
# #############################################################################

# Part B established that the matchup score over-predicts whiff rates by roughly one point
# across the board. This splits the bias into its two possible homes and tests each

# The matchup score differs from the pitch-level model in exactly one way: it is evaluated
# on a pool of pitches the pitcher threw to other hitters, instead of on the pitches he
# actually threw in the matchup
t0 <- Sys.time()
say("\n\n#### PART C: bias decomposition ####\n\n")

ms <- as.data.table(arrow::read_parquet(file.path(MODELS, "matchup_scores_2026.parquet")))
# Same rename as Part B, and it matters more here than anywhere: this section exists to
# explain a level bias, and the two conventions differ by exactly a level shift. Analyzing
# the weighted score's -0.033 while the results table reports the unweighted score's
# +0.014 would attribute a bias the reported method does not have

# The weighted score is kept under xWhiff_wtd, NOT discarded, because the block below
# compares the two head to head and must name each one explicitly
stopifnot(all(c("xWhiff_unw", "xDamage_unw", "xContact_unw") %in% names(ms)))
ms[, `:=`(xWhiff_wtd = xWhiff, xContact_wtd = xContact, xDamage_wtd = xDamage,
          xWhiff = xWhiff_unw, xContact = xContact_unw, xDamage = xDamage_unw)]
sw <- as.data.table(arrow::read_parquet(file.path(MODELS, "test_predictions_2026.parquet")))
sw[, oz := as.integer(zone > 9)]

# the swings belonging to a scored matchup
val <- merge(sw, ms[, .(batter, pitcher, xWhiff, swings, whiff_obs)],
             by = c("batter","pitcher"))
say("validation swings %s across %s matchups | all 2026 swings %s\n",
    format(nrow(val), big.mark=","), format(nrow(ms), big.mark=","),
    format(nrow(sw), big.mark=","))

# ---- 1. split the bias ------------------------------------------------------
obs <- mean(val$whiff)
pfull <- mean(val$p_full)
mu <- weighted.mean(ms$xWhiff, ms$swings)

say("\n==== where does the bias live? ====\n")
say("  actual whiff rate, validation matchups : %.4f\n", obs)
say("  Stage 2 model on the ACTUAL pitches    : %.4f   (model term  %+.4f)\n", pfull, pfull - obs)
say("  matchup score from the POOL            : %.4f   (pool term   %+.4f)\n", mu, mu - pfull)
say("  ------------------------------------------------------------\n")
say("  total bias to explain                  : %+.4f\n", mu - obs)

# DID THE SWING-PROPENSITY WEIGHTS WORK?
if (all(c("xWhiff_wtd","oz_pool","oz_pool_wt") %in% names(ms))) {
  mu_wtd <- weighted.mean(ms$xWhiff_wtd, ms$swings)
  say("\n==== effect of the swing-propensity weights ====\n")
  say("  pool term, UNWEIGHTED pool (reported) : %+.4f\n", mu     - pfull)
  say("  pool term, propensity-WEIGHTED pool   : %+.4f\n", mu_wtd - pfull)
  say("  weighting makes |pool term| %s by %.4f\n",
      if (abs(mu_wtd - pfull) < abs(mu - pfull)) "SMALLER" else "LARGER",
      abs(abs(mu_wtd - pfull) - abs(mu - pfull)))
  say("\n  pool out-of-zone share, raw       : %.4f\n", weighted.mean(ms$oz_pool, ms$swings))
  say("  pool out-of-zone share, weighted  : %.4f\n", weighted.mean(ms$oz_pool_wt, ms$swings))
  say("  what the hitter actually swung at : %.4f   <- the target\n", mean(val$oz))
  say("\n  The weighted share should sit CLOSER to what the hitter actually swung at. It\n")
  say("  does not: the propensity estimate is fitted over ALL pitches while the pool holds\n")
  say("  swings only, so the weights re-apply a selection the pool already carries.\n")

  # And the thing the diagnosis predicted: the error should no longer track chase rate
  ch <- sw[, .(chase = mean(oz, na.rm = TRUE), n_sw = .N), by = batter][n_sw >= 200]
  m2c <- merge(ms, ch, by = "batter")
  say("\n  correlation of error with hitter chase rate:\n")
  say("    unweighted pool (reported) : %+.4f\n", cor(m2c$xWhiff     - m2c$whiff_obs, m2c$chase))
  say("    propensity-weighted pool   : %+.4f\n", cor(m2c$xWhiff_wtd - m2c$whiff_obs, m2c$chase))
  say("    (log5, which imports nobody's decisions, sits near -0.026)\n")
}

# ---- 2. is the validation set special? -------------------------------------
say("\n==== Stage 2 model calibration: these matchups vs all 2026 swings ====\n")
cmp <- rbindlist(list(
  data.table(sample = "all 2026 swings", n = nrow(sw),
             predicted = mean(sw$p_full), actual = mean(sw$whiff)),
  data.table(sample = "validation matchups", n = nrow(val),
             predicted = mean(val$p_full), actual = mean(val$whiff)),
  data.table(sample = "all other swings", n = nrow(sw) - nrow(val),
             predicted = NA_real_, actual = NA_real_)))
oth <- sw[!val, on = c("batter","pitcher")]
cmp[3, `:=`(predicted = mean(oth$p_full), actual = mean(oth$whiff))]
cmp[, bias := round(predicted - actual, 4)]
print(cmp[, .(sample, n, predicted = round(predicted,4), actual = round(actual,4), bias)])
flush(stdout())

# ---- 3. familiarity / times through the order ------------------------------
say("\n==== familiarity: is the times-through-order bias gone? ====\n")
stopifnot("tto_cap" %in% names(sw))

tt <- sw[, .(swings = .N, predicted = mean(p_full), actual = mean(whiff)),
         by = tto_cap][order(tto_cap)]
tt[, bias := round(predicted - actual, 4)]
print(tt[, .(times_faced = tto_cap, swings, predicted = round(predicted,4),
             actual = round(actual,4), bias)]); flush(stdout())

say("\n  exposure profile of the two samples (mean times-faced-in-game):\n")
valk <- sw[ms[, .(batter, pitcher)], on = c("batter","pitcher"), nomatch = 0]
say("    validation matchups %.3f | all other swings %.3f\n",
    mean(valk$tto), mean(sw[!ms, on = c("batter","pitcher")]$tto))

# ---- 4. pool vs pair composition -------------------------------------------
# Direct measurement of the mechanism: is the pool of pitches the score averages over
# actually harder than the pitches the hitter swung at in the matchup?
say("\n==== composition: the pool vs what the hitter actually swung at ====\n")
pool <- sw[, .(pool_n = .N, pool_oz = mean(oz), pool_2k = mean(strikes == 2),
               pool_velo = mean(release_speed, na.rm = TRUE)),
           by = .(pitcher, stand)]
pair <- val[, .(pair_oz = mean(oz), pair_2k = mean(strikes == 2),
                pair_velo = mean(release_speed, na.rm = TRUE)),
            by = .(batter, pitcher, stand)]
cp <- merge(pair, pool, by = c("pitcher","stand"))
cp <- merge(cp, ms[, .(batter, pitcher, xWhiff, whiff_obs, swings)],
            by = c("batter","pitcher"))
cp[, err := xWhiff - whiff_obs]
cp[, d_oz := pool_oz - pair_oz]

say("  out-of-zone share   pool %.4f | matchup %.4f | gap %+.4f\n",
    weighted.mean(cp$pool_oz, cp$swings), weighted.mean(cp$pair_oz, cp$swings),
    weighted.mean(cp$d_oz, cp$swings))
say("  two-strike share    pool %.4f | matchup %.4f | gap %+.4f\n",
    weighted.mean(cp$pool_2k, cp$swings), weighted.mean(cp$pair_2k, cp$swings),
    weighted.mean(cp$pool_2k - cp$pair_2k, cp$swings))

# How much whiff does one point of out-of-zone share buy? Use the model's own predictions
# on real swings, so the conversion is on the same scale as the bias
eff_oz <- mean(val[oz == 1]$p_full) - mean(val[oz == 0]$p_full)
say("\n  model's whiff gap, out-of-zone minus in-zone swings: %.4f\n", eff_oz)
say("  bias implied by the out-of-zone gap alone: %+.4f  (of %+.4f pool term)\n",
    weighted.mean(cp$d_oz, cp$swings) * eff_oz, mu - pfull)

say("\n  correlation of error with (pool - matchup) out-of-zone gap: %.4f\n",
    cor(cp$err, cp$d_oz))
cp[, dq := cut(d_oz, quantile(d_oz, seq(0, 1, .2)), include.lowest = TRUE,
               labels = paste0("Q", 1:5))]
print(cp[, .(matchups = .N, d_oz = round(mean(d_oz), 4),
             predicted = round(weighted.mean(xWhiff, swings), 4),
             actual = round(weighted.mean(whiff_obs, swings), 4),
             error = round(weighted.mean(err, swings), 4)), by = dq][order(dq)])
flush(stdout())

# ---- 5. population effect ---------------------------------------------------
# Are the hitters who reach 12+ swings against a pitcher better than the pool's average
# hitter? If so the pool is populated by weaker hitters and reads as harder than it is
say("\n==== population: validation hitters vs the pool's hitters ====\n")
bstat <- sw[, .(n = .N, whiff = mean(whiff), oz = mean(oz)), by = batter]
vb <- unique(ms$batter)
bstat[, in_val := batter %in% vb]
print(bstat[, .(batters = .N, swings = sum(n),
                whiff_rate = round(weighted.mean(whiff, n), 4),
                oz_rate = round(weighted.mean(oz, n), 4)), by = in_val])
flush(stdout())

fwrite(cmp, file.path(TABS, "T28_bias_decomposition.csv"))

fwrite(tt,  file.path(TABS, "T31_exposure_bias_capped.csv"))
say("\nPart C complete: T28/T31  (%.1f min)\n",
    as.numeric(difftime(Sys.time(), t0, units = "mins")))

rm(ms, sw, val, cp, pool, pair, oth, valk); invisible(gc())


# #############################################################################
# PART D -- EXPOSURE ABLATION
# #############################################################################

# A controlled test of the exposure features

# One fit, not four: the ablation only needs the full rung.
set.seed(2026)
t0 <- Sys.time()
say("\n\n#### PART D: exposure ablation ####\n\n")

say("loading...\n")
mod <- build_model_frame(load_swings())
tr <- mod[season %in% c(2024, 2025)]
te <- mod[season == 2026]
rm(mod); invisible(gc())

NOEXP <- setdiff(F_FULL, c("tto", "prior_pitches_game"))
say("\nfull model: %d features | ablated: %d (dropped tto, prior_pitches_game)\n",
    length(F_FULL), length(NOEXP))

say("\nfitting the no-exposure model...\n")
vi <- sample(nrow(tr), floor(0.15 * nrow(tr)))
m <- xgb.train(
  params = list(objective = "binary:logistic", eta = 0.05, max_depth = 6, subsample = 0.8,
                colsample_bytree = 0.8, min_child_weight = 50, nthread = 4,
                eval_metric = "logloss"),
  data = xgb.DMatrix(as.matrix(tr[-vi, NOEXP, with = FALSE]), label = tr$whiff[-vi]),
  nrounds = 2000,
  watchlist = list(v = xgb.DMatrix(as.matrix(tr[vi, NOEXP, with = FALSE]),
                                   label = tr$whiff[vi])),
  early_stopping_rounds = 40, verbose = 0)
say("  %d rounds (%.1f min)\n", m$best_iteration,
    as.numeric(difftime(Sys.time(), t0, units = "mins")))

te[, p_noexp := predict(m, xgb.DMatrix(as.matrix(te[, NOEXP, with = FALSE])))]

say("\n==== holdout comparison ====\n")
# Hold the discrimination figures in variables rather than computing them inside say()
auc_noexp <- auc(te$whiff, te$p_noexp)
say("  no exposure : AUC %.4f | logloss %.5f | mean pred %.4f\n",
    auc_noexp, logloss(te$whiff, te$p_noexp), mean(te$p_noexp))

# The with-exposure predictions are the ones Stage 2 already stored, so this compares the
# two models on exactly the same rows rather than refitting the one I already trust
tp <- as.data.table(arrow::read_parquet(file.path(MODELS, "test_predictions_2026.parquet")))
te <- merge(te[, .(game_pk, at_bat_number, pitch_number, whiff, tto, p_noexp)],
            tp[, .(game_pk, at_bat_number, pitch_number, p_full)],
            by = c("game_pk","at_bat_number","pitch_number"))
auc_withexp <- auc(te$whiff, te$p_full)
say("  with exposure: AUC %.4f | logloss %.5f | mean pred %.4f\n",
    auc_withexp, logloss(te$whiff, te$p_full), mean(te$p_full))
say("  2026 actual whiff rate: %.4f\n", mean(te$whiff))

say("\n==== bias by exposure, both models, SAME tto definition ====\n")
ab <- te[, .(swings = .N,
             actual = round(mean(whiff), 4),
             pred_noexp = round(mean(p_noexp), 4),
             pred_withexp = round(mean(p_full), 4),
             bias_noexp = round(mean(p_noexp) - mean(whiff), 4),
             bias_withexp = round(mean(p_full) - mean(whiff), 4)), by = tto][order(tto)]

# The two AUCs are constant down the table rather than per-row, which is the point of
# carrying them here: the claim this ablation supports is that the exposure terms buy
# calibration and not discrimination, so the bias columns and the discrimination they
# leave untouched belong in the same artifact. Without them a reader has the first half
# of the argument and has to take the second half on trust
ab[, `:=`(auc_noexp = round(auc_noexp, 4), auc_withexp = round(auc_withexp, 4))]
print(ab); flush(stdout())

rng <- function(x) round(max(x) - min(x), 4)
sub <- ab[swings >= 500] # tto=5 is a handful of swings and would dominate a range
say("\n  gradient across exposure levels with >=500 swings (tto %s):\n",
    paste(range(sub$tto), collapse = "-"))
say("    without exposure features : %+.4f to %+.4f  (range %.4f)\n",
    min(sub$bias_noexp), max(sub$bias_noexp), rng(sub$bias_noexp))
say("    with exposure features    : %+.4f to %+.4f  (range %.4f)\n",
    min(sub$bias_withexp), max(sub$bias_withexp), rng(sub$bias_withexp))

# The level is a separate problem from the gradient, and this is the evidence: the
# no-exposure model carries essentially the same constant over-prediction, so the exposure
# features did not cause it and removing them would not fix it
say("\n  level bias: without exposure %+.4f | with exposure %+.4f\n",
    mean(te$p_noexp) - mean(te$whiff), mean(te$p_full) - mean(te$whiff))

fwrite(ab, file.path(TABS, "T30_exposure_ablation.csv"))
say("\nPart D complete: T30  (%.1f min)\n",
    as.numeric(difftime(Sys.time(), t0, units = "mins")))


# #############################################################################
# PART E - DOES THE BORROWING EARN ITS PLACE?
# #############################################################################

set.seed(606)
t0 <- Sys.time()
say("\n\n#### PART E: does the borrowing earn its place? ####\n\n")

ms <- as.data.table(arrow::read_parquet(file.path(MODELS, "matchup_scores_2026.parquet")))
msh <- as.data.table(arrow::read_parquet(file.path(MODELS, "matchup_scores_shuffled_2026.parquet")))

wcor <- function(x, y, w) { mx <- weighted.mean(x, w); my <- weighted.mean(y, w)
  sum(w*(x-mx)*(y-my)) / sqrt(sum(w*(x-mx)^2) * sum(w*(y-my)^2)) }
wrmse <- function(x, y, w) sqrt(weighted.mean((x - y)^2, w))

# Re-blend the stored components at an arbitrary shrinkage constant. `stem` selects which
# score gets re-blended: the unweighted pool, which is the version the results report, or
# the propensity-weighted one

blend <- function(d, K, stem = "xWhiff_unw") {
  own <- d[[paste0(stem, "_own")]]
  brw <- d[[paste0(stem, "_borrow")]]
  bor <- fifelse(is.na(brw), own, brw)
  w <- fifelse(is.na(brw), 1, d$n_own / (d$n_own + K))
  w * own + (1 - w) * bor
}
STEMS <- c(unweighted = "xWhiff_unw", `propensity-weighted` = "xWhiff")

# ---- 1. coverage ------------------------------------------------------------
say("==== 1. coverage ====\n")
say("  matchups scored                 : %s\n", format(nrow(ms), big.mark=","))
say("  would have met the old n>=40 bar: %s\n", format(sum(ms$n_own >= 40), big.mark=","))
say("  newly scorable (10 <= n < 40)   : %s  (%.1f%% of all scored)\n",
    format(sum(ms$n_own < 40), big.mark=","), 100*mean(ms$n_own < 40))
say("  swings behind the new matchups  : %s\n",
    format(sum(ms[n_own < 40]$swings), big.mark=","))

# ---- 2. the shrinkage constant ---------------------------------------------
say("\n==== 2. sweeping K_BORROW (pair-level, weighted by swings) ====\n")
Ks <- c(0, 10, 25, 50, 100, 200, 400, 1e9)
sweep <- rbindlist(lapply(names(STEMS), function(nm)
  rbindlist(lapply(Ks, function(K) {
    p <- blend(ms, K, STEMS[[nm]])
    data.table(score = nm, K = K,
               wcor = round(wcor(p, ms$whiff_obs, ms$swings), 4),
               wRMSE = round(wrmse(p, ms$whiff_obs, ms$swings), 5))
  }))))
sweep[K == 0,   K := NA]
sweep[K > 1e8,  K := Inf]
print(sweep); flush(stdout())
say("  K = NA row is own-only (no borrowing); K = Inf is a pure family average.\n")
# Named distinctly from Part A0's best_k (the number of families) - two different
# quantities one capital letter apart is a trap waiting to be stepped in

# which.max indexes into Ks positionally, so the sweep has to be subset to one scoring
# convention first. Run over the stacked table it would return a position in 1:16 and
# silently index past the end of Ks for anything in the second block
for (nm in names(STEMS))
  say("  best correlation at K = %-4s on the %s score\n",
      format(Ks[which.max(sweep[score == nm]$wcor)]), nm)
best_K_borrow <- Ks[which.max(sweep[score == "unweighted"]$wcor)]
say("  the script runs at K_BORROW = %d\n", K_BORROW)

# ---- 3. thin pools vs thick pools ------------------------------------------
say("\n==== 3. does borrowing help where it should? ====\n")
ms[, own_band := cut(n_own, c(-1, 39, 119, 399, Inf),
                     labels = c("10-39 (new)","40-119","120-399","400+"))]

band <- ms[, .(matchups = .N, swings = sum(swings),
               median_wt = round(median(wt), 3),
               own_only = round(wrmse(xWhiff_unw_own, whiff_obs, swings), 5),
               blended = round(wrmse(xWhiff_unw, whiff_obs, swings), 5),
               own_only_wtd = round(wrmse(xWhiff_own, whiff_obs, swings), 5),
               blended_wtd = round(wrmse(xWhiff, whiff_obs, swings), 5)),
           by = own_band][order(own_band)]
band[, `:=`(improvement = round(own_only - blended, 5),
            improvement_wtd = round(own_only_wtd - blended_wtd, 5))]
print(band); flush(stdout())
say("  positive improvement = blending beats own-only (lower weighted RMSE).\n")
say("  Expect it to shrink toward zero as the own pool grows. If it does NOT, individual\n")
say("  pools are mostly noise and the per-pitcher framing is the thing to question.\n")

# ---- 4. the shuffled-label control -----------------------------------------
say("\n==== 4. real families vs shuffled labels ====\n")
cmpE <- merge(ms[,  .(batter, pitcher, swings, whiff_obs,
                      real_own = xWhiff_unw_own, real = xWhiff_unw,
                      real_own_w = xWhiff_own, real_w = xWhiff)],
              msh[, .(batter, pitcher, shuf = xWhiff_unw, shuf_w = xWhiff)],
              by = c("batter","pitcher"))
say("  matchups scored both ways: %s\n", format(nrow(cmpE), big.mark=","))
METH <- c("own only (no borrowing)", "borrow from SHUFFLED families",
          "borrow from REAL families")
resE <- rbindlist(lapply(names(STEMS), function(nm) {
  cols <- if (nm == "unweighted") c("real_own","shuf","real")
          else                    c("real_own_w","shuf_w","real_w")
  data.table(score = nm,
             method = METH,
             wcor = vapply(cols, function(v) wcor(cmpE[[v]], cmpE$whiff_obs, cmpE$swings), 0),
             wRMSE = vapply(cols, function(v) wrmse(cmpE[[v]], cmpE$whiff_obs, cmpE$swings), 0))
}))
resE[, `:=`(wcor = round(wcor, 4), wRMSE = round(wRMSE, 5))]
print(resE); flush(stdout())

# The verdict is read off the reported score, and stated separately for the other one so
# that a divergence between the two cannot pass unnoticed
for (nm in names(STEMS)) {
  rr <- resE[score == nm]
  say("  VERDICT (%s score): %s\n", nm,
      if (rr[method == "borrow from REAL families"]$wRMSE <
          rr[method == "borrow from SHUFFLED families"]$wRMSE)
        "real families beat shuffled -- the clustering carries information"
      else
        "real families do NOT beat shuffled -- the gain is variance reduction, not similarity")
}

# And specifically where it should matter most: the thin pools, which lean hardest on
# whoever they borrow from
thinE <- cmpE[ms[, .(batter, pitcher, n_own)], on = c("batter","pitcher"), nomatch = 0][n_own < 40]
if (nrow(thinE) > 30) {
  say("\n  restricted to the thin pools that depend on borrowing (%s matchups):\n",
      format(nrow(thinE), big.mark=","))
  say("    shuffled families : wRMSE %.5f\n", wrmse(thinE$shuf, thinE$whiff_obs, thinE$swings))
  say("    real families     : wRMSE %.5f\n", wrmse(thinE$real, thinE$whiff_obs, thinE$swings))
}

fwrite(sweep, file.path(TABS, "T36_borrow_shrinkage_sweep.csv"))
fwrite(band, file.path(TABS, "T37_borrow_by_pool_depth.csv"))
fwrite(resE, file.path(TABS, "T38_family_shuffle_control.csv"))
say("\nPart E complete: T36/T37/T38  (%.1f min)\n",
    as.numeric(difftime(Sys.time(), t0, units = "mins")))

say("\n==== STAGE 3 COMPLETE in %.1f min ====\n",
    as.numeric(difftime(Sys.time(), t_all, units = "mins")))

