# =============================================================================
# 07_app_export.R - score the full hitter x pitcher grid for the Shiny app
# =============================================================================
# **Run this file last (eighth)**

SETUP_LINES <- 731L
CODE <- "C:/Users/andre/Documents/Documents/Syracuse/SENIOR YEAR/Senior Thesis/code"

src <- readLines(file.path(CODE, "03_matchup.R"))
stopifnot(grepl("^\\s*\\}\\s*$", src[SETUP_LINES]))
if (!any(grepl("^score_matchups <- function", src[1:SETUP_LINES])))
  stop("03_matchup.R has been restructured: score_matchups is no longer defined within ",
       "the first ", SETUP_LINES, " lines. Re-find the cut point before trusting this.")
if (any(grepl("^t_sc <- system.time", src[1:SETUP_LINES])))
  stop("the cut point now includes the validated scoring pass; move it back.")

cat("\n#### APP EXPORT: scoring the full hitter x pitcher grid ####\n\n")
T_START <- Sys.time() # whole-script clock; t0 below times the scoring pass alone

OUT <- file.path(dirname(CODE), "output", "app_data")
dir.create(file.path(OUT, "cards"), recursive = TRUE, showWarnings = FALSE)

REAGG <- nzchar(Sys.getenv("APP_REAGGREGATE"))
RESUME <- file.path(OUT, "_resume_inputs.rds")
if (REAGG && !file.exists(RESUME))
  stop("APP_REAGGREGATE is set but there is no cache at ", RESUME,
       "\nRun the export once in full to create it.")

if (!REAGG) {
  cat("evaluating 03_matchup.R lines 1-", SETUP_LINES,
      " to rebuild the scoring environment\n", sep = "")
  t_setup <- system.time(
    eval(parse(text = paste(src[1:SETUP_LINES], collapse = "\n")), envir = globalenv())
  )
  cat(sprintf("\nenvironment ready in %.1f min\n", t_setup[["elapsed"]] / 60))
  stopifnot(exists("score_matchups"), exists("pools"), exists("te"), exists("bo26"))
} else {
  cat("RE-AGGREGATING from cached inputs -- setup and scoring both skipped\n")
}

# ---- who is in the universe -------------------------------------------------
if (REAGG) {
  cached <- readRDS(RESUME)
  list2env(cached, envir = globalenv())
  cat(sprintf("cache: %s pairs, %s met, %s batters, %s pitchers (written %s)\n",
              format(N_GRID, big.mark = ","), format(nrow(obs), big.mark = ","),
              format(nrow(bn), big.mark = ","), format(nrow(pn), big.mark = ","),
              format(CACHED_AT, "%Y-%m-%d %H:%M")))
  if (!dir.exists(CKPT))
    stop("the cached run's checkpoints are gone: ", CKPT,
         "\nRe-aggregation needs them. Rerun the export in full.")
  rm(cached)
}

if (!REAGG) {
MIN_B <- as.integer(Sys.getenv("APP_MIN_B", "150"))
MIN_P <- as.integer(Sys.getenv("APP_MIN_P", "150"))

bat_n <- te[, .(n_sw = .N), by = batter][n_sw >= MIN_B]
pit_n <- te[, .(n_sw = .N), by = pitcher][n_sw >= MIN_P]
cat(sprintf("\nbatters with >=%d swings : %s\npitchers with >=%d swings: %s\n",
            MIN_B, format(nrow(bat_n), big.mark = ","),
            MIN_P, format(nrow(pit_n), big.mark = ",")))

# The model frame does not necessarily carry p_throws, so it is recovered rather than assumed
# stand is always present, because it is half of the pool key
if (!"p_throws" %in% names(te)) {
  stopifnot("same_hand" %in% names(te))
  te[, p_throws := fifelse(same_hand == 1L, stand, fifelse(stand == "R", "L", "R"))]
  cat("  p_throws recovered from same_hand x stand\n")
}

# A batter's platoon side is not a property of the batter alone. Switch hitters bat
# opposite the pitcher's hand, so the side - and therefore which of the pitcher's two
# pools is the right one - depends on who is throwing. Taking a single modal stand per
# batter would quietly score every switch hitter from the wrong pool about half the time
bs <- te[, .(n = .N), by = .(batter, p_throws, stand)]
setorder(bs, batter, p_throws, -n)
bat_stand <- bs[, .SD[1], by = .(batter, p_throws)][, .(batter, p_throws, stand)]
pit_hand <- te[, .(p_throws = p_throws[1]), by = pitcher]
cat(sprintf("  switch hitters (a different stand by pitcher hand): %d\n",
            bat_stand[, uniqueN(stand), by = batter][V1 > 1, .N]))

# Names come from the Savant leaderboards, the same source and the same fallback
nm <- rbind(
  unique(as.data.table(arrow::read_parquet(file.path(LB, "bat_tracking_leaderboard.parquet")))[
    player_type == "batter", .(id, name)], by = "id"),
  unique(as.data.table(arrow::read_parquet(file.path(LB, "swing_timing_pitcher_x_pitchtype.parquet")))[
    , .(id, name)], by = "id"))
nm   <- unique(nm, by = "id")
nmap <- setNames(nm$name, as.character(nm$id))
# pname itself is defined once, after the re-aggregation branch closes, so that both
# modes get the same function; only nmap is built here, and it is cached

grid <- CJ(batter = bat_n$batter, pitcher = pit_n$pitcher)
grid <- merge(grid, pit_hand, by = "pitcher")
grid <- merge(grid, bat_stand, by = c("batter", "p_throws"))

# Drop pairs the pitcher has no pool for on that side before scoring rather than letting
# score_matchups return NULL for them: it saves the work, and the printed grid size is
# then the number actually attempted
have_pool <- names(pools)
grid <- grid[paste(pitcher, stand, sep = "_") %in% have_pool]

# profile rates for the log5 baseline, which the app shows beside the matchup score
prof_b <- unique(te[, .(batter,  b_whiff)], by = "batter")
prof_p <- unique(te[, .(pitcher, p_whiff)], by = "pitcher")
grid <- merge(grid, prof_b, by = "batter")
grid <- merge(grid, prof_p, by = "pitcher")
grid <- grid[!is.na(b_whiff) & !is.na(p_whiff)]

setcolorder(grid, c("batter", "pitcher", "stand", "p_throws", "b_whiff", "p_whiff"))
LIMIT <- as.integer(Sys.getenv("APP_LIMIT", "0"))
if (LIMIT > 0) {
  set.seed(7); grid <- grid[sample(.N, min(LIMIT, .N))]
  cat(sprintf("\nSMOKE TEST: %s pairs\n", format(nrow(grid), big.mark = ",")))
}
cat(sprintf("\ngrid to score: %s pairs (%s batters x %s pitchers, pool-feasible)\n",
            format(nrow(grid), big.mark = ","),
            format(uniqueN(grid$batter), big.mark = ","),
            format(uniqueN(grid$pitcher), big.mark = ",")))

# ---- the observed outcome, where the pair did meet --------------------------
obs <- te[, .(swings_obs = .N, whiff_obs = mean(whiff)), by = .(batter, pitcher)]

# ---- how much history each profile rests on ---------------------------------
hist_cols <- c("b_n", "b_n_trk", "p_n", "p_n_trk")
HAVE_HIST <- all(hist_cols %in% names(te))
if (HAVE_HIST) {
  bn <- te[, .(b_n = max(b_n), b_n_trk = max(b_n_trk)), by = batter]
  pn <- te[, .(p_n = max(p_n), p_n_trk = max(p_n_trk)), by = pitcher]
  cat(sprintf("  prior history: hitters with 0 tracked swings %s of %s | pitchers %s of %s\n",
              format(bn[b_n_trk == 0, .N], big.mark = ","), format(nrow(bn), big.mark = ","),
              format(pn[p_n_trk == 0, .N], big.mark = ","), format(nrow(pn), big.mark = ",")))
} else {
  warning("b_n / p_n absent from the model frame -- the app cannot show profile depth.")
  bn <- data.table(batter  = unique(te$batter),  b_n = NA_integer_, b_n_trk = NA_integer_)
  pn <- data.table(pitcher = unique(te$pitcher), p_n = NA_integer_, p_n_trk = NA_integer_)
}
cat(sprintf("  pairs that met at all: %s | at the MIN_HH=%d floor the app shows: %s\n",
            format(nrow(obs), big.mark = ","), MIN_HH,
            format(obs[swings_obs >= MIN_HH, .N], big.mark = ",")))

# ---- score in chunks --------------------------------------------------------
CHUNK <- as.integer(Sys.getenv("APP_CHUNK", "150"))
chunks <- split(seq_len(nrow(grid)), ceiling(seq_len(nrow(grid)) / CHUNK))
cat(sprintf("scoring in %s chunks of %d\n", format(length(chunks), big.mark = ","), CHUNK))

CKPT <- file.path(OUT, sprintf("_chunks_%d_%d_%d", MIN_B, MIN_P, nrow(grid)))
dir.create(CKPT, recursive = TRUE, showWarnings = FALSE)

saveRDS(list(obs = obs, bn = bn, pn = pn, nmap = nmap,
             lg5 = mean(te$whiff), HAVE_HIST = HAVE_HIST,
             MIN_B = MIN_B, MIN_P = MIN_P, MIN_HH = MIN_HH,
             CKPT = CKPT, N_GRID = nrow(grid),
             TABS = TABS, LB = LB, CACHED_AT = Sys.time()),
        RESUME)
cat(sprintf("cached re-aggregation inputs (%.1f MB) -- rerun with APP_REAGGREGATE=1 to\n",
            file.info(RESUME)$size / 1024^2))
cat("  rewrite the outputs from these chunks without setup or scoring\n")
have <- length(list.files(CKPT, pattern = "\\.rds$"))
if (have) cat(sprintf("  resuming: %s chunks already done\n", format(have, big.mark = ",")))

if (nzchar(Sys.getenv("APP_NO_SCORE")) && have < length(chunks))
  stop(sprintf(paste0("APP_NO_SCORE is set but only %s of %s chunks are present in %s.\n",
                      "Refusing to start a scoring pass. Check that the grid still has %s ",
                      "pairs and that the checkpoints were restored."),
               format(have, big.mark = ","), format(length(chunks), big.mark = ","),
               basename(CKPT), format(nrow(grid), big.mark = ",")))
cat("\n")

t0 <- Sys.time(); done <- 0L

for (ci in seq_along(chunks)) {
  ck <- file.path(CKPT, sprintf("%06d.rds", ci))
  if (file.exists(ck)) next
  rows <- chunks[[ci]]
  pr <- grid[rows]
  res <- try(score_matchups(pr, n_samp = 1000, keep_detail = TRUE), silent = TRUE)
  if (inherits(res, "try-error") || is.null(res)) {
    saveRDS(list(pairs = NULL, cards = NULL), ck)
    rm(res); next
  }

  det <- attr(res, "detail")[src == "own"]
  cd  <- det[, .(pitches  = .N,
                 velo = mean(release_speed),
                 xWhiff = mean(xwhiff),
                 xContact = sum(xinplay * xcon) / sum(xinplay),
                 xDamage = mean(xdamage)), by = .(pair, pitch_type)]
  cd[, usage := pitches / sum(pitches), by = pair]
  pr[, pair := .I]
  cd <- merge(cd, pr[, .(pair, batter, pitcher, stand)], by = "pair")

  saveRDS(list(
    cards = cd[, .(batter, pitcher, stand, pitch_type, pitches,
                   velo = round(velo, 1), usage = round(usage, 4),
                   xWhiff = round(xWhiff, 4), xContact = round(xContact, 4),
                   xDamage = round(xDamage, 4))],
    pairs = as.data.table(res)[, .(batter, pitcher, stand, b_whiff, p_whiff,
                                   n_own, n_borrow, wt, pitches_scored,
                                   xWhiff = xWhiff_unw, xContact = xContact_unw,
                                   xDamage = xDamage_unw)]), ck)
  done <- done + nrow(pr)
  rm(res, det, cd); if (ci %% 20 == 0) invisible(gc())

  if (ci %% 25 == 0 || ci == length(chunks)) {
    el  <- as.numeric(difftime(Sys.time(), t0, units = "mins"))
    eta <- el / done * (nrow(grid) - done)
    cat(sprintf("  chunk %5d/%d | %s pairs | %.1f min elapsed | ETA %.0f min\n",
                ci, length(chunks), format(done, big.mark = ","), el, eta))
    flush(stdout())
  }
}
}  # end if (!REAGG) - setup, universe and scoring are all skipped on re-aggregation

# Defined for both modes: re-aggregation restores nmap from the cache but not the closure
pname <- function(id) { v <- unname(nmap[as.character(id)]); fifelse(is.na(v), as.character(id), v) }

# Read the checkpoints back rather than holding every chunk in memory for the whole run
cf <- sort(list.files(CKPT, pattern = "\\.rds$", full.names = TRUE))
cat(sprintf("\ncollecting %s chunk files...\n", format(length(cf), big.mark = ",")))
acc <- lapply(cf, readRDS)
pairs <- rbindlist(lapply(acc, `[[`, "pairs"))
cards <- rbindlist(lapply(acc, `[[`, "cards"))
rm(acc); invisible(gc())
if (!nrow(pairs)) stop("no chunk produced a scored pair -- nothing to export.")
cat(sprintf("scored %s pairs, %s card rows\n",
            format(nrow(pairs), big.mark = ","), format(nrow(cards), big.mark = ",")))

# ---- the log5 baseline, on the same league rate Stage 3 uses ----------------
if (!REAGG) lg5 <- mean(te$whiff) # on re-aggregation it comes from the cache
lo5 <- function(p) log(pmin(pmax(p, 1e-6), 1-1e-6) / (1 - pmin(pmax(p, 1e-6), 1-1e-6)))
pairs[, base_log5 := plogis(lo5(b_whiff) + lo5(p_whiff) - lo5(lg5))]

pairs <- merge(pairs, obs, by = c("batter", "pitcher"), all.x = TRUE)
pairs <- merge(pairs, bn, by = "batter",  all.x = TRUE)
pairs <- merge(pairs, pn, by = "pitcher", all.x = TRUE)
pairs[, `:=`(batter_name = pname(batter), pitcher_name = pname(pitcher))]

# The own-pool share is what tells a reader how much of a card is this pitcher and how
# much is borrowed from his cluster-mates. The app shows it, because a card built on 30
# of a pitcher's own pitches is not the same object as one built on 600
pairs[, own_share := round(wt, 3)]

out <- pairs[, .(batter, pitcher, batter_name, pitcher_name, stand,
                 xWhiff = round(xWhiff, 4), xContact = round(xContact, 4),
                 xDamage = round(xDamage, 4),
                 base_log5 = round(base_log5, 4),
                 b_whiff = round(b_whiff, 4), p_whiff = round(p_whiff, 4),
                 n_own, n_borrow, own_share,
                 b_n, b_n_trk, p_n, p_n_trk,
                 swings_obs = fifelse(is.na(swings_obs), 0L, swings_obs),
                 whiff_obs = round(whiff_obs, 4))]
setorder(out, batter_name, pitcher_name)
fwrite(out, file.path(OUT, "pairs.csv"))
cat(sprintf("wrote pairs.csv (%s rows, the Shiny app reads this whole)\n",
            format(nrow(out), big.mark = ",")))

dir.create(file.path(OUT, "pairs"), showWarnings = FALSE)
shard_cols <- c("batter","batter_name","stand","xWhiff","xContact","xDamage","base_log5",
                "b_whiff","p_whiff","n_own","n_borrow","own_share",
                "b_n","b_n_trk","p_n","p_n_trk","swings_obs","whiff_obs")
setorder(out, pitcher, batter_name)
for (pid in out[, unique(pitcher)])
  fwrite(out[pitcher == pid, ..shard_cols],
         file.path(OUT, "pairs", paste0(pid, ".csv")))

bl <- unique(out[, .(id = batter, name = batter_name, b_whiff, n = b_n, k = b_n_trk)], by = "id")
pl <- unique(out[, .(id = pitcher, name = pitcher_name, p_whiff, n = p_n, k = p_n_trk)], by = "id")
setorder(bl, name); setorder(pl, name)
jq  <- function(x) paste0('"', gsub('"', '\\\\"', x), '"')
ji  <- function(x) { v <- as.character(as.integer(x)); v[is.na(x)] <- "null"; v }
writeLines(c(
  '{"batters":[',
  paste0(sprintf('{"id":%d,"name":%s,"r":%.4f,"n":%s,"k":%s}',
                 bl$id, jq(bl$name), bl$b_whiff, ji(bl$n), ji(bl$k)),
         collapse = ",\n"),
  '],"pitchers":[',
  paste0(sprintf('{"id":%d,"name":%s,"r":%.4f,"n":%s,"k":%s}',
                 pl$id, jq(pl$name), pl$p_whiff, ji(pl$n), ji(pl$k)),
         collapse = ",\n"),
  ']}'), file.path(OUT, "players.json"))
cat(sprintf("wrote players.json (%d hitters, %d pitchers) and %d pair shards\n",
            nrow(bl), nrow(pl), uniqueN(out$pitcher)))

# Arsenal shape is a property of the pitcher and the platoon side, not of the hitter, so
# it is stored once rather than repeated on every card row
ars <- cards[, .(pitches = as.integer(median(pitches)), velo = round(mean(velo), 1),
                 usage = round(mean(usage), 4)),
             by = .(pitcher, stand, pitch_type)]
setorder(ars, pitcher, stand, -usage)
fwrite(ars, file.path(OUT, "arsenals.csv"))
cat(sprintf("wrote arsenals.csv (%s rows)\n", format(nrow(ars), big.mark = ",")))

# ---- card shards, one file per pitcher --------------------------------------
card_cols <- c("batter","stand","pitch_type","pitches","velo","usage",
               "xWhiff","xContact","xDamage")
setorder(cards, pitcher, batter)
cpids <- cards[, unique(pitcher)]
for (pid in cpids)
  fwrite(cards[pitcher == pid, ..card_cols],
         file.path(OUT, "cards", paste0(pid, ".csv")))
cat(sprintf("wrote %s pitcher card shards\n", format(length(cpids), big.mark = ",")))

# ---- the constants the app has to quote -------------------------------------
v24 <- fread(file.path(TABS, "T24_matchup_validation.csv"))
f42 <- fread(file.path(TABS, "T42_noise_floor.csv"))
v47 <- fread(file.path(TABS, "T47_damage_validation.csv"))
f48 <- fread(file.path(TABS, "T48_damage_noise_floor.csv"))

rm_w <- v24[grepl("unweighted pool", method)]$pair_wRMSE
nf_w <- as.numeric(f42[quantity == "floor_rmse"]$value)
rm_d <- v47[grepl("unweighted pool", method)]$pair_wRMSE
nf_d <- f48[outcome == "damage"]$floor_rmse
stopifnot(length(rm_w) == 1, length(rm_d) == 1, rm_w > nf_w, rm_d > nf_d)

band_w <- sqrt(rm_w^2 - nf_w^2)
band_d <- sqrt(rm_d^2 - nf_d^2)
cat(sprintf("\nuncertainty bands  whiff +/-%.4f  damage +/-%.4f  (1 SD against the true rate)\n",
            band_w, band_d))

THIN_TRK <- as.integer(Sys.getenv("APP_THIN", "150"))
if (HAVE_HIST)
  cat(sprintf("thin profiles (<%d tracked prior swings): %s of %s hitters, %s of %s pitchers\n",
              THIN_TRK,
              format(bl[k < THIN_TRK, .N], big.mark = ","), format(nrow(bl), big.mark = ","),
              format(pl[k < THIN_TRK, .N], big.mark = ","), format(nrow(pl), big.mark = ",")))

writeLines(sprintf(paste0(
  '{\n  "season": 2026,\n  "league_whiff": %.4f,\n',
  '  "band_whiff": %.4f,\n  "band_damage": %.4f,\n',
  '  "wrmse_whiff": %.5f,\n  "noise_floor_whiff": %.5f,\n',
  '  "wrmse_damage": %.5f,\n  "noise_floor_damage": %.5f,\n',
  '  "pair_wcor_matchup": %.4f,\n  "pair_wcor_log5": %.4f,\n',
  '  "damage_signal_share": %.4f,\n  "damage_ceiling": %.4f,\n',
  '  "min_obs_swings": %d,\n  "thin_tracked_swings": %d,\n',
  '  "n_pairs": %d,\n  "n_batters": %d,\n  "n_pitchers": %d,\n  "n_observed": %d\n}'),
  lg5, band_w, band_d, rm_w, nf_w, rm_d, nf_d,
  v24[grepl("unweighted pool", method)]$pair_wcor,
  v24[grepl("log5", method)]$pair_wcor,
  f48[outcome == "damage"]$signal_share,
  f48[outcome == "damage"]$ceiling_correlation,
  MIN_HH, THIN_TRK,
  nrow(out), uniqueN(out$batter), uniqueN(out$pitcher),
  sum(out$swings_obs >= MIN_HH)),
  file.path(OUT, "meta.json"))

meta_dt <- data.table(
  k = c("season","league_whiff","band_whiff","band_damage","wrmse_whiff",
          "noise_floor_whiff","wrmse_damage","noise_floor_damage","pair_wcor_matchup",
          "pair_wcor_log5","damage_signal_share","damage_ceiling","min_obs_swings",
          "thin_tracked_swings","n_pairs","n_batters","n_pitchers","n_observed"),
  value = c(2026, lg5, band_w, band_d, rm_w, nf_w, rm_d, nf_d,
            v24[grepl("unweighted pool", method)]$pair_wcor,
            v24[grepl("log5", method)]$pair_wcor,
            f48[outcome == "damage"]$signal_share,
            f48[outcome == "damage"]$ceiling_correlation, MIN_HH, THIN_TRK,
            nrow(out), uniqueN(out$batter), uniqueN(out$pitcher),
            sum(out$swings_obs >= MIN_HH)))
setnames(meta_dt, "k", "key")
fwrite(meta_dt, file.path(OUT, "meta.csv"))
cat("wrote meta.json and meta.csv\n")

if (nzchar(Sys.getenv("APP_DROP_CHUNKS"))) {
  unlink(CKPT, recursive = TRUE)
  cat("checkpoints deleted (APP_DROP_CHUNKS set)\n")
} else {
  ck_mb <- sum(file.info(list.files(CKPT, full.names = TRUE))$size, na.rm = TRUE) / 1024^2
  cat(sprintf("checkpoints kept: %s files, %.1f MB in %s\n",
              format(length(list.files(CKPT)), big.mark = ","), ck_mb, basename(CKPT)))
  cat("  a rerun with the same thresholds resumes from these and skips scoring entirely.\n")
}

sz <- sum(file.info(list.files(OUT, recursive = TRUE, full.names = TRUE))$size)
cat(sprintf("\ntotal app_data size: %.1f MB\n", sz / 1024^2))
cat(sprintf("\n#### APP EXPORT COMPLETE in %.1f min ####\n",
            as.numeric(difftime(Sys.time(), T_START, units = "mins"))))

