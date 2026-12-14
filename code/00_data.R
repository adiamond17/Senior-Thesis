# =================================================================================
# 00_data.R - foundation: configuration, acquisition, preparation, descriptives
# =================================================================================
# **Run this file first**

suppressPackageStartupMessages({
  library(data.table); library(arrow); library(digest)
})

# =============================================================================
# 1. PATHS, SEASONS, VOCABULARY
# =============================================================================

PROJ <- "C:/Users/andre/Documents/Documents/Syracuse/SENIOR YEAR/Senior Thesis"
DATA <- file.path(PROJ, "data")
RAW <- file.path(DATA, "raw")
CACHE <- file.path(DATA, "cache")
SC <- file.path(RAW, "statcast")
LB <- file.path(RAW, "leaderboards")
for (p in c(DATA, RAW, CACHE, SC, LB)) dir.create(p, showWarnings = FALSE, recursive = TRUE)

# Output locations, used by every downstream stage
MODELS <- file.path(PROJ, "output", "models")
TABS <- file.path(PROJ, "output", "summary_stats")
FIGS <- file.path(PROJ, "output", "figures")
for (p in c(MODELS, TABS, FIGS)) dir.create(p, showWarnings = FALSE, recursive = TRUE)

# Bat tracking turns on at the 2023 All-Star break (verified: 2023-05-15 = 0%, 2023-08-15 = 96%)
BT_START <- as.Date("2023-07-01")

# Window ends are the actual last regular-season date of each year, PINNED. 2026 used to
# end at Sys.Date(), which made the configuration drift every day it was read and the
# pull irreproducible; the regular season closed 2026-09-27 (verified against the data).
SEASONS <- list(
  "2023" = c("2023-07-01", "2023-10-01"),
  "2024" = c("2024-03-20", "2024-09-30"),
  "2025" = c("2025-03-27", "2025-09-28"),
  "2026" = c("2026-03-25", "2026-09-27")
)

# Statcast event vocab
SWING_DESC <- c("hit_into_play","foul","swinging_strike","swinging_strike_blocked",
                "foul_tip","foul_bunt","missed_bunt","bunt_foul_tip")
BUNT_DESC <- c("foul_bunt","missed_bunt","bunt_foul_tip")
WHIFF_DESC <- c("swinging_strike","swinging_strike_blocked")

# The eight bat-tracking fields that exist at pitch level (verified 2023-2026)
BT_COLS <- c("bat_speed","swing_length","attack_angle","attack_direction","swing_path_tilt",
             "miss_distance","intercept_ball_minus_batter_pos_x_inches",
             "intercept_ball_minus_batter_pos_y_inches")

# Columns that must stay character; everything else is coerced numeric so the
# parquet schema is stable across chunks (fread otherwise types all-NA cols as logical)
CHR_COLS <- c("pitch_type","game_date","player_name","events","description","des","game_type",
              "stand","p_throws","home_team","away_team","type","bb_type","inning_topbot",
              "sv_id","pitch_name","if_fielding_alignment","of_fielding_alignment",
              "spin_dir","umpire","tfs_deprecated","tfs_zulu_deprecated")

# =============================================================================
# 2. PITCH CLASSIFICATION AND SMALL HELPERS
# =============================================================================

# Pitch-class map
FASTBALL_PT <- c("FF","SI","FC","FA")
BREAKING_PT <- c("SL","ST","CU","KC","SV","CS")
OFFSPEED_PT <- c("CH","FS","FO")

pclass_of <- function(pitch_type) {
  data.table::fifelse(pitch_type %in% FASTBALL_PT, "FB",
    data.table::fifelse(pitch_type %in% BREAKING_PT, "BR",
      data.table::fifelse(pitch_type %in% OFFSPEED_PT, "OS", NA_character_)))
}

add_flags <- function(dt) {
  dt[, is_swing := description %in% SWING_DESC]
  dt[, is_bunt := description %in% BUNT_DESC]
  dt[, is_whiff := description %in% WHIFF_DESC]
  dt[, has_bt := !is.na(bat_speed)]
  dt[]
}

# Empirical-Bayes shrinkage toward a league mean. n MUST be the count of non-missing
# values, not nrow: pairing sum(x, na.rm = TRUE) with .N pulls a player's estimate toward
# ZERO rather than toward the league mean whenever anything is missing. Currently inert
# (01 keeps only fully-tracked swings) but latent the moment that filter is relaxed
shrink_mean <- function(x, league, k) {
  ok <- !is.na(x)
  (sum(x[ok]) + k * league) / (sum(ok) + k)
}

# Times through the order. Two measures, both known before the pitch is thrown, so
# neither leaks: the nth plate appearance this batter has taken against this pitcher in
# this game, and how many pitches he has already seen from him in it

# Derived from all pitches, not just swings. A plate appearance in which the hitter never
# offered would otherwise be invisible and every later PA would be numbered too low
#
# Why this exists: the audit found the whiff models predicted an almost constant 0.240 at
# every exposure while the actual rate falls 0.2399 -> 0.1942 from the first time through
# to the fourth. The ablation in 03 confirms the features flatten that gradient (range
# 0.0433 -> 0.0197) without touching the separate, roughly constant level bias
#
# `tto` is left RAW and uncapped: the boosted models split where the data supports it, so
# no ceiling has to be chosen or defended for them
#
# `tto_cap` exists only for the hierarchical model, which needs every factor level to be
# estimable. The observed maximum is 5, but a fifth time through occurs 14 times in four
# seasons -- 19 swings, 2 whiffs, 11 batters -- far too thin to carry its own coefficient.
# The rule is therefore "pool the tail at the last level that can be estimated," which
# lands on 4+ (3,649 swings, 710 whiffs, 420 batters), rather than a round number
TTO_CAP <- 4L

add_tto <- function(dt) {
  pa <- unique(dt[, .(game_pk, batter, pitcher, at_bat_number)])
  data.table::setorder(pa, game_pk, batter, pitcher, at_bat_number)
  pa[, tto := seq_len(.N), by = .(game_pk, batter, pitcher)]
  dt <- merge(dt, pa, by = c("game_pk","batter","pitcher","at_bat_number"), all.x = TRUE)
  data.table::setorder(dt, game_pk, batter, pitcher, at_bat_number, pitch_number)
  dt[, prior_pitches_game := seq_len(.N) - 1L, by = .(game_pk, batter, pitcher)]
  dt[, tto_cap := pmin(tto, TTO_CAP)]
  dt[]
}

# =============================================================================
# 3. NETWORK HELPERS AND VALIDATION ASSERTIONS
# =============================================================================

statcast_url <- function(d1, d2, season) {
  paste0("https://baseballsavant.mlb.com/statcast_search/csv?all=true",
         "&hfPT=&hfAB=&hfGT=R%7C&hfPR=&hfZ=&hfStadium=&hfBBL=&hfNewZones=&hfPull=&hfC=",
         "&hfSea=", season, "%7C&hfSit=&player_type=pitcher&hfOuts=&hfOpponent=",
         "&pitcher_throws=&batter_stands=&hfSA=&game_date_gt=", d1, "&game_date_lt=", d2,
         "&hfMo=&hfTeam=&home_road=&hfRO=&position=&hfInfield=&hfOutfield=&hfInn=",
         "&hfBBT=&hfFlag=&metric_1=&group_by=name&min_pitches=0&min_results=0",
         "&min_pas=0&sort_col=pitches&player_event_sort=api_p_release_speed",
         "&sort_order=desc&type=details")
}

fetch_csv <- function(url, tries = 4, pause = 4) {
  for (i in seq_len(tries)) {
    r <- tryCatch({
      tmp <- tempfile(fileext = ".csv")
      utils::download.file(url, tmp, quiet = TRUE, mode = "wb")
      dt <- data.table::fread(tmp, showProgress = FALSE, na.strings = c("", "NA", "null"))
      unlink(tmp); dt
    }, error = function(e) NULL)
    if (!is.null(r)) return(r)
    Sys.sleep(pause * i)
  }
  NULL
}

# Force a stable schema so arrow can unify chunks into one dataset
harmonize <- function(dt) {
  for (cn in names(dt)) {
    if (cn %in% CHR_COLS) {
      if (!is.character(dt[[cn]])) set(dt, j = cn, value = as.character(dt[[cn]]))
    } else {
      if (!is.numeric(dt[[cn]])) suppressWarnings(set(dt, j = cn, value = as.numeric(dt[[cn]])))
    }
  }
  dt[]
}

# The CSV export is hard-capped at 10,001 rows (verified; `min` does not lift it)
ROW_CAP <- 10001L

# One leaderboard fetch. 02 and 03 each carried their own copy of this, identical but for
# a printf width; `w` restores that cosmetic difference without a second definition
get_lb <- function(base, ..., label = "", w = 44) {
  url <- paste0(base, "?", paste(c(...), collapse = "&"), "&csv=true")
  dt  <- fetch_csv(url)
  if (is.null(dt) || nrow(dt) == 0) {
    cat(sprintf("    %-*s EMPTY\n", w, label)); return(NULL)
  }
  # Savant prefixes the CSV header with a BOM and quotes some names
  setnames(dt, names(dt), sub("^\ufeff", "", gsub('"', '', names(dt))))
  flag <- if (nrow(dt) >= ROW_CAP) "  *** ROW CAP HIT -- CHUNK FURTHER ***" else ""
  cat(sprintf("    %-*s rows=%5d%s\n", w, label, nrow(dt), flag))
  Sys.sleep(1)
  dt
}

# Several Savant leaderboards silently ignore an unrecognized season parameter and return
# the same payload every time, so a year loop yields N identical copies mislabelled by
# season. Call this after any per-season pull: it fails loudly instead of quietly
assert_seasons_differ <- function(dt, season_col = "season", label = "") {
  if (is.null(dt) || !nrow(dt) || !season_col %in% names(dt)) return(invisible(FALSE))
  key <- setdiff(names(dt), c(season_col, "player_type", "group", "split_dim", "split_key",
                              "attack_zone", "pitch_hand", "contact_type", "pitch_type"))
  sig <- dt[, .(h = digest::digest(.SD[order(.SD[[1]])])), by = season_col, .SDcols = key]
  n_uniq <- uniqueN(sig$h)
  if (n_uniq < nrow(sig)) {
    stop(sprintf("[%s] season parameter IGNORED: %d seasons but only %d distinct payloads. %s",
                 label, nrow(sig), n_uniq,
                 "Check the season param name (year= vs season[]= vs seasonStart=/seasonEnd=)."),
         call. = FALSE)
  }
  cat(sprintf("    [check] %s: %d seasons, %d distinct payloads -- OK\n", label, nrow(sig), n_uniq))
  invisible(TRUE)
}

# A label column assigned inside data.table's j can be silently captured by a same-named
# column already in the table (e.g. swing-path has its own `side` = bat handedness, which
# hijacked player_type and wrote L/R instead of batter/pitcher). Assert the label took
assert_label <- function(dt, col, expected, label = "") {
  if (is.null(dt) || !nrow(dt) || !col %in% names(dt)) return(invisible(FALSE))
  got <- sort(unique(as.character(dt[[col]])))
  # subset, not setequal: a batter-only or pitcher-only table legitimately has one value
  if (!all(got %in% expected)) {
    stop(sprintf(paste0("[%s] column `%s` holds {%s} but expected {%s} -- a same-named column ",
                        "in the source data probably shadowed the loop variable inside `:=`."),
                 label, col, paste(got, collapse = ","), paste(expected, collapse = ",")),
         call. = FALSE)
  }
  invisible(TRUE)
}

# Write a leaderboard, running both assertions first
write_lb <- function(dt, name, w = 52) {
  if (is.null(dt) || !nrow(dt)) { cat("  !! nothing to write for", name, "\n\n"); return(invisible()) }
  assert_seasons_differ(dt, "season", name)
  assert_label(dt, "player_type", c("batter", "pitcher"), name)
  f <- file.path(LB, paste0(name, ".parquet"))
  arrow::write_parquet(dt, f, compression = "zstd")
  cat(sprintf("  -> %-*s %6d rows\n\n", w, basename(f), nrow(dt)))
}

# =============================================================================
# 4. ACQUISITION
# =============================================================================
# Nothing in this section runs on source(); see the dispatch block at the end

CHUNK_DAYS <- 4L   # ~15k rows/chunk, comfortably under Savant's per-request cap

# A chunk fetched while its own date range was still in the future/in progress is
# incomplete, and because the season end used to move with Sys.Date() its filename changed
# on the next run -- so the stale partial file was NOT skipped, it just sat in the cache
# beside the new one and the combine step double-counted the overlapping days.
# Rule: if a chunk's last covered day is on or after the day the file was written, it
# could not have held complete data. Drop it and refetch
prune_partial_chunks <- function(cdir) {
  f <- list.files(cdir, pattern = "^\\d{4}-\\d{2}-\\d{2}_\\d{4}-\\d{2}-\\d{2}\\.parquet$",
                  full.names = TRUE)
  if (!length(f)) return(invisible(0L))
  d2    <- as.Date(sub("^.*_(\\d{4}-\\d{2}-\\d{2})\\.parquet$", "\\1", basename(f)))
  wrote <- as.Date(file.info(f)$mtime)
  stale <- which(d2 >= wrote)
  if (length(stale)) {
    cat("  pruning", length(stale), "partial chunk(s):",
        paste(basename(f[stale]), collapse = ", "), "\n")
    file.remove(f[stale])
  }
  invisible(length(stale))
}

# One season of pitch-level Statcast. Resumable: each date chunk is cached as its own
# parquet and reruns skip what already exists
pull_season <- function(season) {
  rng   <- SEASONS[[season]]
  start <- as.Date(rng[1]); end <- as.Date(rng[2])
  cdir  <- file.path(CACHE, paste0("statcast_", season))
  dir.create(cdir, showWarnings = FALSE, recursive = TRUE)
  prune_partial_chunks(cdir)

  starts <- seq(start, end, by = paste(CHUNK_DAYS, "days"))
  cat("\n==== season", season, "|", length(starts), "chunks ====\n")

  for (i in seq_along(starts)) {
    d1 <- starts[i]; d2 <- min(d1 + CHUNK_DAYS - 1L, end)
    f  <- file.path(cdir, sprintf("%s_%s.parquet", d1, d2))
    if (file.exists(f)) next
    dt <- fetch_csv(statcast_url(d1, d2, season))
    if (is.null(dt)) { cat(sprintf("  %2d/%d %s..%s  FAILED\n", i, length(starts), d1, d2)); next }
    if (nrow(dt) == 0) {
      arrow::write_parquet(data.table(game_pk = numeric(0)), f); next
    }
    harmonize(dt)
    arrow::write_parquet(dt, f, compression = "zstd")
    cat(sprintf("  %2d/%d %s..%s  rows=%6d\n", i, length(starts), d1, d2, nrow(dt)))
    Sys.sleep(1)
  }

  files <- list.files(cdir, pattern = "\\.parquet$", full.names = TRUE)
  dt <- rbindlist(lapply(files, function(f) {
    x <- tryCatch(as.data.table(arrow::read_parquet(f)), error = function(e) NULL)
    if (is.null(x) || nrow(x) == 0 || !"pitch_type" %in% names(x)) NULL else x
  }), fill = TRUE)
  if (nrow(dt) == 0) return(invisible(NULL))
  harmonize(dt); add_flags(dt)
  dt[, season := as.integer(season)]

  # Belt and braces against any chunk-boundary overlap: the pitch key is unique
  n_before <- nrow(dt)
  dt <- unique(dt, by = c("game_pk", "at_bat_number", "pitch_number"))
  if (nrow(dt) < n_before)
    cat(sprintf("  de-duplicated %d overlapping pitch rows\n", n_before - nrow(dt)))

  out <- file.path(SC, paste0("season=", season))
  dir.create(out, showWarnings = FALSE, recursive = TRUE)
  arrow::write_parquet(dt, file.path(out, "part-0.parquet"), compression = "zstd")
  cat(sprintf("  -> wrote %s  (%d pitches, %d tracked swings)\n",
              out, nrow(dt), sum(dt$is_swing & dt$has_bt)))
  invisible(NULL)
}

pull_statcast <- function() {
  for (s in names(SEASONS)) pull_season(s)
  ds <- arrow::open_dataset(SC)
  cat("\n==== DATASET ====\n")
  cat("rows:", nrow(ds), " cols:", length(names(ds)), "\n")
  print(as.data.frame(
    ds %>% dplyr::group_by(season) %>%
      dplyr::summarise(pitches = dplyr::n(),
                       swings  = sum(is_swing, na.rm = TRUE),
                       tracked = sum(is_swing & has_bt, na.rm = TRUE)) %>%
      dplyr::collect()))
  cat("\non-disk size (MB):",
      round(sum(file.info(list.files(SC, recursive = TRUE, full.names = TRUE))$size)/1e6, 1), "\n")
}

## ---- leaderboards -----------------------------------------------------------
# The CSV export is hard-capped at 10,001 rows. Strategy: use split[] where the measured
# row count stays safely under the cap, and push the remaining dimension into a *filter*
# (attackZone / pitchHand / pitchType[]) when it would not. Measured 2026 counts that set
# this design:
#     batter  x pitch type                    5,445
#     pitcher x pitch type                    3,647
#     batter  x pitch type x pitch hand       9,667
#     batter  x pitch type, chase zone only   4,465
STB <- "https://baseballsavant.mlb.com/leaderboard/bat-tracking/swing-timing-miss-distance"
SPB <- "https://baseballsavant.mlb.com/leaderboard/bat-tracking/swing-path-attack-angle"
BTL <- "https://baseballsavant.mlb.com/leaderboard/bat-tracking"
SWT <- "https://baseballsavant.mlb.com/leaderboard/swing-take"
YEARS <- c(2023, 2024, 2025, 2026)
PT <- c("FF","SI","FC","CH","FS","FO","SC","CU","SL","ST","SV","KN")
SPLIT_PT <- "split[]=api_pitch_type_group03"
ZONES <- c("0" = "Heart", "1" = "ShadowIn", "1.1" = "ShadowOut", "2" = "Chase", "3" = "Waste")

pull_leaderboards <- function() {
  # 1. swing timing: player x season x pitch type, both sides of the matchup
  cat("[1] swing timing x pitch type (batter + pitcher)\n")
  for (ptype in c("batter", "pitcher")) {
    local({
      pt <- ptype
      out <- rbindlist(lapply(YEARS, function(y) {
        d <- get_lb(STB, paste0("type=", pt), paste0("season[]=", y), SPLIT_PT,
                    "min=1", "minSplit=1", label = sprintf("%s %d x pitch type", pt, y))
        if (is.null(d)) return(NULL)
        d[, `:=`(season = y, player_type = pt)][]
      }), fill = TRUE)
      write_lb(out, sprintf("swing_timing_%s_x_pitchtype", pt))
    })
  }

  # 2. batter x season x pitch type x attack zone (zone as filter)
  cat("[2] swing timing x pitch type x attack zone\n")
  out <- rbindlist(lapply(YEARS, function(y) {
    rbindlist(lapply(names(ZONES), function(z) {
      d <- get_lb(STB, "type=batter", paste0("season[]=", y), paste0("attackZone=", z),
                  SPLIT_PT, "min=1", "minSplit=1",
                  label = sprintf("batter %d %s x pitch type", y, ZONES[[z]]))
      if (is.null(d)) return(NULL)
      d[, `:=`(season = y, attack_zone = ZONES[[z]])][]
    }), fill = TRUE)
  }), fill = TRUE)
  write_lb(out, "swing_timing_batter_x_zone_x_pitchtype")

  # 3. batter x season x pitch type x pitcher hand (hand as filter)
  cat("[3] swing timing x pitch type x pitcher hand\n")
  out <- rbindlist(lapply(YEARS, function(y) {
    rbindlist(lapply(c("L", "R"), function(h) {
      d <- get_lb(STB, "type=batter", paste0("season[]=", y), paste0("pitchHand=", h),
                  SPLIT_PT, "min=1", "minSplit=1",
                  label = sprintf("batter %d vs %sHP x pitch type", y, h))
      if (is.null(d)) return(NULL)
      d[, `:=`(season = y, pitch_hand = h)][]
    }), fill = TRUE)
  }), fill = TRUE)
  write_lb(out, "swing_timing_batter_x_hand_x_pitchtype")

  # 4. batter x season x pitch type x contact type
  cat("[4] swing timing x pitch type x contact type\n")
  CT <- c("2" = "HitInPlay", "4" = "Foul", "9" = "Whiff")
  out <- rbindlist(lapply(YEARS, function(y) {
    rbindlist(lapply(names(CT), function(k) {
      d <- get_lb(STB, "type=batter", paste0("season[]=", y), paste0("contactType=", k),
                  SPLIT_PT, "min=1", "minSplit=1",
                  label = sprintf("batter %d %s x pitch type", y, CT[[k]]))
      if (is.null(d)) return(NULL)
      d[, `:=`(season = y, contact_type = CT[[k]])][]
    }), fill = TRUE)
  }), fill = TRUE)
  write_lb(out, "swing_timing_batter_x_contact_x_pitchtype")

  # 5. season-level swing timing (the clean validation target)
  cat("[5] swing timing, season level\n")
  out <- rbindlist(lapply(YEARS, function(y) {
    rbindlist(lapply(c("batter", "pitcher"), function(ptype) {
      d <- get_lb(STB, paste0("type=", ptype), paste0("season[]=", y), "min=1",
                  label = sprintf("%s %d season level", ptype, y))
      if (is.null(d)) return(NULL)
      d[, `:=`(season = y, player_type = ptype)][]
    }), fill = TRUE)
  }), fill = TRUE)
  write_lb(out, "swing_timing_season_level")

  # 6. swing path / attack angle (no split[] support -- filters only)
  cat("[6] swing path / attack angle\n")
  out <- rbindlist(lapply(YEARS, function(y) {
    rbindlist(lapply(c("batter", "pitcher"), function(ptype) {
      d <- get_lb(SPB, paste0("type=", ptype),
                  paste0("seasonStart=", y), paste0("seasonEnd=", y), "minSwings=1",
                  label = sprintf("swing path %s %d", ptype, y))
      if (is.null(d)) return(NULL)
      d[, `:=`(season = y, player_type = ptype)][]
    }), fill = TRUE)
  }), fill = TRUE)
  write_lb(out, "swing_path_attack_angle")

  cat("\n==== leaderboard files ====\n")
  fs <- list.files(LB, full.names = TRUE)
  print(data.frame(file = basename(fs), MB = round(file.info(fs)$size / 1e6, 2)))
}

# REGULAR SEASON ONLY:
pull_extras <- function() {
  # 1. main bat-tracking leaderboard: squared-up, blast, swords, run value
  cat("[1] bat-tracking leaderboard (squared_up / blast / swords / batter_run_value)\n")
  out <- rbindlist(lapply(YEARS, function(y) {
    rbindlist(lapply(c("batter","pitcher"), function(ptype) {
      d <- get_lb(BTL, paste0("type=", ptype),
                  paste0("seasonStart=", y), paste0("seasonEnd=", y), "minSwings=1",
                  label = sprintf("bat-tracking %s %d", ptype, y), w = 52)
      if (is.null(d)) return(NULL)
      d[, `:=`(season = y, player_type = ptype)][]
    }), fill = TRUE)
  }), fill = TRUE)
  write_lb(out, "bat_tracking_leaderboard", w = 54)

  # 2. bat-tracking sliced by attack zone and by pitcher hand
  cat("[2] bat-tracking x attack zone / pitcher hand\n")
  out <- rbindlist(lapply(YEARS, function(y) {
    rbindlist(lapply(names(ZONES), function(z) {
      d <- get_lb(BTL, "type=batter", paste0("seasonStart=", y), paste0("seasonEnd=", y),
                  paste0("attackZone=", z), "minSwings=1",
                  label = sprintf("bat-tracking batter %d %s", y, ZONES[[z]]), w = 52)
      if (is.null(d)) return(NULL)
      d[, `:=`(season = y, attack_zone = ZONES[[z]])][]
    }), fill = TRUE)
  }), fill = TRUE)
  write_lb(out, "bat_tracking_x_zone", w = 54)

  out <- rbindlist(lapply(YEARS, function(y) {
    rbindlist(lapply(c("L","R"), function(h) {
      d <- get_lb(BTL, "type=batter", paste0("seasonStart=", y), paste0("seasonEnd=", y),
                  paste0("pitchHand=", h), "minSwings=1",
                  label = sprintf("bat-tracking batter %d vs %sHP", y, h), w = 52)
      if (is.null(d)) return(NULL)
      d[, `:=`(season = y, pitch_hand = h)][]
    }), fill = TRUE)
  }), fill = TRUE)
  write_lb(out, "bat_tracking_x_hand", w = 54)

  # 3. swing/take run values by attack region
  cat("[3] swing-take run values (runs_heart / shadow / chase / waste)\n")
  out <- rbindlist(lapply(YEARS, function(y) {
    rbindlist(lapply(c("Batter","Pitcher"), function(g) {
      d <- get_lb(SWT, paste0("year=", y), paste0("group=", g), "min=1",
                  label = sprintf("swing-take %s %d", g, y), w = 52)
      if (is.null(d)) return(NULL)
      d[, `:=`(season = y, group = g)][]
    }), fill = TRUE)
  }), fill = TRUE)
  write_lb(out, "swing_take_run_values", w = 54)

  # 4. swing-timing: the remaining split[] dimensions, batter-level
  cat("[4] swing timing x remaining split dimensions (no pitch type -- stays small)\n")
  DIMS <- c(is_pre_strike_count_2 = "strikes2",
            is_pre_ball_count_3 = "balls3",
            pitchzone_height_code = "heightzone",
            is_starter_pitcher = "starter",
            api_game_date_month_text = "month",
            is_hit_into_play_hardhit = "hardhit",
            is_best_speed = "ev50",
            bat_side = "batside",
            timing_x_tiedupflail = "timingX",
            timing_y_earlylate = "timingY",
            timing_z_overunder = "timingZ")
  out <- rbindlist(lapply(names(DIMS), function(dim) {
    rbindlist(lapply(YEARS, function(y) {
      d <- get_lb(STB, "type=batter", paste0("season[]=", y), paste0("split[]=", dim),
                  "min=1", "minSplit=1", label = sprintf("batter %d x %s", y, DIMS[[dim]]), w = 52)
      if (is.null(d)) return(NULL)
      d[, `:=`(season = y, split_dim = DIMS[[dim]], split_key = dim)][]
    }), fill = TRUE)
  }), fill = TRUE)
  write_lb(out, "swing_timing_batter_x_extra_dims", w = 54)

  # 5. the three high-value dimensions crossed with pitch type
  # batter x pitch type x <binary dim> blows past 10,001 in a single season,
  # so pitch type moves into a pitchType[] filter and I loop it
  cat("[5] swing timing x pitch type x {2-strike, height zone, starter/reliever}\n")
  CROSS <- c(is_pre_strike_count_2 = "strikes2",
             pitchzone_height_code = "heightzone",
             is_starter_pitcher    = "starter")
  out <- rbindlist(lapply(names(CROSS), function(dim) {
    rbindlist(lapply(YEARS, function(y) {
      rbindlist(lapply(PT, function(pt) {
        d <- get_lb(STB, "type=batter", paste0("season[]=", y), paste0("pitchType[]=", pt),
                    paste0("split[]=", dim), "min=1", "minSplit=1",
                    label = sprintf("batter %d %s x %s", y, pt, CROSS[[dim]]), w = 52)
        if (is.null(d)) return(NULL)
        d[, `:=`(season = y, pitch_type = pt, split_dim = CROSS[[dim]], split_key = dim)][]
      }), fill = TRUE)
    }), fill = TRUE)
  }), fill = TRUE)
  write_lb(out, "swing_timing_batter_x_pitchtype_x_context", w = 54)

  cat("\n==== all leaderboard files ====\n")
  fs <- list.files(LB, full.names = TRUE)
  print(data.frame(file = basename(fs), MB = round(file.info(fs)$size / 1e6, 2)))
}

# =============================================================================
# 5. MODELLING FEATURES
# =============================================================================
# The leakage rule, the shrinkage estimator and the profile construction. Files 02, 03 and 04
# are all clients of this section; it used to be copied into each of them, which is how
# the pitch-class map drifted. 01 is deliberately NOT a client: its expected-intercept
# model uses a different predictor list (it includes release_pos_y and excludes zone) and
# answers a different question, so sharing a feature list would couple two stages that
# have no reason to move together

# Pitch characteristics the outcome models see. Everything here is a property of the
# pitch itself, knowable before the swing
OUTCOME_PITCH_FEAT <- c(
  "release_speed","effective_speed","release_extension","release_spin_rate",
  "spin_axis","release_pos_x","release_pos_z","pfx_x","pfx_z",
  "plate_x","plate_z","vx0","vy0","vz0","ax","ay","az","sz_top","sz_bot",
  "arm_angle","api_break_z_with_gravity","api_break_x_arm",
  "api_break_x_batter_in","zone")

# The four feature blocks, each answering one part of the research question.
# tto and prior_pitches_game sit in the baseline block with balls/strikes: all four are
# situation, known in advance and supplied by no player profile, so rungs 2-4 of the
# ladder still measure only what player history adds.
# b_n counts every prior swing; b_n_trk counts only the bat-tracked ones. They used to
# be the same number because the modelling sample was tracked-only. They are not any
# more (see selection below), and the difference matters: b_whiff is estimated from all
# b_n swings, while b_timing / b_bspeed / b_aangle can only be estimated from the b_n_trk
# of them that Hawk-Eye measured. Carrying both lets the model know that a hitter's whiff
# profile and his swing-mechanics profile are not equally well determined
F_PITCH <- c(OUTCOME_PITCH_FEAT, "pt_code", "stand_n", "phand_n", "same_hand",
               "balls", "strikes", "tto", "prior_pitches_game")
F_BATTER <- c("b_timing","b_bspeed","b_aangle","b_slen","b_adir","b_tilt","b_missd",
               "b_whiff","b_timing_sd","b_n","b_n_trk","b_n_miss")
F_BCLASS <- c("bc_timing","bc_bspeed","bc_aangle","bc_slen","bc_adir","bc_tilt","bc_missd",
               "bc_whiff","bc_timing_sd","bc_n","bc_n_trk","bc_n_miss")
F_PITCHER <- c("p_whiff","p_timing","p_missd","pc_whiff","pc_timing","pc_missd",
               "pc_n","pc_n_trk","pc_n_miss")

# The bat-tracking profile terms, split by side - used by 02_outcome.R to build the
# feature-ladder rungs that price this data, so the rung definitions cannot drift out of
# step with the feature lists above
F_BT_NEW_BAT <- c("b_slen","b_adir","b_tilt","bc_slen","bc_adir","bc_tilt")
F_BT_MISS_BAT <- c("b_missd","bc_missd","b_n_miss","bc_n_miss")
F_BT_MISS_PIT <- c("p_missd","pc_missd","pc_n_miss")
F_FULL <- c(F_PITCH, F_BATTER, F_BCLASS, F_PITCHER)

# pitch_cols lets a caller take a narrower slice: the hierarchical model needs only
# location and velocity because glmer builds its own interpretable terms rather than
# consuming the whole set
load_swings <- function(pitch_cols = OUTCOME_PITCH_FEAT, drop_unclassified = TRUE) {
  sc <- as.data.table(arrow::read_parquet(file.path(MODELS, "swings_scored.parquet")))
  pf <- arrow::open_dataset(SC) %>%
    dplyr::select(dplyr::all_of(c("game_pk","at_bat_number","pitch_number", pitch_cols))) %>%
    dplyr::collect() %>% as.data.table()
  d <- merge(sc, pf, by = c("game_pk","at_bat_number","pitch_number"))
  rm(sc, pf); invisible(gc())
  d[, pclass := pclass_of(pitch_type)]
  if (drop_unclassified) d <- d[!is.na(pclass)]
  d[, whiff   := as.integer(is_whiff)]
  d[, in_play := description == "hit_into_play"]
  d[]
}

# k = (within-swing variance) / (between-player variance of means), the between term
# noise-corrected. A player's estimate is worth k league-average swings
est_k <- function(x, grp, min_n = 50) {
  s <- data.table(x = x, g = grp)[!is.na(x)][, .(m = mean(x), v = var(x), n = .N), by = g][n >= min_n]
  within  <- mean(s$v, na.rm = TRUE)
  between <- var(s$m, na.rm = TRUE) - within / mean(s$n)
  if (!is.finite(between) || between <= 0) return(200)
  max(1, within / between)
}

# THE LEAKAGE RULE: profiles for season s use only seasons strictly before s
build_profiles <- function(dat, target_season, id_col) {
  hist <- dat[season < target_season]
  if (!nrow(hist)) return(NULL)
  
  # FOUR BAT-TRACKING DIMENSIONS ADDED. slen / adir / tilt are pre-contact descriptions
  # of the swing itself with the same 97% coverage as bat_speed and attack_angle; they
  # were ingested from the start and then never used. missd is different in kind and is
  # documented at `agg` below. attack_direction is used RAW: it was checked against the
  # data and is batter-relative, not field-relative - both handednesses average about
  # zero with the same spread (L -0.32, R -0.83, sd ~19.8 each) - so flipping the
  # lefties to "align" them would have destroyed the trait rather than exposed it
  KS <- list(timing = est_k(hist$timing_resid, hist[[id_col]]),
             bspeed = est_k(hist$bat_speed, hist[[id_col]]),
             aangle = est_k(hist$attack_angle, hist[[id_col]]),
             slen = est_k(hist$swing_length, hist[[id_col]]),
             adir = est_k(hist$attack_direction, hist[[id_col]]),
             tilt = est_k(hist$swing_path_tilt, hist[[id_col]]),
             missd = est_k(hist$miss_distance, hist[[id_col]]),
             whiff = est_k(hist$whiff, hist[[id_col]]))
  LG <- list(timing = mean(hist$timing_resid, na.rm = TRUE),
             bspeed = mean(hist$bat_speed, na.rm = TRUE),
             aangle = mean(hist$attack_angle, na.rm = TRUE),
             slen = mean(hist$swing_length, na.rm = TRUE),
             adir = mean(hist$attack_direction, na.rm = TRUE),
             tilt = mean(hist$swing_path_tilt, na.rm = TRUE),
             missd = mean(hist$miss_distance, na.rm = TRUE),
             whiff = mean(hist$whiff, na.rm = TRUE),
             timing_sd = sd(hist$timing_resid, na.rm = TRUE))
  # Selection, and why shrink_mean's denominator is load-bearing here
  #
  # The modelling sample is now ALL non-bunt swings, not just the bat-tracked ones, so
  # timing_resid / bat_speed / attack_angle are NA on the ~6% of swings Hawk-Eye did not
  # measure while whiff is observed on every one. shrink_mean() counts non-missing values
  # in its denominator, so each metric is automatically shrunk by the number of swings
  # that actually informed it: whiff by all of them, the mechanics by the tracked subset
  agg <- function(by_cols) {
    hist[, .(n = .N,
             n_trk = sum(!is.na(timing_resid)),
             n_miss = sum(!is.na(miss_distance)),
             timing = shrink_mean(timing_resid, LG$timing, KS$timing),
             bspeed = shrink_mean(bat_speed, LG$bspeed, KS$bspeed),
             aangle = shrink_mean(attack_angle, LG$aangle, KS$aangle),
             slen = shrink_mean(swing_length, LG$slen, KS$slen),
             adir = shrink_mean(attack_direction, LG$adir, KS$adir),
             tilt = shrink_mean(swing_path_tilt, LG$tilt, KS$tilt),
             missd = shrink_mean(miss_distance, LG$missd, KS$missd),
             whiff = shrink_mean(whiff, LG$whiff, KS$whiff),
             timing_sd = sd(timing_resid, na.rm = TRUE)), by = by_cols]
  }
  list(overall = agg(id_col), by_class = agg(c(id_col, "pclass")), league = LG, k = KS)
}

# One season's rows with leakage-free batter and pitcher profiles attached
attach_profiles <- function(dat, target_season) {
  bp <- build_profiles(dat, target_season, "batter")
  pp <- build_profiles(dat, target_season, "pitcher")
  if (is.null(bp) || is.null(pp)) return(NULL)
  cur <- dat[season == target_season]

  bo <- bp$overall; setnames(bo, setdiff(names(bo), "batter"),  paste0("b_", setdiff(names(bo), "batter")))
  bc <- bp$by_class; setnames(bc, setdiff(names(bc), c("batter","pclass")),
                              paste0("bc_", setdiff(names(bc), c("batter","pclass"))))
  po <- pp$overall; setnames(po, setdiff(names(po), "pitcher"), paste0("p_", setdiff(names(po), "pitcher")))
  pc <- pp$by_class; setnames(pc, setdiff(names(pc), c("pitcher","pclass")),
                              paste0("pc_", setdiff(names(pc), c("pitcher","pclass"))))

  cur <- merge(cur, bo, by = "batter", all.x = TRUE)
  cur <- merge(cur, bc, by = c("batter","pclass"), all.x = TRUE)
  cur <- merge(cur, po, by = "pitcher", all.x = TRUE)
  cur <- merge(cur, pc, by = c("pitcher","pclass"), all.x = TRUE)

  # A player with no prior record falls back to the league mean - the correct prior for
  # a debutant, and the reason b_n is carried: it says how much the fallback was needed
  for (nm in c("b_timing","bc_timing","p_timing","pc_timing")) set(cur, which(is.na(cur[[nm]])), nm, bp$league$timing)
  for (nm in c("b_bspeed","bc_bspeed","p_bspeed","pc_bspeed")) set(cur, which(is.na(cur[[nm]])), nm, bp$league$bspeed)
  for (nm in c("b_aangle","bc_aangle","p_aangle","pc_aangle")) set(cur, which(is.na(cur[[nm]])), nm, bp$league$aangle)
  for (nm in c("b_slen","bc_slen","p_slen","pc_slen")) set(cur, which(is.na(cur[[nm]])), nm, bp$league$slen)
  for (nm in c("b_adir","bc_adir","p_adir","pc_adir")) set(cur, which(is.na(cur[[nm]])), nm, bp$league$adir)
  for (nm in c("b_tilt","bc_tilt","p_tilt","pc_tilt")) set(cur, which(is.na(cur[[nm]])), nm, bp$league$tilt)
  # A hitter with prior swings but no prior WHIFF has no miss distance of his own. The
  # league mean is the right prior for him for the same reason it is for a debutant, and
  # b_n_miss = 0 tells the model the value was supplied rather than measured
  for (nm in c("b_missd","bc_missd","p_missd","pc_missd"))     set(cur, which(is.na(cur[[nm]])), nm, bp$league$missd)
  for (nm in c("b_whiff","bc_whiff","p_whiff","pc_whiff"))     set(cur, which(is.na(cur[[nm]])), nm, bp$league$whiff)
  # timing_sd used to be left NA for debutants and for anyone with a single prior swing,
  # so the model could read "missing" as a proxy for inexperience - information already
  # carried honestly by b_n. Fill it with the league spread like every other feature
  for (nm in c("b_timing_sd","bc_timing_sd"))                  set(cur, which(is.na(cur[[nm]])), nm, bp$league$timing_sd)
  for (nm in c("b_n","bc_n","p_n","pc_n",
               "b_n_trk","bc_n_trk","p_n_trk","pc_n_trk",
               "b_n_miss","bc_n_miss","p_n_miss","pc_n_miss"))  set(cur, which(is.na(cur[[nm]])), nm, 0)
  cur
}

# Derived columns every outcome model needs on top of the raw fields
add_derived <- function(d) {
  d[, stand_n := as.integer(stand == "R")]
  d[, phand_n := as.integer(p_throws == "R")]
  d[, same_hand := as.integer(stand == p_throws)]
  d[, pt_code := as.integer(factor(pitch_type))]
  d[]
}

# The full modelling frame: every season that has a prior season to profile from
# 2023 is dropped because nothing precedes it
build_model_frame <- function(dat, seasons = c(2024, 2025, 2026), verbose = TRUE) {
  out <- rbindlist(lapply(seasons, function(s) {
    a <- attach_profiles(dat, s)
    if (verbose && !is.null(a))
      cat(sprintf("  %d: %s swings (profiles from %s)\n", s,
                  format(nrow(a), big.mark = ","), paste(2023:(s-1), collapse = "+")))
    a
  }), fill = TRUE)
  add_derived(out)
}

# =============================================================================
# 6. SHARED METRICS
# =============================================================================

# as.numeric() throughout: n1*n0 overflows R's 32-bit integer at this sample size
# (~1.9e10) and silently returns NA
auc <- function(y, p) {
  r  <- rank(p)
  n1 <- as.numeric(sum(y == 1)); n0 <- as.numeric(sum(y == 0))
  (sum(r[y == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0)
}
logloss <- function(y, p) { p <- pmin(pmax(p, 1e-9), 1 - 1e-9); -mean(y*log(p) + (1-y)*log(1-p)) }

# =============================================================================
# 7. DESCRIPTIVE STATISTICS (T01-T14)
# =============================================================================
# Summaries of the raw pitch-level data only. Savant's own attack-zone / timing-bucket
# aggregates live in data/raw/leaderboards/ and are not reconstructable from public
# fields, so nothing here invents them

emit <- function(dt, name, caption) {
  cat("\n\n==================== ", caption, " ====================\n", sep = "")
  print(as.data.frame(dt), row.names = FALSE)
  data.table::fwrite(dt, file.path(TABS, paste0(name, ".csv")))
  invisible(dt)
}

build_summary_stats <- function() {
  suppressPackageStartupMessages(library(dplyr))

  KEEP <- c("season","game_date","game_pk","at_bat_number","pitch_number","batter","pitcher",
            "pitch_type","pitch_name","description","events","type","zone","plate_x","plate_z",
            "sz_top","sz_bot","stand","p_throws","balls","strikes","release_speed",
            "release_spin_rate","pfx_x","pfx_z","release_extension","arm_angle","launch_speed",
            "launch_angle","launch_speed_angle","estimated_woba_using_speedangle","delta_run_exp",
            "bat_speed","swing_length","attack_angle","attack_direction","swing_path_tilt",
            "miss_distance","intercept_ball_minus_batter_pos_x_inches",
            "intercept_ball_minus_batter_pos_y_inches","is_swing","is_bunt","is_whiff","has_bt")

  cat("loading...\n")
  d <- arrow::open_dataset(SC) %>% select(all_of(KEEP)) %>% collect() %>% as.data.table()
  setnames(d, "intercept_ball_minus_batter_pos_x_inches", "intercept_x")
  setnames(d, "intercept_ball_minus_batter_pos_y_inches", "intercept_y")
  d[, in_zone := zone %in% 1:9]
  d[, contact := is_swing & !is_whiff]
  cat("rows:", nrow(d), "\n")

  # ---- T1: dataset coverage -------------------------------------------------
  emit(d[, .(pitches = .N,
             games = uniqueN(game_pk),
             plate_apps = uniqueN(paste(game_pk, at_bat_number)),
             batters = uniqueN(batter),
             pitchers = uniqueN(pitcher),
             swings = sum(is_swing),
             tracked_swings = sum(is_swing & has_bt & !is_bunt),
             first = min(game_date), last = max(game_date)), by = season][order(season)],
       "T01_coverage_by_season", "T1. Dataset coverage by season")

  # ---- T2: bat-tracking field availability ----------------------------------
  BT8 <- c("bat_speed","swing_length","attack_angle","attack_direction","swing_path_tilt",
           "intercept_x","intercept_y","miss_distance")
  sw <- d[is_swing == TRUE & is_bunt == FALSE]
  avail <- sw[, c(list(swings = .N),
                  lapply(.SD, function(x) round(100*mean(!is.na(x)), 1))),
              by = season, .SDcols = BT8][order(season)]
  emit(avail, "T02_field_availability",
       "T2. Bat-tracking field availability, % of non-bunt swings (miss_distance is whiff-only by design)")

  # ---- T3: descriptive statistics for bat-tracking variables ----------------
  desc <- rbindlist(lapply(BT8, function(v) {
    x <- sw[[v]]; x <- x[!is.na(x)]
    data.table(variable = v, n = length(x),
               mean = round(mean(x), 2), sd = round(sd(x), 2),
               min = round(min(x), 2),
               p05 = round(quantile(x, .05), 2), p25 = round(quantile(x, .25), 2),
               median = round(median(x), 2),
               p75 = round(quantile(x, .75), 2), p95 = round(quantile(x, .95), 2),
               max = round(max(x), 2))
  }))
  emit(desc, "T03_bat_tracking_descriptives",
       "T3. Bat-tracking variables, all seasons pooled (units: mph, feet, degrees, inches)")

  # ---- T4: bat-tracking means by season (league trend) ----------------------
  emit(sw[has_bt == TRUE, c(list(tracked_swings = .N),
           lapply(.SD, function(x) round(mean(x, na.rm = TRUE), 2))),
          by = season, .SDcols = setdiff(BT8, "miss_distance")][order(season)],
       "T04_bat_tracking_by_season", "T4. Bat-tracking means by season")

  # ---- T5: pitch mix --------------------------------------------------------
  pm <- d[!is.na(pitch_type) & pitch_type != "",
          .(pitches = .N), by = .(season, pitch_type)]
  pm[, pct := round(100*pitches/sum(pitches), 2), by = season]
  pm_wide <- dcast(pm, pitch_type ~ season, value.var = "pct", fill = 0)
  tot <- d[!is.na(pitch_type) & pitch_type != "", .(all_pitches = .N), by = pitch_type]
  pm_wide <- merge(pm_wide, tot, by = "pitch_type")[order(-all_pitches)]
  emit(pm_wide, "T05_pitch_mix", "T5. Pitch mix, % of pitches by season (+ total count)")

  # ---- T6: outcome distribution --------------------------------------------
  emit(d[, .(pitches = .N, pct = round(100*.N/nrow(d), 2)), by = description][order(-pitches)],
       "T06_pitch_outcomes", "T6. Pitch-level outcome (description) distribution, all seasons")

  # ---- T7: swing / whiff / contact rates by pitch type ----------------------
  byp <- d[!is.na(pitch_type) & pitch_type != "" & !is_bunt,
           .(pitches = .N,
             swing_rate = round(100*mean(is_swing), 1),
             in_zone_pct = round(100*mean(in_zone, na.rm = TRUE), 1),
             whiff_per_swing = round(100*sum(is_whiff)/sum(is_swing), 1),
             contact_per_swing = round(100*sum(contact)/sum(is_swing), 1),
             avg_velo = round(mean(release_speed, na.rm = TRUE), 1),
             avg_ev = round(mean(launch_speed, na.rm = TRUE), 1),
             barrel_pct = round(100*mean(launch_speed_angle == 6, na.rm = TRUE), 1),
             xwoba = round(mean(estimated_woba_using_speedangle, na.rm = TRUE), 3)),
           by = pitch_type][pitches >= 5000][order(-pitches)]
  emit(byp, "T07_outcomes_by_pitch_type", "T7. Swing outcomes by pitch type (>=5,000 pitches)")

  # ---- T8: bat-tracking metrics by pitch type -------------------------------
  emit(sw[has_bt == TRUE & !is.na(pitch_type) & pitch_type != "",
          .(tracked_swings = .N,
            bat_speed = round(mean(bat_speed, na.rm = TRUE), 2),
            swing_length = round(mean(swing_length, na.rm = TRUE), 2),
            attack_angle = round(mean(attack_angle, na.rm = TRUE), 2),
            attack_dir = round(mean(attack_direction, na.rm = TRUE), 2),
            path_tilt = round(mean(swing_path_tilt, na.rm = TRUE), 2),
            intercept_y = round(mean(intercept_y, na.rm = TRUE), 2),
            whiff_pct = round(100*mean(is_whiff), 1)),
          by = pitch_type][tracked_swings >= 2000][order(-tracked_swings)],
       "T08_bat_tracking_by_pitch_type", "T8. Bat-tracking metrics by pitch type (>=2,000 tracked swings)")

  # ---- T9/T10: zone and count context ---------------------------------------
  emit(d[is_bunt == FALSE, .(pitches = .N,
          pct_of_all = round(100*.N/nrow(d), 1),
          swing_rate = round(100*mean(is_swing), 1),
          whiff_per_swing = round(100*sum(is_whiff)/sum(is_swing), 1),
          xwoba = round(mean(estimated_woba_using_speedangle, na.rm = TRUE), 3)),
        by = .(in_zone)][order(-in_zone)],
       "T09_in_vs_out_of_zone", "T9. In-zone vs out-of-zone (Statcast zone field; zones 1-9 = in zone)")

  emit(d[is_bunt == FALSE, .(pitches = .N,
          swing_rate = round(100*mean(is_swing), 1),
          whiff_per_swing = round(100*sum(is_whiff)/sum(is_swing), 1),
          bat_speed = round(mean(bat_speed, na.rm = TRUE), 2)),
        by = .(balls, strikes)][order(balls, strikes)],
       "T10_count_state", "T10. Count state: frequency, swing and whiff rates, bat speed")

  # ---- T11: platoon ---------------------------------------------------------
  emit(d[is_bunt == FALSE, .(pitches = .N,
          swing_rate = round(100*mean(is_swing), 1),
          whiff_per_swing = round(100*sum(is_whiff)/sum(is_swing), 1),
          bat_speed = round(mean(bat_speed, na.rm = TRUE), 2),
          attack_angle = round(mean(attack_angle, na.rm = TRUE), 2),
          xwoba = round(mean(estimated_woba_using_speedangle, na.rm = TRUE), 3)),
        by = .(stand, p_throws)][order(stand, p_throws)],
       "T11_platoon", "T11. Platoon splits (batter stance x pitcher hand)")

  # ---- T12: correlations among bat-tracking variables -----------------------
  cm <- cor(sw[has_bt == TRUE, .(bat_speed, swing_length, attack_angle, attack_direction,
                                 swing_path_tilt, intercept_x, intercept_y)],
            use = "pairwise.complete.obs")
  cmt <- data.table(variable = rownames(cm)); cmt <- cbind(cmt, round(as.data.table(cm), 3))
  emit(cmt, "T12_bat_tracking_correlations", "T12. Correlations among bat-tracking variables (tracked swings)")

  # ---- T13: modeling-unit sample sizes (the sparsity picture) ---------------
  qs <- function(x) c(p10 = quantile(x,.10), p25 = quantile(x,.25), median = median(x),
                      p75 = quantile(x,.75), p90 = quantile(x,.90), max = max(x))
  units <- list(
    "hitter x pitcher" = d[, .N, by = .(batter, pitcher)]$N,
    "hitter x pitcher x pitch type" = d[!is.na(pitch_type) & pitch_type != "",
                                        .N, by = .(batter, pitcher, pitch_type)]$N,
    "hitter x pitch type" = d[!is.na(pitch_type) & pitch_type != "",
                                        .N, by = .(batter, pitch_type)]$N,
    "pitcher x pitch type" = d[!is.na(pitch_type) & pitch_type != "",
                                        .N, by = .(pitcher, pitch_type)]$N,
    "hitter x pitch type (tracked swings)" =
      sw[has_bt == TRUE & !is.na(pitch_type) & pitch_type != "", .N, by = .(batter, pitch_type)]$N)
  spars <- rbindlist(lapply(names(units), function(k) {
    v <- units[[k]]
    data.table(unit = k, cells = length(v), total = sum(v),
               as.data.table(t(round(qs(v)))))
  }))
  emit(spars, "T13_modeling_unit_sparsity",
       "T13. Sample size per modeling unit, all 4 seasons pooled (n per cell)")

  # ---- T14: per-player totals ----------------------------------------------
  ph <- sw[has_bt == TRUE, .N, by = batter]$N
  pp <- d[, .N, by = pitcher]$N
  emit(data.table(
    group = c("batters (tracked swings)", "pitchers (pitches thrown)"),
    players = c(length(ph), length(pp)),
    p10 = round(c(quantile(ph,.10), quantile(pp,.10))),
    median = round(c(median(ph), median(pp))),
    p90 = round(c(quantile(ph,.90), quantile(pp,.90))),
    max = c(max(ph), max(pp)),
    n_ge_100 = c(sum(ph >= 100), sum(pp >= 100)),
    n_ge_500 = c(sum(ph >= 500), sum(pp >= 500)),
    n_ge_1000 = c(sum(ph >= 1000), sum(pp >= 1000))),
    "T14_per_player_totals", "T14. Per-player sample sizes, all 4 seasons pooled")

  cat("\n\nwrote", length(list.files(TABS, pattern = "^T\\d+.*\\.csv$")), "T-tables to", TABS, "\n")
}

# =============================================================================
# 8. COMMAND DISPATCH
# =============================================================================
# Runs only when this file is executed directly (sys.nframe() == 0 at top level, non-zero
# inside a source() call). Sourcing it from 01-05 therefore defines everything above and
# performs no network access and no writes

if (sys.nframe() == 0L) {
  args <- commandArgs(trailingOnly = TRUE)
  cmd  <- if (length(args)) args[1] else "help"
  switch(cmd,
    statcast = pull_statcast(),
    leaderboards = pull_leaderboards(),
    extras = pull_extras(),
    summary = build_summary_stats(),
    all = { pull_statcast(); pull_leaderboards(); pull_extras(); build_summary_stats() },
    {
      cat("00_data.R -- foundation layer.\n\n",
          "source()ing this file defines configuration, helpers, feature construction\n",
          "and metrics, and runs nothing. To perform work, run it directly:\n\n",
          "  Rscript code/00_data.R statcast      pull pitch-level Statcast (resumable)\n",
          "  Rscript code/00_data.R leaderboards  pull the swing-timing leaderboards\n",
          "  Rscript code/00_data.R extras        pull the remaining leaderboards\n",
          "  Rscript code/00_data.R summary       rebuild descriptive tables T01-T14\n",
          "  Rscript code/00_data.R all           all of the above, in order\n", sep = "")
    })
}

