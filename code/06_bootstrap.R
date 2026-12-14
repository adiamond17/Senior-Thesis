# ======================================================================================
# 06_bootstrap.R - parametric bootstrap intervals for the Stage 2B variance components
# ======================================================================================
# **Run this file seventh**

# Usage:  Rscript code/06_bootstrap.R [B] [ncpus]
#         defaults B = 120, ncpus = 3   (xgboost in Stage 1 holds 4 of the 8 cores)
source("C:/Users/andre/Documents/Documents/Syracuse/SENIOR YEAR/Senior Thesis/code/00_data.R")
suppressPackageStartupMessages({ library(lme4); library(parallel) })

args <- commandArgs(trailingOnly = TRUE)
B <- if (length(args) >= 1) as.integer(args[1]) else 120L
NCPUS <- if (length(args) >= 2) as.integer(args[2]) else 3L

CKPT <- file.path(MODELS, "ckpt")
BDIR <- file.path(MODELS, "bootstrap")
dir.create(BDIR, showWarnings = FALSE, recursive = TRUE)

cat(sprintf("parametric bootstrap: B = %d over %d workers\n", B, NCPUS))

# ---- the fitted model --------------------------------------------------------
# ck_put stored list(sig = ..., val = <merMod>); I want the fit itself
f2 <- file.path(CKPT, "glmer_m2.rds")
if (!file.exists(f2)) stop("glmer_m2.rds not found -- run 02_outcome.R first.")
m2 <- readRDS(f2)$val
if (!inherits(m2, "merMod")) stop("cached glmer_m2 is not a merMod.")

n_na <- length(attr(m2@frame, "na.action"))
attr(m2@frame, "na.action") <- NULL
if (n_na) cat(sprintf("cleared a stored na.action of %d rows from the model frame\n", n_na))

cat(sprintf("loaded m2: %s obs, %d batters, %d pitchers\n",
            format(nobs(m2), big.mark = ","),
            ngrps(m2)[["batter"]], ngrps(m2)[["pitcher"]]))

# One row per variance component, named so the replicates can be stacked and compared
# `var2` is non-NA only for a correlation term, which is why the label is built rather
# than taken from a single column
vc_vec <- function(fit) {
  v <- as.data.table(lme4::VarCorr(fit))
  lab <- ifelse(is.na(v$var2), paste(v$grp, v$var1, sep = " | "),
                paste0(v$grp, " | cor(", v$var1, ",", v$var2, ")"))
  setNames(v$sdcor, lab)
}

point <- vc_vec(m2)
cat("\npoint estimates being bootstrapped:\n")
print(round(point, 4))

# ---- one worker's chunk ------------------------------------------------------
# refit() reuses the model's structure and starting values instead of rebuilding it
# from the formula, which is materially faster than calling glmer again per replicate
# Each replicate is written as it finishes; a killed run keeps what it had
run_chunk <- function(w) {
  suppressPackageStartupMessages(library(lme4))
  out_f <- file.path(BDIR, sprintf("boot_w%02d.csv", w))
  reps  <- which((seq_len(B) - 1L) %% NCPUS == (w - 1L))
  for (b in reps) {
    set.seed(70000L + b) # replicate-indexed, so draws are reproducible
    t0 <- Sys.time()
    # Warnings are suppressed, not caught. A `warning=` handler would abort the draw and
    # re-simulate, which consumes a second set of random numbers and silently replaces an
    # awkward draw with a tamer one - that biases the interval inward, which is the one
    # direction an interval must not be wrong in. A convergence warning on a replicate is
    # part of the sampling distribution and is kept. Only a hard error drops a draw
    vc <- tryCatch(
      suppressWarnings({
        ynew <- simulate(m2, nsim = 1)[[1]]
        vc_vec(refit(m2, newresp = ynew))
      }),
      error = function(e) NULL)
    if (is.null(vc)) next
    row <- as.data.table(as.list(vc))
    row[, `:=`(rep = b, worker = w, mins = round(
      as.numeric(difftime(Sys.time(), t0, units = "mins")), 2))]
    data.table::fwrite(row, out_f, append = file.exists(out_f))
  }
  out_f
}

# ---- run ---------------------------------------------------------------------
t_all <- Sys.time()
cl <- makePSOCKcluster(NCPUS)
on.exit(try(stopCluster(cl), silent = TRUE), add = TRUE)
clusterExport(cl, c("m2", "vc_vec", "B", "NCPUS", "BDIR"), envir = environment())
invisible(clusterEvalQ(cl, suppressPackageStartupMessages({
  library(lme4); library(data.table) })))
files <- parLapply(cl, seq_len(NCPUS), run_chunk)
stopCluster(cl)

cat(sprintf("\nall workers done in %.1f min\n",
            as.numeric(difftime(Sys.time(), t_all, units = "mins"))))

# ---- combine and summarise ---------------------------------------------------
got <- rbindlist(lapply(unlist(files), function(f)
  if (file.exists(f)) fread(f) else NULL), fill = TRUE)
if (!nrow(got)) stop("no replicates completed.")
cat(sprintf("replicates completed: %d of %d (mean %.1f min each)\n",
            nrow(got), B, mean(got$mins)))

comps <- setdiff(names(got), c("rep", "worker", "mins"))
summ <- rbindlist(lapply(comps, function(cc) {
  x <- got[[cc]]; x <- x[is.finite(x)]
  data.table(component = cc,
             point = round(unname(point[cc]), 4),
             boot_mean = round(mean(x), 4),
             bias = round(mean(x) - unname(point[cc]), 4),
             boot_se = round(sd(x), 4),
             ci_lo = round(unname(quantile(x, 0.025)), 4),
             ci_hi = round(unname(quantile(x, 0.975)), 4),
             n_rep = length(x))
}))
cat("\n==== 95% PERCENTILE BOOTSTRAP INTERVALS ====\n")
print(summ)

bcol <- grep("^batter \\| \\(Intercept\\)$", comps, value = TRUE)
pcol <- grep("^pitcher \\| \\(Intercept\\)$", comps, value = TRUE)
if (length(bcol) == 1 && length(pcol) == 1) {
  dif <- got[[bcol]] - got[[pcol]]
  dif <- dif[is.finite(dif)]
  cat("\n==== batter SD minus pitcher SD, within replicate ====\n")
  cat(sprintf("  point    %+.4f\n", unname(point[bcol] - point[pcol])))
  cat(sprintf("  95%% CI   [%+.4f, %+.4f]\n", quantile(dif, 0.025), quantile(dif, 0.975)))
  cat(sprintf("  share of replicates with batter SD > pitcher SD: %.1f%%\n",
              100 * mean(dif > 0)))
  summ <- rbind(summ, data.table(
    component = "batter minus pitcher (intercept SD)",
    point = round(unname(point[bcol] - point[pcol]), 4),
    boot_mean = round(mean(dif), 4), bias = NA_real_, boot_se = round(sd(dif), 4),
    ci_lo = round(unname(quantile(dif, 0.025)), 4),
    ci_hi = round(unname(quantile(dif, 0.975)), 4), n_rep = length(dif)))
}

fwrite(summ, file.path(TABS, "T45_variance_bootstrap.csv"))
fwrite(got,  file.path(BDIR, "boot_replicates_all.csv"))
cat(sprintf("\nwrote T45_variance_bootstrap.csv (%d components)\n", nrow(summ)))

