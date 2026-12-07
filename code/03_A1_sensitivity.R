# =====================================================================
# 03_A1_sensitivity.R
# A1 sensitivity analysis
# Does recent absence add timing information, or does it mainly fix
# the functional form of average past attendance?
#
# Why this check: in the A1 sample, a member with no visits in weeks
# -4 to -1 has X = 0 and therefore always has Z = 4. Z can then act as
# a "no pre-program visit" indicator that corrects the log-linear shape
# of M0 (log mu = b0 + b1 * X). The checks below separate the two
# explanations:
#   original        M0: Y ~ X                 M1: Y ~ X + Z
#   zero_indicator  M0: Y ~ X + zero          M1: Y ~ X + zero + Z
#   spline          M0: Y ~ ns(X, 3)          M1: Y ~ ns(X, 3) + Z
#   positive_only   M0: Y ~ X, M1: Y ~ X + Z, members with X > 0 only
# If the MAE gain from adding Z stays clearly positive in the last
# three checks, the gain reflects timing information, not functional form.
#
# Data: the same member table and variables as 02_A1_visit_prediction.Rmd
#   table_B_members.rds, rows with use_visit_prediction == TRUE
#   X = pre4_mean_visits, Z = pre4_trailing_zero_weeks,
#   Y = during4_total_visits, split = prediction_split
# Packages: MASS and splines (both ship with R).
#
# HOW TO RUN
#   From the repository root: Rscript code/03_A1_sensitivity.R
#   In RStudio, set the working directory to the repository folder and click Source.
#   The script reads data/table_B_members.rds. If that file is missing and R is
#   interactive, a file dialog opens to select table_B_members.rds or the team ZIP.
# =====================================================================

base_dir   <- if (dir.exists("data")) "." else ".."
DATA_PATH  <- file.path(base_dir, "data", "table_B_members.rds")
OUTPUT_DIR <- file.path(base_dir, "results", "A1_sensitivity")
N_BOOT     <- 10000
SEED       <- 5291

locate_member_table <- function(path) {
  path <- gsub("\\\\", "/", path)
  if (grepl("\\.zip$", path, ignore.case = TRUE)) {
    if (!file.exists(path)) stop("Cannot find the ZIP file: ", path, call. = FALSE)
    inner <- grep("table_B_members\\.rds$", unzip(path, list = TRUE)$Name, value = TRUE)
    if (!length(inner)) stop("table_B_members.rds is not inside ", path, call. = FALSE)
    unzip(path, files = inner[1], exdir = tempdir(), overwrite = TRUE)
    return(file.path(tempdir(), inner[1]))
  }
  if (dir.exists(path)) path <- file.path(path, "table_B_members.rds")
  if (!file.exists(path)) {
    stop("Cannot find table_B_members.rds at: ", path,
         "\nSelect StepUp_Team_Data(1).zip or table_B_members.rds.", call. = FALSE)
  }
  path
}

run_A1_sensitivity <- function(data_path, output_dir = OUTPUT_DIR,
                               n_boot = N_BOOT, seed = SEED) {

  suppressPackageStartupMessages({
    library(MASS)
    library(splines)
  })

  # ---- 1. Load the A1 sample exactly as in 02_A1_visit_prediction.Rmd -
  message("Step 1: loading table_B_members.rds")
  members <- as.data.frame(readRDS(locate_member_table(data_path)))
  need <- c("use_visit_prediction", "prediction_split", "is_baseline",
            "pre4_mean_visits", "pre4_trailing_zero_weeks", "during4_total_visits")
  if (!all(need %in% names(members))) {
    stop("The member table is missing: ", paste(setdiff(need, names(members)), collapse = ", "),
         call. = FALSE)
  }
  visit <- members[which(members$use_visit_prediction), ]
  d <- data.frame(
    split = as.character(visit$prediction_split),
    X = visit$pre4_mean_visits,            # average weekly visits, weeks -4..-1
    Z = visit$pre4_trailing_zero_weeks,    # recent absence, 0..4
    Y = visit$during4_total_visits,        # total visits, weeks 1..4
    stringsAsFactors = FALSE
  )
  if (!all(visit$is_baseline)) stop("A1 sample contains non-Basic Scheme members.", call. = FALSE)
  if (!all(complete.cases(d))) stop("A1 model columns contain missing values.", call. = FALSE)
  d$zero <- as.integer(d$X == 0)          # no visit in any pre-program week

  tr <- d[d$split == "train", ]
  te <- d[d$split == "test", ]
  cat(sprintf("A1 sample: %d members (%d train, %d test). Report: 3,064 (2,451 / 613).\n",
              nrow(d), nrow(tr), nrow(te)))
  if (nrow(tr) != 2451L || nrow(te) != 613L) {
    warning("Sample sizes differ from the report.", call. = FALSE)
  }
  if (!all(d$Z[d$zero == 1] == 4)) stop("Unexpected: X = 0 but Z != 4.", call. = FALSE)
  cat(sprintf("Training members with no pre-program visit (X = 0, so Z = 4): %d of %d (%.1f%%)\n",
              sum(tr$zero), nrow(tr), 100 * mean(tr$zero)))
  cat(sprintf("Test members with no pre-program visit: %d of %d (%.1f%%)\n",
              sum(te$zero), nrow(te), 100 * mean(te$zero)))

  # Carry-forward benchmark from 02_A1_visit_prediction.Rmd: predict 4 * X.
  m00_mae  <- mean(abs(te$Y - 4 * te$X))
  m00_rmse <- sqrt(mean((te$Y - 4 * te$X)^2))
  cat(sprintf("Carry-forward benchmark (predict 4 x past weekly mean): test MAE = %.3f, RMSE = %.3f\n",
              m00_mae, m00_rmse))

  # ---- 2. Model specifications --------------------------------------
  all_rows <- function(x) rep(TRUE, nrow(x))
  specs <- list(
    original = list(
      label  = "Original specification",
      filter = all_rows,
      M0 = Y ~ X,
      M1 = Y ~ X + Z),
    zero_indicator = list(
      label  = "Adds an indicator for no pre-program visit",
      filter = all_rows,
      M0 = Y ~ X + zero,
      M1 = Y ~ X + zero + Z),
    spline = list(
      label  = "Natural spline of average past visits (3 df)",
      filter = all_rows,
      M0 = Y ~ ns(X, df = 3),
      M1 = Y ~ ns(X, df = 3) + Z),
    positive_only = list(
      label  = "Members with at least one pre-program visit (X > 0)",
      filter = function(x) x$X > 0,
      M0 = Y ~ X,
      M1 = Y ~ X + Z)
  )

  fit_model <- function(formula, data, family) {
    if (family == "Poisson") {
      glm(formula, data = data, family = poisson())
    } else {
      MASS::glm.nb(formula, data = data)
    }
  }

  # Same resampling scheme as 02_A1_visit_prediction.Rmd (seed 5291, paired errors).
  paired_boot_ci <- function(diff) {
    set.seed(seed)
    boots <- replicate(n_boot, mean(sample(diff, size = length(diff), replace = TRUE)))
    unname(quantile(boots, c(0.025, 0.975)))
  }

  run_check <- function(name, family) {
    s   <- specs[[name]]
    trs <- tr[s$filter(tr), ]
    tes <- te[s$filter(te), ]
    m0  <- fit_model(s$M0, trs, family)
    m1  <- fit_model(s$M1, trs, family)
    mu0 <- predict(m0, newdata = tes, type = "response")
    mu1 <- predict(m1, newdata = tes, type = "response")
    e0  <- abs(tes$Y - mu0)
    e1  <- abs(tes$Y - mu1)
    ci  <- paired_boot_ci(e0 - e1)
    zc  <- coef(summary(m1))["Z", ]
    th_warn <- ""
    if (family != "Poisson") th_warn <- paste(c(m0$th.warn, m1$th.warn), collapse = "; ")
    data.frame(
      check = name, description = s$label, family = family,
      n_train = nrow(trs), n_test = nrow(tes),
      MAE_M0 = mean(e0), MAE_M1 = mean(e1),
      RMSE_M0 = sqrt(mean((tes$Y - mu0)^2)), RMSE_M1 = sqrt(mean((tes$Y - mu1)^2)),
      improvement = mean(e0) - mean(e1),
      pct_improvement = 100 * (mean(e0) - mean(e1)) / mean(e0),
      ci_lower = ci[1], ci_upper = ci[2],
      RR_Z = unname(exp(zc[1])),
      RR_Z_lower = unname(exp(zc[1] - 1.96 * zc[2])),
      RR_Z_upper = unname(exp(zc[1] + 1.96 * zc[2])),
      theta_warning = th_warn,
      row.names = NULL, stringsAsFactors = FALSE
    )
  }

  # ---- 3. Run all checks --------------------------------------------
  families <- c("Poisson", "Negative binomial")
  rows <- list()
  for (s in names(specs)) {
    for (f in families) {
      message(sprintf("Step 2: fitting '%s' (%s)", s, f))
      rows[[length(rows) + 1L]] <- tryCatch(
        run_check(s, f),
        error = function(e) stop(sprintf("Check '%s' (%s) failed: %s",
                                         s, f, conditionMessage(e)), call. = FALSE))
    }
  }
  res <- do.call(rbind, rows)

  # Self-check: the original specification should reproduce the report.
  expected <- data.frame(family = families,
                         MAE_M0_report = c(3.240, 3.589),
                         MAE_M1_report = c(2.839, 2.877))
  chk <- merge(res[res$check == "original", c("family", "MAE_M0", "MAE_M1")], expected)
  chk$matches_report <- abs(chk$MAE_M0 - chk$MAE_M0_report) < 0.0015 &
                        abs(chk$MAE_M1 - chk$MAE_M1_report) < 0.0015
  cat("\nReproduction of the reported MAE values:\n")
  print(chk, digits = 4, row.names = FALSE)
  if (!all(chk$matches_report)) {
    warning("The original specification does not reproduce the report. ",
            "Resolve this before interpreting the sensitivity checks.", call. = FALSE)
  }

  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  out_csv <- file.path(output_dir, "A1_sensitivity_results.csv")
  write.csv(res, out_csv, row.names = FALSE)

  tab <- res[, c("check", "family", "n_test", "MAE_M0", "MAE_M1", "RMSE_M0", "RMSE_M1",
                 "improvement", "pct_improvement", "ci_lower", "ci_upper", "RR_Z")]
  round_cols <- c("MAE_M0", "MAE_M1", "RMSE_M0", "RMSE_M1", "improvement", "pct_improvement",
                  "ci_lower", "ci_upper", "RR_Z")
  tab[round_cols] <- lapply(tab[round_cols], round, 3)
  cat("\nTest-set MAE with and without recent absence (Z):\n")
  print(tab, row.names = FALSE)
  cat("\nimprovement = MAE(M0) - MAE(M1); positive values favor adding Z.\n")
  cat(sprintf("ci_lower / ci_upper: 95%% paired bootstrap interval (%d resamples).\n", n_boot))
  cat("RR_Z: rate ratio for one more consecutive absent week in M1.\n")
  if (any(nzchar(res$theta_warning))) {
    cat("\nNote: glm.nb reported a theta warning for some fits; see the CSV.\n")
  }

  writeLines(capture.output(sessionInfo()), file.path(output_dir, "sessionInfo.txt"))
  cat("\nResults saved in:", normalizePath(out_csv, winslash = "/"), "\n")
  invisible(res)
}

# ---- Run ------------------------------------------------------------
if (!interactive()) {
  cli_args <- commandArgs(trailingOnly = TRUE)
  if (length(cli_args) >= 1L) DATA_PATH <- cli_args[1]
  if (length(cli_args) >= 2L) OUTPUT_DIR <- cli_args[2]
}
if (!file.exists(DATA_PATH)) {
  if (!interactive()) stop("Put table_B_members.rds in data/ or give its path as the first argument.", call. = FALSE)
  message("data/table_B_members.rds not found. Select table_B_members.rds or the team ZIP in the dialog.")
  DATA_PATH <- file.choose()
}
A1_results <- run_A1_sensitivity(DATA_PATH, OUTPUT_DIR)
