# 00_data_preparation.R
# Builds the two tables that every other script reads:
#   data/table_A_weekly.rds   one row per member and study week
#   data/table_B_members.rds  one row per member: weekly visits for weeks -4 to 8,
#                             derived attendance measures, sample flags for each
#                             analysis, and the fixed training/test split
#
# Input: data/pptdata.csv, the member-week file released by Milkman et al. (2021)
# on the Open Science Framework (see data/README.md). If pptdata.csv is not in
# data/ but table_A_weekly.rds is, the script builds table B from table A.
#
# Run from the repository root, before any other script:
#   Rscript code/00_data_preparation.R
# Requires R 3.6.0 or later (the split uses R's default sampler since 3.6.0).

data_dir <- if (dir.exists("data")) "data" else file.path("..", "data")
raw_file     <- file.path(data_dir, "pptdata.csv")
weekly_file  <- file.path(data_dir, "table_A_weekly.rds")
members_file <- file.path(data_dir, "table_B_members.rds")

basic   <- "Planning, Reminders & Micro-Incentives to Exercise"
bonus_b <- "Bonus for Returning after Missed Workouts b"

# 1. Member-week table (table A) ----------------------------------------------
weekly_fields <- c("participant_id", "week", "visits", "any_visit", "treatment",
                   "cohort", "age", "signup_date_local", "Lc", "Ngc",
                   "customer_state", "gender", "T_i", "exp_condition",
                   "intended_treatment", "intended_exp_condition", "new_member",
                   "period")
numeric_fields <- c("week", "visits", "any_visit", "age", "Lc", "Ngc", "T_i",
                    "new_member")

if (file.exists(raw_file)) {
  # Read every field as text so that IDs and cohort codes keep their exact form,
  # keep the analysis fields (this drops the exported row index), and convert
  # the numeric fields.
  weekly <- read.csv(raw_file, colClasses = "character", check.names = FALSE)
  missing <- setdiff(weekly_fields, names(weekly))
  if (length(missing)) stop("pptdata.csv lacks: ", paste(missing, collapse = ", "))
  weekly <- weekly[weekly_fields]
  weekly[numeric_fields] <- lapply(weekly[numeric_fields], as.numeric)
  weekly <- weekly[order(weekly$participant_id, weekly$week, method = "radix"), ]
  rownames(weekly) <- NULL
  stopifnot(
    !anyDuplicated(weekly[c("participant_id", "week")]),
    !anyNA(weekly[c("participant_id", "week", "visits", "Lc", "Ngc")]),
    # one assigned condition and one treatment code per member
    !anyDuplicated(unique(weekly[c("participant_id", "exp_condition")])$participant_id),
    !anyDuplicated(unique(weekly[c("participant_id", "treatment")])$participant_id)
  )
  saveRDS(weekly, weekly_file)
  cat("Wrote", weekly_file, "with", nrow(weekly), "member-weeks\n")
} else if (file.exists(weekly_file)) {
  weekly <- readRDS(weekly_file)
  cat("pptdata.csv not found; building table B from", weekly_file, "\n")
} else {
  stop("Place pptdata.csv (or table_A_weekly.rds) in ", data_dir,
       "; see data/README.md.")
}

# 2. Member table (table B) ----------------------------------------------------
weekly <- weekly[order(weekly$participant_id, weekly$week, method = "radix"), ]
stopifnot(!anyDuplicated(weekly[c("participant_id", "week")]))

members <- weekly[!duplicated(weekly$participant_id),
                  c("participant_id", "exp_condition", "treatment", "cohort",
                    "age", "gender")]
rownames(members) <- NULL

# Visits in weeks -4 to -1 (before the program; there is no week 0), 1 to 4 (the
# program), and 5 to 8 (after it). Weeks without a record stay NA and are not
# treated as zero attendance. Original counts are kept, including counts of 8.
weeks <- c(-4:-1, 1:8)
visits <- matrix(NA_real_, nrow(members), length(weeks),
                 dimnames = list(NULL, c(paste0("visits_pre", 4:1),
                                         paste0("visits_w", 1:8))))
observed <- weekly[weekly$week %in% weeks, ]
visits[cbind(match(observed$participant_id, members$participant_id),
             match(observed$week, weeks))] <- observed$visits
members <- cbind(members, as.data.frame(visits))
pre    <- visits[, 1:4]
during <- visits[, 5:8]
post   <- visits[, 9:12]

# Length of the final run of weeks without a visit (NA if any week is missing).
trailing_zero_weeks <- function(x) {
  apply(x, 1, function(r) {
    if (anyNA(r)) NA_integer_ else as.integer(sum(cumprod(rev(r) == 0)))
  })
}

members$is_baseline <- members$exp_condition == basic
members$is_bonus_b  <- members$exp_condition == bonus_b
members$pre4_mean_visits            <- rowMeans(pre)
members$pre4_trailing_zero_weeks    <- trailing_zero_weeks(pre)
members$during4_total_visits        <- rowSums(during)
members$during4_active_weeks        <- rowSums(during > 0)
members$during4_trailing_zero_weeks <- trailing_zero_weeks(during)
members$post4_active_weeks          <- rowSums(post > 0)
members$post4_persistent            <- as.integer(members$post4_active_weeks >= 3)

# Sample flags: A1 (Basic Scheme, complete weeks -4 to 4), B1 (complete weeks
# 1 to 8), B2 (no visit in weeks -2 and -1), C (Basic Scheme or Return Bonus b).
members$use_visit_prediction   <- members$is_baseline & complete.cases(pre, during)
members$use_persistence        <- complete.cases(during, post)
members$use_return_time        <- complete.cases(pre[, 3:4]) & pre[, 3] == 0 & pre[, 4] == 0
members$use_program_comparison <- members$is_baseline | members$is_bonus_b

# B2: first program week with a visit; members without one are censored at week 4.
first_visit <- apply(during > 0, 1, function(r) {
  k <- which(r)
  if (length(k)) k[1] else NA_integer_
})
members$return_week       <- ifelse(members$use_return_time, first_visit, NA_integer_)
members$return_event      <- ifelse(members$use_return_time,
                                    as.integer(!is.na(first_visit)), NA_integer_)
members$return_time_weeks <- ifelse(members$use_return_time,
                                    ifelse(is.na(first_visit), 4L, first_visit),
                                    NA_integer_)

# C: any visit in week 1; two consecutive weeks without a visit in weeks 1 to 4.
members$first_week_any <- as.integer(during[, 1] > 0)
members$two_zero_weeks <- as.integer(apply(during == 0, 1, function(z) any(z[-1] & z[-4])))

# Fixed member-level training/test split (about 80% / 20%), drawn within strata
# defined by condition, recruitment cohort, and completeness of weeks -4 to -1.
# No later attendance is used.
old_locale <- Sys.getlocale("LC_COLLATE")
invisible(Sys.setlocale("LC_COLLATE", "C"))
set.seed(5291)
strata <- interaction(members$exp_condition, members$cohort, complete.cases(pre),
                      drop = TRUE, lex.order = TRUE)
members$prediction_split <- "train"
for (rows in split(seq_len(nrow(members)), strata)) {
  n <- length(rows)
  if (n < 2) next
  n_test <- max(1L, min(n - 1L, round(0.2 * n)))
  members$prediction_split[rows[sample.int(n, n_test)]] <- "test"
}
invisible(Sys.setlocale("LC_COLLATE", old_locale))

saveRDS(members, members_file)
cat("Wrote", members_file, "with", nrow(members), "members and",
    ncol(members), "fields\n")

# 3. Sample sizes and the preprogram summary (Section 2.1, Appendix A) ----------
print(c(
  members         = nrow(members),
  basic_scheme    = sum(members$is_baseline),
  return_bonus_b  = sum(members$is_bonus_b),
  A1_sample       = sum(members$use_visit_prediction),
  B1_sample       = sum(members$use_persistence),
  B2_sample       = sum(members$use_return_time),
  C_sample        = sum(members$use_program_comparison),
  test_members    = sum(members$prediction_split == "test")
))

train <- members[members$use_visit_prediction & members$prediction_split == "train", ]
print(with(train, c(
  members                   = nrow(train),
  mean_weekly_visits        = mean(pre4_mean_visits),
  pct_absent_last_two_weeks = 100 * mean(pre4_trailing_zero_weeks >= 2),
  pct_absent_all_four_weeks = 100 * mean(pre4_trailing_zero_weeks == 4)
)))
