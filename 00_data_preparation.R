# 00_data_preparation.R
# Builds the member-level attendance measures and the fixed member-level
# train/test split from the original StepUp member-week file (pptdata.csv,
# available from the original authors' OSF repository; see data/README.md).
# Run from the repository root:  Rscript code/00_data_preparation.R

data_dir <- if (dir.exists("data")) "data" else file.path("..", "data")
weekly <- read.csv(file.path(data_dir, "pptdata.csv"), colClasses = c(cohort = "character"))
weekly <- weekly[order(weekly$participant_id, weekly$week, method = "radix"), ]
stopifnot(!anyDuplicated(weekly[c("participant_id", "week")]))
stopifnot(!anyNA(weekly[c("participant_id", "week", "visits", "Lc", "Ngc")]))

# Align observed visits by member and week; unobserved weeks remain NA.
members <- weekly[!duplicated(weekly$participant_id),
                  c("participant_id", "cohort", "exp_condition")]
weeks <- c(-4:-1, 1:8)
visits <- matrix(NA_real_, nrow(members), length(weeks))
observed <- weekly[weekly$week %in% weeks, ]
i <- match(observed$participant_id, members$participant_id)
j <- match(observed$week, weeks)
visits[cbind(i, j)] <- observed$visits

pre <- visits[, 1:4]
during <- visits[, 5:8]
followup <- visits[, 9:12]

members$pre4_mean_visits <- rowMeans(pre)
members$pre4_trailing_zero_weeks <- apply(pre, 1, function(x) {
  if (anyNA(x)) return(NA_integer_)
  sum(cumprod(rev(x) == 0))
})
members$during4_total_visits <- rowSums(during)
members$during4_active_weeks <- rowSums(during > 0)
members$post4_persistent <- as.integer(rowSums(followup > 0) >= 3)

# Split members within treatment, cohort, and preprogram completeness strata.
old_locale <- Sys.getlocale("LC_COLLATE")
invisible(Sys.setlocale("LC_COLLATE", "C"))
set.seed(5291)
group <- with(members, interaction(exp_condition, cohort, complete.cases(pre),
                                   drop = TRUE, lex.order = TRUE))
members$prediction_split <- "train"
for (rows in split(seq_len(nrow(members)), group)) {
  n <- length(rows)
  if (n < 2) next
  n_test <- max(1L, min(n - 1L, round(0.2 * n)))
  members$prediction_split[rows[sample.int(n, n_test)]] <- "test"
}
invisible(Sys.setlocale("LC_COLLATE", old_locale))

# Summarize preprogram attendance in the eligible Basic Scheme training sample.
basic <- "Planning, Reminders & Micro-Incentives to Exercise"
eligible <- members$exp_condition == basic & complete.cases(pre, during)
train <- members[eligible & members$prediction_split == "train", ]

with(train, c(
  members = nrow(train),
  mean_weekly_visits = mean(pre4_mean_visits),
  pct_absent_last_two_weeks = 100 * mean(pre4_trailing_zero_weeks >= 2),
  pct_absent_all_four_weeks = 100 * mean(pre4_trailing_zero_weeks == 4)
))
