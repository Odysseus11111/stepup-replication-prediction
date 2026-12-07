# 01_replication.R
# Q1: replicates the Return Bonus b versus Basic Scheme contrast in Table 1 of
# Milkman et al. (2021) with a weighted regression that has member fixed effects
# and recruitment-cohort-by-week fixed effects.
# Run from the repository root:
#   Rscript code/01_replication.R data/table_A_weekly.rds \
#     "Planning, Reminders & Micro-Incentives to Exercise" \
#     "Bonus for Returning after Missed Workouts b"

library(data.table)
library(lfe)

args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 3L) {
  stop("Provide the Table A path and the exact Basic Scheme and Return Bonus b labels.")
}

data_path <- args[1L]
basic_label <- args[2L]
bonus_label <- args[3L]
stopifnot(basic_label != bonus_label)

weekly <- as.data.table(readRDS(data_path))

required <- c("participant_id", "cohort", "week", "exp_condition",
              "visits", "Lc", "Ngc")
missing <- setdiff(required, names(weekly))
if (length(missing)) {
  stop("Check the Table A field names. Missing: ", paste(missing, collapse = ", "))
}

analysis <- weekly[week %in% c(-52:-1, 1:4), ..required]
analysis[, exp_condition := as.character(exp_condition)]

labels <- sort(unique(analysis$exp_condition))
if (!all(c(basic_label, bonus_label) %in% labels)) {
  stop("Available condition labels:\n", paste(labels, collapse = "\n"))
}

stopifnot(
  !anyNA(analysis),
  uniqueN(analysis$exp_condition) == 54L,
  anyDuplicated(analysis, by = c("participant_id", "week")) == 0L,
  all(analysis$Lc > 0),
  all(analysis$Ngc > 0)
)

# Recompute member observation counts in the selected window.
analysis[, intervention := as.integer(week %in% 1:4)]
analysis[, observed_weeks := .N, by = participant_id]
analysis[, weight := Lc / (observed_weeks * Ngc)]

# Use short labels for the two target conditions and preserve every arm.
analysis[exp_condition == basic_label, exp_condition := "BasicReference"]
analysis[exp_condition == bonus_label, exp_condition := "ReturnBonusB"]
analysis[, exp_condition := relevel(factor(exp_condition), ref = "BasicReference")]
analysis[, participant_id := factor(participant_id)]
analysis[, cohort_week := interaction(cohort, week, drop = TRUE)]

fit <- felm(
  visits ~ exp_condition * intervention |
    participant_id + cohort_week | 0 | participant_id,
  data = analysis,
  weights = analysis$weight,
  exactDOF = TRUE
)

coef_table <- summary(fit)$coefficients
target <- intersect(
  c("exp_conditionReturnBonusB:intervention",
    "intervention:exp_conditionReturnBonusB"),
  rownames(coef_table)
)
stopifnot(length(target) == 1L)

estimate <- unname(coef_table[target, 1L])
se <- unname(coef_table[target, 2L])
ci <- estimate + qnorm(c(0.025, 0.975)) * se
p_value <- pchisq((estimate / se)^2, df = 1, lower.tail = FALSE)

comparison <- data.frame(
  Source = c("Original paper", "Our replication"),
  Estimate = c(0.266, estimate),
  SE = c(0.103, se),
  p_value = c(0.010, p_value)
)

print(comparison, digits = 7, row.names = FALSE)
print(setNames(ci, c("95% CI lower", "95% CI upper")), digits = 7)

# Scale for the estimate (Section 4.1): unweighted mean visits per week among
# Basic Scheme members during the four program weeks.
basic_mean <- weekly[exp_condition == basic_label & week %in% 1:4, mean(visits)]
cat(sprintf("Basic Scheme mean visits per week, weeks 1-4 (unweighted): %.4f\n", basic_mean))
cat(sprintf("Estimate as a share of that mean: %.1f%%\n", 100 * estimate / basic_mean))
