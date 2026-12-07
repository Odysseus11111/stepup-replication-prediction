# load_data.R
# Helper that reads the two team tables and selects the members and fields
# used by each analysis. Run part 0 first, then the part for your analysis,
# or run the whole file to create every data object.

# 0. Read the two tables ----
folder <- if (dir.exists("data")) "data" else file.path("..", "data")
table_A <- readRDS(file.path(folder, "table_A_weekly.rds"))
table_B <- readRDS(file.path(folder, "table_B_members.rds"))

# 1. Replication of the original result ----
replication_data <- table_A

# 2. Predicting visits during the four-week program (A1) ----
visit_data <- table_B[table_B$use_visit_prediction,
  c("participant_id", "cohort", "pre4_mean_visits", "pre4_trailing_zero_weeks",
    "during4_total_visits", "prediction_split")]
visit_train <- visit_data[visit_data$prediction_split == "train", ]
visit_test <- visit_data[visit_data$prediction_split == "test", ]

# 3. Predicting continued attendance after the program (B1) ----
persistence_data <- table_B[table_B$use_persistence,
  c("participant_id", "exp_condition", "cohort", "is_baseline",
    "during4_total_visits", "during4_active_weeks", "during4_trailing_zero_weeks",
    "post4_persistent", "prediction_split")]
persistence_train <- persistence_data[persistence_data$prediction_split == "train", ]
persistence_test <- persistence_data[persistence_data$prediction_split == "test", ]

# 4. Return timing among lapsed members (B2) ----
return_data <- table_B[table_B$use_return_time,
  c("participant_id", "exp_condition", "cohort", "pre4_mean_visits",
    "return_week", "return_time_weeks", "return_event")]

# 5. Basic Scheme versus Return Bonus b comparison (C) ----
comparison_data <- table_B[table_B$use_program_comparison,
  c("participant_id", "exp_condition", "cohort", "is_bonus_b",
    "first_week_any", "two_zero_weeks")]
