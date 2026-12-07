[data_README.md](https://github.com/user-attachments/files/35994188/data_README.md)
# Data

The data files are **not included** in this repository. Download `pptdata.csv` from the authors' repository on the Open Science Framework (link below) into this folder, then run `Rscript code/00_data_preparation.R` from the repository root. It creates the two tables below, which the analysis scripts read:

| File | Contents | Used by |
| --- | --- | --- |
| `table_A_weekly.rds` | Created by `00_data_preparation.R`. One row per member and study week, with the full attendance history and the original authors' analysis fields (including the weighting factors `Lc` and `Ngc`) | `01_replication.R`, `04_B1_continued_attendance.R` |
| `table_B_members.rds` | Created by `00_data_preparation.R`. One row per member, with weekly counts for weeks −4 to 8, derived attendance measures, sample flags for each analysis, and the fixed training/test assignment | all other scripts |
| `pptdata.csv` | The original member-week file released by the study authors (download it) | `00_data_preparation.R` only |

`00_data_preparation.R` builds both tables from the StepUp member-week data released by Milkman et al. (2021) in the authors' repository on the Open Science Framework: <https://osf.io/9av87/?view_only=8bb9282111c24f81a19c2237e7d7eba3>.

## Time windows

- Weeks −4 to −1: before the program (there is no week 0)
- Weeks 1 to 4: the four-week program
- Weeks 5 to 8: the four weeks after the program

## Key variables in `table_B_members.rds`

| Variable | Meaning |
| --- | --- |
| `participant_id`, `exp_condition`, `cohort` | Member ID, assigned condition, and recruitment cohort |
| `visits_pre4` … `visits_pre1`, `visits_w1` … `visits_w8` | Attendance days in each week; `NA` means the week was not recorded, and `0` means no visit |
| `pre4_mean_visits` | Average weekly visits in weeks −4 to −1 |
| `pre4_trailing_zero_weeks` | Consecutive weeks without a visit at the end of weeks −4 to −1 (0–4; 4 means no visit in any of the four weeks) |
| `during4_total_visits`, `during4_active_weeks`, `during4_trailing_zero_weeks` | Total visits, weeks with at least one visit, and the final run of absent weeks during weeks 1–4 |
| `post4_persistent` | 1 if the member visited in at least three of weeks 5–8 |
| `return_week`, `return_time_weeks`, `return_event` | First return during weeks 1–4 among members with no visit in weeks −2 and −1; `return_event = 0` with `return_time_weeks = 4` means no return within four weeks |
| `first_week_any`, `two_zero_weeks` | Any visit in week 1; two consecutive weeks without a visit during weeks 1–4 |
| `is_baseline`, `is_bonus_b` | Basic Scheme and Return Bonus b indicators |
| `use_visit_prediction`, `use_persistence`, `use_return_time`, `use_program_comparison` | Sample flags for analyses A1, B1, B2, and C |
| `prediction_split` | Fixed member-level assignment to `train` or `test` (about 80% / 20%) |

## Processing

- Every field is read as text, the exported row index is dropped, numeric fields are converted, and rows are sorted by member and week.
- The script stops if a member-week appears twice, if a key field is missing, or if a member has more than one condition or treatment code.
- The original attendance counts were kept, including weekly counts of 8.
- Missing weeks were kept as `NA` and were not treated as zero attendance.
- The training/test split is fixed by member (seed 5291) and drawn within strata defined by condition, recruitment cohort, and completeness of weeks −4 to −1; it uses no later attendance.
