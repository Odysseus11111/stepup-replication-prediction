[README (1).md](https://github.com/user-attachments/files/35994143/README.1.md)
# Would They Have Come Anyway? Replication and Prediction of Gym Attendance in the StepUp Megastudy

When a gym member shows up after receiving a reward, how much of that visit is the reward's doing? This repository contains the code for our project on the StepUp megastudy (Milkman et al., 2021), in which 61,293 gym members were randomly assigned to four-week programs. We reproduce one published program effect and ask how well a member's own attendance history predicts what they do next.

## Research questions

| | Question | Code |
| --- | --- | --- |
| **Q1** | Does a bonus for returning after a missed workout (Return Bonus b) increase weekly attendance relative to the Basic Scheme? | `01_replication.R` |
| **Q2** | Does recent absence improve predictions of visits during the program beyond past attendance? (Analysis A1) | `02_A1_visit_prediction.Rmd`, `03_A1_sensitivity.R` |
| **Q3** | Can attendance during the program identify members who keep attending after it ends? (Analysis B1) | `04_B1_continued_attendance.R` |
| | Return timing among lapsed members (B2) and alternative outcomes for the bonus (C) | `05_B2_C_supplementary.ipynb` |

## Repository structure

```
.
├── README.md
├── code/
│   ├── 00_data_preparation.R          # builds both data tables from pptdata.csv
│   ├── 01_replication.R               # Q1: replication of the published contrast
│   ├── 02_A1_visit_prediction.Rmd     # Q2: Poisson and negative binomial models
│   ├── 03_A1_sensitivity.R            # Q2: baseline checks, RMSE, benchmark
│   ├── 04_B1_continued_attendance.R   # Q3: logistic models and all B1 checks
│   ├── 05_B2_C_supplementary.ipynb    # B2 return timing and C alternative outcomes
│   ├── 06_figures.py                  # Figures 1, 2, and A1
│   ├── load_data.R                    # helper that loads the data for each analysis
│   └── rds_reader.py                  # reads .rds files for 06_figures.py
├── data/
│   └── README.md                      # where to get the data and what each variable means
└── results/                           # output written by the scripts
```

## Data

The data are not included. Download `pptdata.csv`, the member-week file released by the study authors, into `data/` and run `00_data_preparation.R` first; it builds the two tables that every other script reads. See [`data/README.md`](data/README.md) for the download link and what each variable means.

## Requirements

- **R** 3.6 or later, with the packages `data.table`, `lfe`, `MASS`, `glmnet`, `survival`, `sandwich`, and `rmarkdown` (`splines` ships with R)
- **Jupyter** with the R kernel (`IRkernel`) for the notebook
- **Python 3** with `numpy`, `pandas`, and `matplotlib` for the figures
- At least 8 GB of RAM for `01_replication.R`, which fits a fixed-effects model to about 3 million member-weeks

## How to run

Run each command from the repository root, in this order, after placing `pptdata.csv` in `data/`:

```bash
# Data: builds data/table_A_weekly.rds and data/table_B_members.rds
Rscript code/00_data_preparation.R

# Q1: replication
Rscript code/01_replication.R data/table_A_weekly.rds \
  "Planning, Reminders & Micro-Incentives to Exercise" \
  "Bonus for Returning after Missed Workouts b"

# Q2: in-program attendance and its sensitivity checks
Rscript -e 'rmarkdown::render("code/02_A1_visit_prediction.Rmd", output_dir = "results")'
Rscript code/03_A1_sensitivity.R

# Q3: continued attendance (all three parts)
Rscript code/04_B1_continued_attendance.R data results/B1

# B2 and C: open the notebook in Jupyter, or run it from the command line
jupyter nbconvert --to notebook --execute code/05_B2_C_supplementary.ipynb --output-dir results

# Figures
python code/06_figures.py
```

`00_data_preparation.R` must run first. If `pptdata.csv` is not in `data/` but `table_A_weekly.rds` is, it builds the member table from the member-week table. All random steps use fixed seeds.

## Checks

We ran the whole sequence once in a fresh copy of this repository (R 4.5.3). Starting from the member-week table, `00_data_preparation.R` reproduced our member table exactly, including the training/test split, and the analysis scripts then ran in the order above and reproduced the tables and figures in the paper. The conversion from `pptdata.csv` was tested on a CSV export of the member-week table, because the original download was not part of that check. The notebook's code was run as a script there.

## Where each result appears in the paper

| Script | Paper |
| --- | --- |
| `00_data_preparation.R` | Section 2.1, Appendix A |
| `01_replication.R` | Section 3.1.1, Table 2, Section 4.1 (scale of the estimate) |
| `02_A1_visit_prediction.Rmd` | Section 3.1.3, Table 3 |
| `03_A1_sensitivity.R` | Table 3 (RMSE and benchmark), Section 3.2.2, Table 6 |
| `04_B1_continued_attendance.R` | Sections 3.1.4 and 3.2.3, Tables 4, 7, and 8, Appendix B |
| `05_B2_C_supplementary.ipynb` | Sections 3.1.5 and 3.2.1, Table 5, Appendix C |
| `06_figures.py` | Figures 1, 2, and A1 |

## References

- Milkman, K. L., et al. (2021). Megastudies improve the impact of applied behavioural science. *Nature*, 600, 478–483.
- Gordon, B. R., Zettelmeyer, F., Bhargava, N., & Chapsky, D. (2019). A comparison of approaches to advertising measurement: Evidence from big field experiments at Facebook. *Marketing Science*, 38(2), 193–225.
