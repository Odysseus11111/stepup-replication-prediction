"""06_figures.py
Draws Figures 1, 2, and A1 of the paper from data/table_B_members.rds.

Run from the repository root:  python code/06_figures.py
Requires numpy, pandas, and matplotlib. The .rds file is read with the small
reader in code/rds_reader.py, so R is not needed for this step.
Figures are written to results/figures/.
"""
import os
import sys

import numpy as np
import matplotlib

matplotlib.use("Agg")
import matplotlib.pyplot as plt  # noqa: E402

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from rds_reader import read_rds_dataframe  # noqa: E402

BASE = "." if os.path.isdir("data") else ".."
DATA = os.path.join(BASE, "data", "table_B_members.rds")
OUT = os.path.join(BASE, "results", "figures")
BLUE, TEXT, TEXT2, GRID = "#257de0", "#191919", "#666666", "#e5e5e5"
plt.rcParams.update({"font.family": "DejaVu Sans", "font.size": 9, "axes.edgecolor": TEXT2,
                     "axes.labelcolor": TEXT, "xtick.color": TEXT2, "ytick.color": TEXT2,
                     "axes.spines.top": False, "axes.spines.right": False})


def style(ax):
    ax.yaxis.grid(True, color=GRID, lw=0.6, zorder=0)
    ax.tick_params(length=0)


def figure_1(b):
    """Recent absence before the program, A1 training members."""
    v = b[(b["use_visit_prediction"] == True) & (b["prediction_split"].astype(str) == "train")]  # noqa: E712
    z = v["pre4_trailing_zero_weeks"].astype(int).value_counts().reindex(range(5), fill_value=0)
    fig, ax = plt.subplots(figsize=(5.2, 2.7))
    ax.bar(z.index, z.values, width=0.6, color=BLUE, zorder=3)
    for k, n in z.items():
        ax.text(k, n + 25, f"{n:,}\n({100 * n / z.sum():.1f}%)", ha="center", va="bottom", fontsize=8, color=TEXT)
    ax.set_xticks(range(5))
    ax.set_xlabel("Consecutive weeks without a visit before the program (recent absence)")
    ax.set_ylabel("Members")
    ax.set_ylim(0, z.max() * 1.28)
    style(ax)
    fig.tight_layout()
    fig.savefig(os.path.join(OUT, "fig1_recent_absence.pdf"))
    plt.close(fig)
    return z


def figure_2(b):
    """Kaplan-Meier cumulative return with log-scale CIs (R survfit default)."""
    r = b[b["use_return_time"] == True]  # noqa: E712
    t = r["return_time_weeks"].to_numpy(int)
    e = r["return_event"].to_numpy(int)
    surv, var_sum, rows = 1.0, 0.0, []
    for w in range(1, 5):
        at_risk = np.sum(t >= w)
        d = np.sum((t == w) & (e == 1))
        surv *= 1 - d / at_risk
        var_sum += d / (at_risk * (at_risk - d))
        se_log = np.sqrt(var_sum)
        lo_s, hi_s = surv * np.exp(-1.96 * se_log), min(1.0, surv * np.exp(1.96 * se_log))
        rows.append((w, 100 * (1 - surv), 100 * (1 - hi_s), 100 * (1 - lo_s)))
    weeks = np.array([0, 1, 2, 3, 4, 4.3])
    est = np.array([0] + [x[1] for x in rows] + [rows[-1][1]])
    lo = np.array([0] + [x[2] for x in rows] + [rows[-1][2]])
    hi = np.array([0] + [x[3] for x in rows] + [rows[-1][3]])
    fig, ax = plt.subplots(figsize=(5.2, 2.7))
    ax.fill_between(weeks, lo, hi, step="post", color=BLUE, alpha=0.28, lw=0, zorder=2)
    ax.step(weeks, est, where="post", color=BLUE, lw=1.6, zorder=3)
    ax.plot(weeks[1:5], est[1:5], "o", ms=4.5, color=BLUE, mec="white", mew=1, zorder=4)
    for w, value in zip(weeks[1:5], est[1:5]):
        ax.text(w, value + 2.2, f"{value:.1f}%", ha="center", va="bottom", fontsize=8, color=TEXT)
    ax.set_xlim(0, 4.4)
    ax.set_xticks(range(5))
    ax.set_ylim(0, 55)
    ax.set_xlabel("Intervention week")
    ax.set_ylabel("Cumulative return (%)")
    style(ax)
    fig.tight_layout()
    fig.savefig(os.path.join(OUT, "fig2_return_timing.pdf"))
    plt.close(fig)
    return rows


def figure_a1(b):
    """Average weekly pre-program visits, A1 training members."""
    v = b[(b["use_visit_prediction"] == True) & (b["prediction_split"].astype(str) == "train")]  # noqa: E712
    x = v["pre4_mean_visits"].to_numpy(float)
    fig, ax = plt.subplots(figsize=(5.2, 2.7))
    ax.hist(x, bins=np.arange(-0.125, x.max() + 0.25, 0.25), color=BLUE, edgecolor="white", linewidth=0.6, zorder=3)
    ax.axvline(x.mean(), color=TEXT, ls="--", lw=1.1, zorder=4)
    ax.text(x.mean() + 0.1, ax.get_ylim()[1] * 0.92, f"Mean {x.mean():.2f}", color=TEXT, fontsize=8, va="top")
    ax.set_xlabel("Average weekly visits, weeks −4 to −1")
    ax.set_ylabel("Members")
    style(ax)
    fig.tight_layout()
    fig.savefig(os.path.join(OUT, "figA1_pre_program_mean.pdf"))
    plt.close(fig)
    return x.mean()


if __name__ == "__main__":
    os.makedirs(OUT, exist_ok=True)
    members = read_rds_dataframe(DATA)
    print("Figure 1 counts by recent absence:", figure_1(members).to_dict())
    for w, est, lo, hi in figure_2(members):
        print(f"Figure 2 week {w}: {est:.2f}% (95% CI {lo:.2f}-{hi:.2f})")
    print(f"Figure A1 mean weekly visits: {figure_a1(members):.2f}")
    print("Figures saved in", os.path.abspath(OUT))
