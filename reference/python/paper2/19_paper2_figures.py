"""
19_paper2_figures.py -- Paper 2 phase F2: publication-grade figure set.

Regenerates all seven manuscript figures from committed artifacts and the
analysis dataset in one consistent style (Elsevier column geometry, two-hue
CVD-validated palette, recessive grids, no dual axes).

  paper2_fig1_menu_size          RQ1  rate + count by menu size (two panels)
  paper2_fig2_within_report      RQ2  within vs between odds ratios (forest)
  paper2_fig3_coadoption_heatmap RQ3  section lift matrix (diverging, mid=1)
  paper2_fig4_bundling           RQ3  peer lift + pair co-adoption (bars)
  paper2_fig5_heterogeneity      RQ4  splits + placebo (forest)
  paper2_fig6_center_portfolio   RQ5  portfolio styles vs center rate
  paper2_fig7_sensitivity        E2   ladder (dot plot + bars)

Palette: blue #3B6FB6, orange #E1701A (validated CVD-safe pair);
gray #8A8F98 is reference/de-emphasis only, never a series identity.
"""
import json
import numpy as np
import pandas as pd
from scipy import stats
import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
from matplotlib.colors import TwoSlopeNorm

BLUE, ORANGE, GRAY = "#3B6FB6", "#E1701A", "#8A8F98"
INK, MUTED = "#2B2F33", "#6B7075"

plt.rcParams.update({
    "figure.dpi": 200, "savefig.dpi": 400, "savefig.bbox": "tight",
    "font.family": "DejaVu Sans", "font.size": 8,
    "axes.titlesize": 8.5, "axes.labelsize": 8,
    "xtick.labelsize": 7.5, "ytick.labelsize": 7.5, "legend.fontsize": 7.5,
    "axes.spines.top": False, "axes.spines.right": False,
    "axes.edgecolor": MUTED, "axes.labelcolor": INK,
    "xtick.color": MUTED, "ytick.color": MUTED,
    "axes.grid": True, "grid.color": "#E3E5E8", "grid.linewidth": 0.5,
    "axes.axisbelow": True, "legend.frameon": False,
    "text.color": INK,
})

# Elsevier: single 90 mm, 1.5-col 140 mm, double 190 mm
SINGLE, MID, DOUBLE = 3.54, 5.51, 7.48

df = pd.read_csv("processed_data/analysis_recommendation_level.csv")
FIG = "outputs/figures"


def save(fig, name):
    fig.savefig(f"{FIG}/{name}.png")
    fig.savefig(f"{FIG}/{name}.pdf")
    plt.close(fig)
    print(f"saved {name}")


# ── Fig 1: menu size ──────────────────────────────────────────────────
assess = df.groupby("assessment_id").agg(
    n=("implemented", "size"), k=("implemented", "sum"),
    rate=("implemented", "mean"))
scal = pd.read_csv("outputs/tables/paper2_rq1_count_scaling.csv") \
    .set_index("metric")["value"]

# Sizes with at least 30 assessments plot individually; the sparse tail
# (16+) pools into one point at its mean size so small cells do not
# scribble noise over the flatness result.
ms = assess[assess.n.between(2, 30)].copy()
counts = ms.n.value_counts()
solid = sorted(s for s in counts.index if counts[s] >= 30 and s <= 15)
g = ms[ms.n.isin(solid)].groupby("n").agg(
    rate=("rate", "mean"), rse=("rate", "sem"),
    cnt=("k", "mean"), cse=("k", "sem"))
tail = ms[ms.n >= 16]
tail_x = tail.n.mean()
tail_row = dict(rate=tail.rate.mean(), rse=tail.rate.sem(),
                cnt=tail.k.mean(), cse=tail.k.sem())

fig, (ax1, ax2) = plt.subplots(1, 2, figsize=(DOUBLE, 2.9))
mean_rate = assess.rate.mean()
ax1.axhline(mean_rate, color=GRAY, ls=(0, (4, 3)), lw=0.9, zorder=1)
ax1.errorbar(g.index, g.rate, yerr=1.96 * g.rse, fmt="o-", ms=3.5,
             lw=1.4, color=BLUE, capsize=2, capthick=0.8, elinewidth=0.8,
             zorder=3)
ax1.errorbar([tail_x], [tail_row["rate"]], yerr=1.96 * tail_row["rse"],
             fmt="o", ms=3.5, color=BLUE, mfc="white", mew=1.2,
             capsize=2, capthick=0.8, elinewidth=0.8, zorder=3)
ax1.annotate("16+ pooled", xy=(tail_x, tail_row["rate"]),
             xytext=(0, -14), textcoords="offset points",
             ha="center", fontsize=6.5, color=MUTED)
ax1.annotate(f"dashed line: sample mean {mean_rate:.0%}",
             xy=(0.02, 0.95), xycoords="axes fraction",
             ha="left", fontsize=7, color=MUTED)
ax1.set_xlabel("Recommendations per report")
ax1.set_ylabel("Per-recommendation implementation rate")
ax1.set_ylim(0.30, 0.62)
ax1.set_xticks([2, 5, 8, 11, 14, 17])
ax1.set_title("(a) Adoption share is flat in menu size", loc="left")

x_fit = np.linspace(2, tail_x + 0.5, 50)
ax2.plot(x_fit, scal["intercept"] + scal["slope"] * x_fit,
         color=GRAY, ls=(0, (4, 3)), lw=0.9, zorder=1)
ax2.errorbar(g.index, g.cnt, yerr=1.96 * g.cse, fmt="s-", ms=3.5,
             lw=1.4, color=ORANGE, capsize=2, capthick=0.8, elinewidth=0.8,
             zorder=3)
ax2.errorbar([tail_x], [tail_row["cnt"]], yerr=1.96 * tail_row["cse"],
             fmt="s", ms=3.5, color=ORANGE, mfc="white", mew=1.2,
             capsize=2, capthick=0.8, elinewidth=0.8, zorder=3)
ax2.annotate(f"slope {scal['slope']:.2f} per item (r = {scal['r']:.2f})",
             xy=(0.04, 0.92), xycoords="axes fraction",
             fontsize=7, color=MUTED)
ax2.set_xlabel("Recommendations per report")
ax2.set_ylabel("Implemented recommendations")
ax2.set_xticks([2, 5, 8, 11, 14, 17])
ax2.set_title("(b) Implemented count scales linearly", loc="left")
fig.tight_layout(w_pad=2.5)
save(fig, "paper2_fig1_menu_size")

# ── Fig 2: within-report vs between-firm odds ratios (forest) ─────────
std = pd.read_csv("outputs/tables/paper2_rq2_standardized.csv")
clog = json.load(open("outputs/models/paper2_rq2_clogit.json"))["coefficients"]
m5 = json.load(open("outputs/models/M5.json"))["fe"]
m5pb = json.load(open("outputs/models/M5PB.json"))["fe"]

labels = ["Upfront cost", "Annual savings", "Payback", "Report position"]
keys = ["log_cost", "log_savings", "log_payback", "rec_order"]
sds = std.set_index("predictor")["sd"]

rows = []
for k in keys:
    c, s = clog[k]["coef"], clog[k]["se"]
    sd = sds[k]
    rows.append(dict(key=k, w_or=np.exp(c * sd),
                     w_lo=np.exp((c - 1.96 * s) * sd),
                     w_hi=np.exp((c + 1.96 * s) * sd)))
    bsrc = m5pb if k == "log_payback" else m5
    bc, bs = bsrc[k]
    rows[-1].update(b_or=np.exp(bc), b_lo=np.exp(bc - 1.96 * bs),
                    b_hi=np.exp(bc + 1.96 * bs))
fr = pd.DataFrame(rows)

fig, ax = plt.subplots(figsize=(SINGLE + 1.2, 2.8))
y = np.arange(len(fr))[::-1]
off = 0.17
ax.axvline(1, color=GRAY, lw=0.9, zorder=1)
ax.errorbar(fr.b_or, y + off, xerr=[fr.b_or - fr.b_lo, fr.b_hi - fr.b_or],
            fmt="D", ms=4.5, color=ORANGE, mfc="white", mew=1.3,
            elinewidth=1.1, capsize=0, label="Between firms (three-level model)",
            zorder=3)
ax.errorbar(fr.w_or, y - off, xerr=[fr.w_or - fr.w_lo, fr.w_hi - fr.w_or],
            fmt="o", ms=4.5, color=BLUE, elinewidth=1.1, capsize=0,
            label="Within report (conditional logit)", zorder=3)
ax.set_yticks(y)
ax.set_yticklabels(labels)
ax.set_xscale("log")
ax.set_xticks([0.6, 0.7, 0.8, 0.9, 1.0, 1.2])
ax.set_xticklabels(["0.6", "0.7", "0.8", "0.9", "1.0", "1.2"])
ax.xaxis.set_minor_locator(matplotlib.ticker.NullLocator())
ax.set_xlabel("Odds ratio per standard deviation (log scale)")
ax.grid(axis="y", visible=False)
ax.legend(loc="lower right", handletextpad=0.4)
fig.tight_layout()
save(fig, "paper2_fig2_within_report")

# ── Fig 3: co-adoption lift heatmap (diverging, midpoint 1) ───────────
co = pd.read_csv("processed_data/paper2_arc_cooccurrence.csv")
vol = pd.concat([co.groupby("section_a")["pairs"].sum(),
                 co.groupby("section_b")["pairs"].sum()], axis=1) \
    .fillna(0).sum(axis=1).sort_values(ascending=False)
top = vol.head(10).index.tolist()

M = pd.DataFrame(np.nan, index=top, columns=top)
for _, r in co.iterrows():
    if r.section_a in top and r.section_b in top:
        M.loc[r.section_a, r.section_b] = r.lift
        M.loc[r.section_b, r.section_a] = r.lift

import textwrap
short = {s: "\n".join(textwrap.wrap(s, 16)) for s in top}
fig, ax = plt.subplots(figsize=(MID, 4.4))
vmax = np.nanmax(M.values)
vmin = np.nanmin(M.values)
norm = TwoSlopeNorm(vmin=min(vmin, 0.85), vcenter=1.0, vmax=vmax)
im = ax.imshow(M.values, cmap="RdBu_r", norm=norm)
ax.set_xticks(range(len(top)))
ax.set_yticks(range(len(top)))
ax.set_xticklabels([short[s] for s in top], rotation=45, ha="right")
ax.set_yticklabels([short[s] for s in top])
ax.grid(False)
for i in range(len(top)):
    for j in range(len(top)):
        v = M.values[i, j]
        if not np.isnan(v):
            dark = abs(norm(v) - 0.5) > 0.32
            ax.text(j, i, f"{v:.2f}", ha="center", va="center",
                    fontsize=6.3, color="white" if dark else INK)
cb = fig.colorbar(im, ax=ax, shrink=0.75, pad=0.02)
cb.set_label("Co-adoption lift (1 = independence)", fontsize=7.5)
cb.outline.set_visible(False)
ax.set_title("Pairwise co-adoption lift, ten highest-volume sections",
             loc="left")
fig.tight_layout()
save(fig, "paper2_fig3_coadoption_heatmap")

# ── Fig 4: bundling bars ──────────────────────────────────────────────
b = pd.read_csv("outputs/tables/paper2_rq3_bundling.csv") \
    .set_index("metric")["value"]
pairs = pd.read_csv("processed_data/paper2_pairs.csv")
co_same = pairs[pairs.same_section == 1]["both_implemented"].mean()
co_diff = pairs[pairs.same_section == 0]["both_implemented"].mean()

fig, (ax1, ax2) = plt.subplots(1, 2, figsize=(DOUBLE, 2.8))
for ax, vals, cols, cats, ylab, title, ymax in (
    (ax1, [b["rate_no_peer_impl"], b["rate_peer_impl"]], [GRAY, BLUE],
     ["No same-section\npeer implemented", "Same-section\npeer implemented"],
     "Own implementation rate",
     "(a) Peer implementation lifts own by 34 points", 0.72),
    (ax2, [co_diff, co_same], [GRAY, BLUE],
     ["Cross-section\npair", "Same-section\npair"],
     "Pair jointly implemented",
     "(b) Same-section pairs co-implement more", 0.40),
):
    bars = ax.bar(cats, vals, color=cols, width=0.52, zorder=3)
    for bar, v in zip(bars, vals):
        ax.text(bar.get_x() + bar.get_width() / 2, v + ymax * 0.02,
                f"{v:.1%}", ha="center", fontsize=8, color=INK)
    ax.set_ylabel(ylab)
    ax.set_ylim(0, ymax)
    ax.set_title(title, loc="left")
    ax.grid(axis="x", visible=False)
fig.tight_layout(w_pad=2.5)
save(fig, "paper2_fig4_bundling")

# ── Fig 5: heterogeneity + placebo (forest) ───────────────────────────
het = json.load(open("outputs/models/paper2_rq4_heterogeneity.json"))["splits"]
plc = pd.read_csv("outputs/tables/paper2_rq4_placebo.csv")

items = [
    ("Same section (pooled FE)", 0.0350, 0.0029),
    ("Small firms (≤ 126 employees)", het["small_firm"]["coef"],
     het["small_firm"]["se"]),
    ("Large firms", het["large_firm"]["coef"], het["large_firm"]["se"]),
    ("High joint cost", het["high_joint_cost"]["coef"],
     het["high_joint_cost"]["se"]),
    ("Low joint cost", het["low_joint_cost"]["coef"],
     het["low_joint_cost"]["se"]),
    ("Placebo: related cross-section",
     float(plc.loc[plc.term == "related_crosssection", "coef"].iloc[0]),
     float(plc.loc[plc.term == "related_crosssection", "se"].iloc[0])),
]
fig, ax = plt.subplots(figsize=(SINGLE + 1.4, 2.9))
y = np.arange(len(items))[::-1]
ax.axvline(0, color=GRAY, lw=0.9, zorder=1)
for (lab, c, s), yi in zip(items, y):
    col = ORANGE if lab.startswith("Placebo") else BLUE
    ax.errorbar(c, yi, xerr=1.96 * s, fmt="o", ms=4.5, color=col,
                elinewidth=1.1, capsize=0, zorder=3)
ax.set_yticks(y)
ax.set_yticklabels([i[0] for i in items])
ax.set_xlabel("Same-section effect on joint implementation\n"
              "(assessment fixed effects, percentage points / 100)")
ax.grid(axis="y", visible=False)
fig.tight_layout()
save(fig, "paper2_fig5_heterogeneity")

# ── Fig 6: center portfolio styles ────────────────────────────────────
ct = pd.read_csv("outputs/tables/paper2_rq5_center_portfolio.csv") \
    .rename(columns={"center": "CENTER"})
rate = df.groupby("CENTER")["implemented"].mean().rename("impl_rate")
ct = ct.merge(rate, on="CENTER")

panels = [("mean_report_length", "Mean report length (recommendations)",
           "(a) Report length"),
          ("bundle_coherence", "Bundle coherence (section Herfindahl)",
           "(b) Bundle coherence"),
          ("ordering_entropy", "Ordering entropy (normalized)",
           "(c) Ordering consistency")]
fig, axes = plt.subplots(1, 3, figsize=(DOUBLE, 2.7), sharey=True)
for ax, (col, xlab, title) in zip(axes, panels):
    ax.scatter(ct[col], ct.impl_rate, s=np.sqrt(ct.n_assessments) * 2.6,
               color=BLUE, alpha=0.65, edgecolor="white", linewidth=0.6,
               zorder=3)
    rho = stats.spearmanr(ct[col], ct.impl_rate).statistic
    ax.annotate(f"Spearman ρ = {rho:.2f}", xy=(0.05, 0.92),
                xycoords="axes fraction", fontsize=7, color=MUTED)
    ax.set_xlabel(xlab)
    ax.set_title(title, loc="left")
axes[0].set_ylabel("Center implementation rate")
fig.tight_layout(w_pad=1.8)
save(fig, "paper2_fig6_center_portfolio")

# ── Fig 7: sensitivity ladder ─────────────────────────────────────────
sens = pd.read_csv("outputs/tables/paper2_rq_sensitivity.csv")
names = {"main": "Main (FY2010-22)", "full_hist": "Full history 1981-2022",
         "pending_N": "Pending as not implemented",
         "thresh_50": "Center threshold 50",
         "thresh_250": "Center threshold 250",
         "mfg_only": "Manufacturing only"}
sens["label"] = sens.variant.map(names)

fig, (ax1, ax2) = plt.subplots(1, 2, figsize=(DOUBLE, 2.9), sharey=True)
y = np.arange(len(sens))[::-1]
ax1.axvline(1, color=GRAY, lw=0.9, zorder=1)
ax1.scatter(sens.rq2_cost_OR, y, s=26, color=BLUE, zorder=3,
            label="Upfront cost")
ax1.scatter(sens.rq2_payback_OR, y, s=26, marker="s", color=ORANGE,
            zorder=3, label="Payback")
ax1.set_yticks(y)
ax1.set_yticklabels(sens.label)
ax1.set_xlim(0.45, 1.1)
ax1.set_xlabel("Within-report odds ratio (per log unit)")
ax1.set_title("(a) Conditional-logit economics", loc="left")
ax1.grid(axis="y", visible=False)
ax1.legend(loc="upper center", bbox_to_anchor=(0.62, 1.02),
           handletextpad=0.3)

ax2.barh(y, sens.rq3_lift, color=BLUE, height=0.5, zorder=3)
for yi, (lift, t) in zip(y, zip(sens.rq3_lift, sens.rq3_peer_t)):
    ax2.text(lift + 0.006, yi, f"t = {t:.0f}", va="center", fontsize=7,
             color=MUTED)
ax2.set_xlim(0, 0.43)
ax2.set_xlabel("Same-section peer lift (share of recommendations)")
ax2.set_title("(b) Bundling lift", loc="left")
ax2.grid(axis="y", visible=False)
fig.tight_layout(w_pad=1.5)
save(fig, "paper2_fig7_sensitivity")

print("\nAll 7 figures regenerated.")
