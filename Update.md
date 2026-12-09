# Update, 8 Dec 2026: checked against the task PDF

We checked `main.R` and the deck against the task (`2C_time_series_momentum.pdf`) line by line. Every task was already covered. We fixed one deviation from the task text, filled three small gaps and added four robustness checks. `main.R` runs end to end (about 45 s) and the deck compiles.

**What you need to do:** pull, run `Rscript main.R`, then compile the slides (`cd slides && pdflatex slides.tex && pdflatex slides.tex`). Re-read slides 7, 8, 9, 15 and 16, the ones with new text. There is one open item at the end.

## 1. Fix: task 3 predictor (numbers changed)

The task says the predictor is the 12-month return scaled by the volatility of the **previous** month, r(t-12,t) / σ(t-1). The code divided by σ(t), the same σ as the dependent variable. The fix is one line in task 3 and in the robustness block (`x = r12 / sig_lag`).

| Pooled 12-month slope, scaled | Before | After |
|---|---|---|
| As in MOP: slope (t) | 0.0169 (2.90) | **0.0177 (3.09)** |
| Industry means removed: slope (t) | 0.0165 (2.82) | **0.0173 (3.01)** |
| Between-industry share of the slope | 3.1% | 2.9% |
| t from 1940 / from 1950 | 2.3 / 2.0 | **2.6 / 2.2** |
| Industry means removed, from 1950 | 1.9 | **2.1** |

The evidence is slightly stronger, and the story is unchanged: the fixed effect barely matters, because industry Sharpe ratios are similar. These numbers are now LaTeX macros from `numbers.tex` rather than typed into the slides, so they update when the code is re-run. Slides affected: 7, 9, 15, main findings and A5.

Nothing else moved. The strategies, legs, task 1, task 5, the paper check values and the simulation are identical to the 3 Dec run.

## 2. Gaps filled (the task asked for these)

- **Task 3: "how different are the Sharpe ratios compared with the futures".** Slide 9 now says all 17 are positive (0.27 to 0.55, sd 0.07). We kept the Welch ANOVA, the same test HLWZ use, so the comparison is like for like (p ≈ 1).
  - Welch treats the industries as independent, but they are correlated at 0.71. So we added a **Wald test with Newey-West covariance** that accounts for this.
  - It also does not reject equal means: **W = 18.1, df 16, p = 0.32**.
  - The conclusion holds with the correct test.
- **Task 4: "how often does TSH go long each industry, and why".** New backup **A7** gives the share long for each industry (94–100%) and the last month TSH was short.
  - TSH is short only while an industry's historical mean is negative, which happened only after the 1929–32 crash.
  - 14 of 17 industries were long again by mid-1933; the last were Durables (Jun 1935), Transport (Mar 1938) and Clothing (May 1938).
  - Since 1938, TSH is identical to 1/N. Slide 10 says this.
- **Task 6, behavioural explanations.** Slide 15 now explains under-reaction and over-reaction and ties them to our lag tests (see 3).
  - Under-reaction: Barberis, Shleifer & Vishny 1998; Hong & Stein 1999.
  - Over-reaction: Daniel, Hirshleifer & Subrahmanyam 1998.
  - All three are cited in MOP.
- **Task 6, "stronger or weaker for futures, and why".** New **slide 16** gives three mechanisms: diversification, different means across assets, and crisis hedges. It works the diversification arithmetic with our own numbers:
  - A single-industry TSMOM strategy has an average Sharpe ratio of **0.33**, and the 17 strategies have an average correlation of **0.41**.
  - The formula SR × √(S / (1 + (S−1)ρ)) gives **0.49** for the portfolio; the actual is 0.50.
  - With uncorrelated assets, the same per-asset edge would give **1.36**, the size of MOP's Sharpe ratio. So futures should show stronger *profits*, not stronger *predictability*.

## 3. New checks (our additions, not asked for by the task)

| Check | Result | Where |
|---|---|---|
| **Joint lag tests.** 60 single t-stats give about 3 false positives at 5%, so we test blocks of lags together. | Lags 1–12: sum of slopes 0.216, t = 3.08, Wald p = 0.005. Lags 13–24: −0.103, t = −1.54, p = 0.048. Lags 25–60: p = 0.92. Clear continuation, partial reversal. | slide 7, A8 |
| **Task 2 from 1950.** Are Cars and Durables driven by the 1930s? | Cars stays significant (t = 1.88, 10%), Durables falls to 1.20. Fabricated Products becomes significantly *negative* (t = −1.87). The durable-goods story is weak after the 1930s. | slide 8, A1 |
| **Cost grid and break-even.** 0, 5, 10, 25 and 50 bp one-way, the same for every strategy. | TSMOM's Sharpe ratio: 0.50 gross, 0.47 at 10 bp, 0.43 at 25 bp, 0.37 at 50 bp. **It falls below TSH above 24 bp.** | slide 11, A3 |
| **Bias of the fixed-effects slope** (from our simulation) | Removing industry means biases the slope down by about 1/T ≈ −0.001, so the demeaned t is slightly conservative. | slide 19 |

## 4. Assumptions now labelled as ours

The task and the papers don't give these, so the deck now says they are our choices:
- **Cost levels (0–50 bp).** The papers report gross returns, and so do our main results. The course rule only requires the *same* costs for every strategy.
- **80/20 and 50/50 market/TSMOM mixes** (slide 17). These are illustrative fixed weights. Note that TSMOM runs at 34% volatility, so 20% of capital is about a third of the portfolio's risk.

## 5. Code clean-up

- Removed unused code: the `pl` table, `r_lag1`, `cmp_max`, the colour `green`, and the `patchwork` package, which was one less install for the graders.
- Added a guard so the drawdown function stops if a monthly return is ever ≤ −100%.
- New output files: `cost_grid.csv`, `lag_blocks.csv`, `single_tsmom.csv`, `tables/tab_long.tex`, `tables/tab_lags.tex`.
- `asset_by_asset.csv` has a new column `t_nw50`, and `long_share.csv` has `last_short_tsh`.

## 6. Deck changes, slide by slide

| Slide | Change |
|---|---|
| 7 (task 1) | joint lag tests; the 12-month t now 3.1 |
| 8 (task 2) | durable-goods bullet with the from-1950 check |
| 9 (task 3) | new numbers; Wald test; regression stated as r(t+1)/σ(t) on r(t-12,t)/σ(t-1) |
| 10 (task 4) | why TSH is always long |
| 11 (task 4) | cost grid and the 24 bp break-even |
| 14 (comparison) | equal-means row includes the Wald test |
| 15 (interpretation) | behavioural explanations with references; links to the lag tests |
| **16 (new)** | futures vs industries: three mechanisms and the diversification arithmetic |
| 17 (investor) | mixes labelled as our choice |
| 18 (limitations) | costs bullet rewritten; turnover ignores weight drift |
| 19 (simulation) | bias of the fixed-effects slope |
| 20 (main findings) | new task 3 numbers; the 1.36 vs 0.50 diversification point |
| A1 | column "NW t from 1950" |
| A3 | cost grid |
| A5 | regression note says σ(t-1) |
| **A7, A8 (new)** | TSH/TSMOM long share by industry; joint lag tests |

## 7. Open item (closed, see section 8)

- **HLWZ's futures Sharpe ratios for slide 9.** The task asks how different our industry Sharpe ratios are "compared with the futures in HLWZ". We currently compare test results (HLWZ reject equal means and equal Sharpe ratios; we don't). A direct comparison needs their per-asset Sharpe ratio range or sd from their summary-statistics table.
  - The HLWZ PDF isn't in the repo, and the online copies we tried were blocked.
  - Whoever has the paper: add something like "HLWZ futures: Sharpe ratios from X to Y (sd Z)" to the third bullet on slide 9.

## 8. Second update, 8 Dec: every number checked against the papers

With both PDFs now in `papers need it/`, we checked every paper number in the deck against the source. We deleted the two paper summaries and the folder README, so only the two PDFs remain:
- `MOP_tim_series_momentum.pdf` is the **SSRN version (Sept 2011)**, not the JFE print. The table numbers on our slides follow this version, and the slides now say so.
- `Times_series_is_still_there.pdf` is HLWZ (JFE 2020).

Rerunning `main.R` is not needed: no code or results changed. Only `slides.tex` and `slides.pdf` changed.

**Confirmed as on the slides:**
- **MOP:**
  - Table 6 pooled slope 0.019 (t = 3.57). This is a regression on raw returns, not scaled ones.
  - Four-factor alpha 1.58% per month.
  - Sharpe ratio above 1, 40% volatility target.
- **HLWZ:**
  - 8 of 55 slopes significant at 10%.
  - 45 of 55 negative OOS R², mean −0.67%, 3 significant.
  - Pooled t about 4 at h = 12 (Fig. 3).
  - TSM 0.39%/month (t = 4.73), TSM − TSH +0.14% (p = 0.19) (Table 10).
  - Welch tests reject equal means (p < 10⁻³) and equal Sharpe ratios (p < 10⁻⁵) (Table 3).
  - Eq. 7 and 12 match our formulas.

**Corrected:**
- **Slide 2:** "natural gas is ten times as volatile as 2-year bonds" was wrong. MOP's numbers give a ratio of about **50 times**.
- **Slide 2:** the data and strategy periods are now as in MOP, "data 1965–2009, strategies 1985–2009".

**Added:**
- **Slide 9 (closes the open item from section 7):**
  - HLWZ's 55 futures have Sharpe ratios from **−0.22 to 0.89, sd 0.27**, about 4 times our sd of 0.07.
  - 9 of the 55 have negative means; all 17 of ours are positive.
  - Computed from their Table 1 (mean / volatility). We checked the parse by reproducing each asset-class average.
- **Slide 14 (comparison table), three new rows:**
  - **Pooled t on the scaled 12-month return:** HLWZ 4.34 (Table 4), and 1.68 without scaling (Table 6). Ours: 3.09 scaled, 0.91 unscaled. The pattern is the same: scaling matters for the t-statistic in both data sets.
  - **TSH over the same window:** HLWZ 0.25%/month (t = 2.70), ours 0.68%/month (t = 3.01).
  - **Sharpe ratios / equal means:** the row now holds both ranges and both tests.
- **Slide 18 (limitations), new bullet "Size of the pooled t":**
  - HLWZ show that the month-clustered t over-rejects for futures: the bootstrap 5% critical value is 4.83, against their t of 4.34.
  - We did not bootstrap. Our simulation with industry-like data rejects 2.7% of the time at a nominal 2.5%, so the distortion looks small for industries.
- **Slide 15:** MOP also find the reversal strongest in the year right after the trend. The behavioural references are now marked "as cited in MOP (footnote 3)".
- **Slide 19:** the −1/T bias of the fixed-effects slope is now cited to Hjalmarsson (2010), the source HLWZ use.

**Section 7 is closed.** There are no open items.

## 9. Third update, 9 Dec: code checks, standard errors, and three additions

Branch `extras-vol-scaling`. `main.R` runs end to end (about 40 s). The deck `slides/slides_new.pdf` compiles with no new layout warnings.

**Nothing that was already there changed.** Every CSV and table from before is byte-identical. Only `numbers.tex` changed, and only because 14 new macros were added.

### 9.1 Matus's code check (`code check Matus/`) against `main.R`
Tasks 1, 2 and 4, the strategy table and the Sharpe ratios by period match. Four points to fix in his script:
- **Task 3 predictor:** it divides by σ(t). The task says σ(t−1). This is the same fix we made on 8 Dec.
- **Burn-in:** the first year of σ is not set to NA. The task says that year is burn-in only.
- **Task 5 market return:** `FF.M$Mkt.RF - FF.M$RF` subtracts RF twice, because `Mkt.RF` is already an excess return.
- **Standard errors:**
  - Task 5 uses plain OLS standard errors.
  - The mean t-stats in the performance table are plain t-stats.
  - His alphas use Newey–West with 6 lags.

### 9.2 Decisions on standard errors
- **Task 5 keeps Newey–West.** With plain OLS the market² term is "significant" (t = −2.3). With Newey–West it is not (t = −1.4). The coefficient is the same, −0.44.
  - OLS assumes every quarter is equally noisy. The fit depends on two Depression quarters: 1933-Q2 (market +91%, leverage 0.60) and 1932-Q3 (+78%).
  - The task gives no rule for task 5. Newey–West is the same choice we make everywhere else.
- **Lag lengths are not optimised; they are fixed:** 12 for monthly data, 2 for quarterly. Against the rule of thumb (6 lags) and the Newey–West (1994) automatic lag:
  - Tasks 4 and 5 and the performance table do not change.
  - The task 2 count of industries significant at 5% moves between 1 and 3, because Clths, Durbl and Cars sit near 1.96.
  - 12 lags is the natural minimum for a 12-month return, because consecutive months share 11 months of data.

### 9.3 Another group's code, same task, same data
Every number that matters matches ours, including the task 3 t-stats (3.091 and 3.007). Their Newey–West lags differ (6 and 4). They had three diagnostics we lacked. We added them below, computed in our own code.

### 9.4 Additions (beyond the task; the four task strategies are unchanged)
- **Vol scaling without the signal (new A11, slide 11 card):** TSH and 1/N scaled by 40%/σ like strategy 2.
  - Sharpe ratio **0.51** for both, against 0.50 for TSMOM.
  - TSMOM − scaled TSH = −4.2% a year (t = −1.02).
  - So strategy 2 beats strategy 3 because of the scaling, not the 12-month signal. Output: `output/vol_scaling.csv`.
- **HLWZ Eq. (16) (new A12, slide 16 card):** with no predictability, Pr(r(t−12,t) > 0) = Φ(√12 μ/σ). Checked in the JFE PDF.
  - Predicted long share **65%**, actual **66%**, correlation across industries **0.84**.
  - TSMOM's long/short pattern is what mean returns alone produce. Output: `output/prob_long.csv`.
- **Quadratic fit by period (new A13, slide 13 note, slide 15 row):**
  - MOP Table 3, Panel C: +1.99 (t = 3.88). Checked in the SSRN PDF.
  - Ours: −0.44 (t = −1.4) on the full sample, +0.58 (t = 0.2) in 1985–2009, +0.74 (t = 0.5) without 1932–33.
  - The only significant period is 2010–2026, with a negative sign: −2.78 (t = −1.99).
  - So "No smile in industries" stands, and the negative full-sample sign is a 1932–33 effect. Output: `output/smile_subsamples.csv`.

### 9.5 Deck changes (`slides_new.tex`)
- **Agenda:** backup is now A1–A13.
- **Slide 11 (task 4):** the card "Scaling levers up" becomes "Scaling, not the signal". It shows Sharpe 0.31 → 0.50, with scaled TSH and 1/N also at 0.51.
- **Slide 13 (task 5):**
  - The curvature tile now shows MOP's +1.99 (t = 3.88).
  - The source note states NW with 2 lags and the result without 1932–33.
- **Slide 15 (papers vs ours):** the quadratic row now has MOP's number and our 1985–2009 value. The source note cites MOP Table 3.
- **Slide 16 (task 6):** the HLWZ card now carries the Eq. (16) numbers (65% vs 66%).
- **New backup slides A11, A12, A13.**

`main.R`: the max-drawdown helper `dd()` moved up next to the other helpers, because the new task 4 block uses it.

**Not done:** the old deck `slides.tex` / `slides.pdf` is unchanged.
