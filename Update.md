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

## 7. Open item

- **HLWZ's futures Sharpe ratios for slide 9.** The task asks how different our industry Sharpe ratios are "compared with the futures in HLWZ". We currently compare test results (HLWZ reject equal means and equal Sharpe ratios; we don't). A direct comparison needs their per-asset Sharpe ratio range or sd from their summary-statistics table.
  - The HLWZ PDF isn't in the repo, and the online copies we tried were blocked.
  - Whoever has the paper: add something like "HLWZ futures: Sharpe ratios from X to Y (sd Z)" to the third bullet on slide 9.
