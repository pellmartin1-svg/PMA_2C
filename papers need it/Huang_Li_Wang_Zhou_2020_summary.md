# Huang, Li, Wang & Zhou (2020): Time series momentum: Is it there?

*Journal of Financial Economics* 135(3), 774-794. https://doi.org/10.1016/j.jfineco.2019.08.004

Summary written in our own words for assignment 2C. It is not a copy of the paper; read the original for exact numbers before quoting them on slides.

## Question
Is the profit of TSMOM evidence that past returns **predict** future returns, or can it be explained by assets simply having **different average returns**?

## Data
The same 55 futures as Moskowitz, Ooi & Pedersen (2012): 24 commodities, 9 equity indexes, 13 government bonds and 9 currencies. In-sample 01/1985-12/2015; out-of-sample forecasts 01/2000-12/2015.

## Method and the equations the task uses

**Eq. (1): asset by asset.** For each asset, regress next month's return on its past 12-month return. Report the slope, the Newey-West t-statistic and R^2. Then compute the out-of-sample R^2_OS against the historical-mean forecast, using an expanding window.

**Eq. (7): why the pooled slope is biased.** The pooled OLS slope equals the true (within-asset) slope **plus** a term driven by the cross-sectional dispersion in asset means (Sharpe ratios after volatility scaling). An asset with a high mean tends to have both a high past return and a high future return, so even with zero predictability the pooled regression finds a positive slope. The bias grows with the dispersion of Sharpe ratios across assets.

**Eq. (12): fixed effects.** Subtract each asset's time-series mean from both the dependent variable and the predictor before pooling. This removes the mean-differences channel.

**Eq. (19): TSMOM without volatility scaling.** Equal-weighted sign(past 12-month return) x next return, averaged over assets.

**Eq. (20): time series history (TSH).** The same, but with the sign of the asset's **historical mean** return (from the start of the sample up to t). TSH needs no predictability at all: it simply goes long assets that have earned positive returns on average.

## Main results
- **Asset by asset:** only 8 of 55 slopes are significant at the 10% level (3 at 5%), and 17 are negative. The average in-sample R^2 is about 0.4%. Out of sample, 45 of 55 assets have a negative R^2_OS, and the average is about -0.7%. So there is little individual predictability.
- **Pooled regression over-rejects:** ANOVA, Welch, Kruskal-Wallis and bootstrap tests all reject equal means or Sharpe ratios across assets. With the mean differences removed (Eq. 12), the 12-month t-statistic falls from about 4.3 to about 3.4. Bootstrap critical values (wild and pairs bootstrap) are above the observed t-statistics, so the pooled evidence is not significant once the correct critical values are used.
- **TSMOM vs. TSH:** the two strategies perform almost the same. The average return difference is about 0.14% per month and not significant (p of about 0.19), and alpha differences are insignificant under both the Fama-French and the Asness-Moskowitz-Pedersen factor models.
- **Long vs. short legs:** the profits of both TSMOM and TSH come almost entirely from the **long leg**. The short legs earn returns and alphas indistinguishable from zero.
- **Simulation:** with a true slope of about 0.1 (close to the estimated slope of about 0.08), TSMOM and TSH cannot be told apart. TSMOM clearly beats TSH only if predictability is much stronger (a slope of 0.4).

## Interpretation by the authors
The evidence for TSMOM as **predictability** is weak. Its profit mostly comes from being long assets with high average returns, which a strategy that uses only the historical mean (TSH) also does. They do not claim that there is no predictability, only that a simple 12-month sign rule does not show it.

## Why it matters for 2C
This is the challenger. We replicate Eq. (1) and R^2_OS (Task 2), Eqs. (7) and (12) (Task 3), and strategies 3-4 with their long and short legs (Task 4). For U.S. industries, Sharpe ratios are much more similar than across futures, so Eq. (7) predicts a **smaller** bias than for futures. That is the comparison Task 3 asks for.
