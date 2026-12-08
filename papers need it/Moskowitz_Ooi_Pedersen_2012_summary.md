# Moskowitz, Ooi & Pedersen (2012): Time series momentum

*Journal of Financial Economics* 104(2), 228-250. https://doi.org/10.1016/j.jfineco.2011.11.003

Summary written in our own words for assignment 2C. It is not a copy of the paper; read the original for exact numbers before quoting them on slides.

## Question
Does an asset's **own** past return predict its future return? This differs from cross-sectional momentum (Jegadeesh & Titman), which ranks assets *against each other*. Time series momentum (TSMOM) only looks at the sign of each asset's own past excess return.

## Data
- 58 liquid futures and forwards: equity index futures, government bond futures, currency forwards and commodity futures (the four asset classes).
- Daily data, mostly from 1965 (or when an instrument starts trading) to 2009. Returns are excess returns of rolled futures.

## Method and the equations the task uses

**Eq. (1): ex-ante volatility.** Exponentially weighted variance of daily returns, with weights (1 - delta) delta^i and delta chosen so the center of mass is 60 days; annualized with 261. The estimate known at t-1 scales the return at t, so the scaling uses only past information. (Task 2C simplifies it: mean set to 0, lambda = 60/61, sigma_1^2 = 0.)

**Eqs. (2)-(3): pooled predictive regressions.** Stack all instruments and months and regress

- r_t / sigma_{t-1} on r_{t-h} / sigma_{t-h-1}  (Eq. 2, return predicts return), and
- r_t / sigma_{t-1} on sign(r_{t-h})  (Eq. 3, only the sign predicts),

for lags h = 1 to 60 months, with standard errors clustered by time. Scaling by volatility makes returns comparable across very different assets (for example natural gas vs. a 2-year bond) and stops the most volatile ones from dominating the pooled slope.

**Eq. (5): the TSMOM strategy.** For each instrument, go long if its past 12-month excess return is positive and short if negative, sized at 40% / sigma_{t-1} (about 40% annual volatility per asset, so that the diversified portfolio runs at roughly 12%, comparable to other factors). Hold for one month and average over all available instruments.

## Main results
- **Continuation and reversal (Figure 1):** the t-statistics are positive and significant for the first 12 monthly lags: returns continue for about a year. At longer lags, beyond about 12 months, they turn partly negative: there is a partial reversal.
- **Robust across assets:** the 12-month look-back, 1-month holding strategy is profitable in essentially every one of the 58 instruments and in each asset class.
- **Diversified TSMOM:** high Sharpe ratio, little exposure to standard asset-pricing factors (market, bonds, commodities, size, value). It loads mainly on cross-sectional momentum, but that does not explain it: significant alpha remains.
- **Smile (Figure 4):** quarterly TSMOM returns plotted against the market are U-shaped. The strategy does best in extreme up **and** extreme down markets: it is short during long bear markets (for example 2008) and long during strong bull markets. So it acts as a hedge in crises.
- **Who trades it:** CFTC positioning data suggest that speculators follow the trend and profit from it, at the expense of hedgers.

## Interpretation by the authors
The pattern of continuation for up to a year followed by partial reversal fits behavioral theories: **initial under-reaction** to news (slow diffusion of information, anchoring), followed by **delayed over-reaction** (herding, feedback trading). It is hard to reconcile with rational models where expected returns are constant. The authors present this as evidence of predictability in prices.

## Why it matters for 2C
This is the benchmark. We replicate Eq. (1) for the volatility, Eqs. (2)-(3) and Figure 1 (Task 1), Eq. (5) (strategy 2) and Figure 4 (Task 5) on 17 U.S. industries, with the paper's sample (1985-2009) as a check.
