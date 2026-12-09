# Assignment 2C  - Time series momentum
# Portfolio Management - Applications, winter 2026/27
# Jacopo Burigana, Matus Holzmann, Martin Pell
#
# One script, base R only: no packages to install.
# Put 2026wt_2C.RData in the working directory and run the script from start to end.
# 2026wt_2C.RData (provided by instructors) contains data from Ken French’s data
# library (CRSP database 202609) in four data tables, with returns in percent:
#   IND.M and IND.D: monthly and daily value-weighted returns of the 17 industry portfolios;
#   FF.M: monthly Mkt.RF, SMB, HML, RF, and Mom (from 01/1927);
#   FF.D: daily Mkt.RF, SMB, HML, and RF.


## -----------------------------------------------------------------------------
## Check, install and load libraries
rm(list=ls())

packages <- c(
  "moments", "xts", "sandwich", "lmtest"
)

missing_packages <- packages[!(packages %in% installed.packages()[, "Package"])]

if (length(missing_packages) > 0) {
  install.packages(missing_packages, repos = "https://cloud.r-project.org")
}

invisible(lapply(packages, library, character.only = TRUE))

## Load data
if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()) {
  setwd(dirname(rstudioapi::getActiveDocumentContext()$path))
}
getwd()

load("2026wt_2C.RData")



## -----------------------------------------------------------------------------
## 1. Data
# Compute excess returns by subtracting RF. Use the longest sample available.
# The first year of daily data serves only as a burn-in period for the volatility estimates.

# --- First, transform returns from % to decimals: ---
FF.D <- data.frame(date = FF.D$date, FF.D[, -1]/100)
FF.M <- data.frame(date = FF.M$date, FF.M[, -1]/100)

IND.D <- data.frame(date = IND.D$date, IND.D[, -1]/100)
IND.M <- data.frame(date = IND.M$date, IND.M[, -1]/100)

# --- done for all 4 data sets ---

# --- compute excess returns: ---
IND.D_excess <- data.frame(date = IND.D$date, IND.D[, -1] - FF.D$RF)
IND.M_excess <- data.frame(date = IND.M$date, IND.M[, -1] - FF.M$RF)

## --- Data check ---
summary(IND.D)
summary(IND.M)

summary(IND.D_excess)
summary(IND.M_excess)

# --- sample: 07/1926 - 09/2026 ---
range(IND.D_excess$date)
range(IND.M_excess$date)

# --- frequency: daily and monthly ---

# --- number of observations ---
nrow(IND.D_excess) # 26,338
nrow(IND.M_excess) # 1,203

# --- missing values: ---
sum(is.na(IND.D_excess)) # no NAs
sum(is.na(IND.M_excess)) # no NAs

# --- summary statistics (mean return, volatility, minimum, maximum, skewness): ---
IND.D_excess_stats <- data.frame(
  mean = round(colMeans(IND.D_excess[-1]) * 100, digits = 4),        # in %
  vol = round(apply(IND.D_excess[, -1], 2, sd) * 100, digits = 4),   # in %
  min = apply(IND.D_excess[, -1], 2, min) * 100,                     # in %
  max = apply(IND.D_excess[, -1], 2, max) * 100,                     # in %
  skewness = round(apply(IND.D_excess[, -1], 2, FUN = function(x) moments::skewness(x)), digits = 2)
)
IND.D_excess_stats
t(IND.D_excess_stats)

IND.M_excess_stats <- data.frame(
  mean = round(colMeans(IND.M_excess[-1]) * 100, digits = 4),        # in %
  vol = round(apply(IND.M_excess[, -1], 2, sd) * 100, digits = 4),   # in %
  min = apply(IND.M_excess[, -1], 2, min) * 100,                     # in %
  max = apply(IND.M_excess[, -1], 2, max) * 100,                     # in %
  skewness = round(apply(IND.M_excess[, -1], 2, FUN = function(x) moments::skewness(x)), digits = 2)
)
IND.M_excess_stats
t(IND.M_excess_stats)

# --- time series plot: ---
# cumulative total returns over time (risk-free rate added back), log scale
industries <- colnames(IND.D_excess)[-1]
industries

# Daily returns:
cum_ret_d <- function(x) {
  ret <- ifelse(is.na(IND.D_excess[[x]]), 0, IND.D_excess[[x]])
  cumprod(1 + FF.D$RF + ret) # growth of $1
}

all_cum_d <- sapply(industries, cum_ret_d)

plot(IND.D_excess$date, all_cum_d[, 1], type = "l", log = "y",
     ylim = range(all_cum_d, na.rm = TRUE), col = 1, lwd = 1.5, xlab = "",
  ylab = "cumulative total return (log scale)", 
  main = "Cumulative Returns of the 17 Industries (Daily)")
for (i in 2:ncol(all_cum_d)) {
  lines(IND.D_excess$date, all_cum_d[, i], col = i, lwd = 1.5)
}
legend("topleft", legend = industries, col = seq_along(industries), lwd = 1.5, cex = 0.5, ncol = 3)

# Monthly returns:
cum_ret_m <- function(x) {
  ret <- ifelse(is.na(IND.M_excess[[x]]), 0, IND.M_excess[[x]])
  cumprod(1 + FF.M$RF + ret) # growth of $1
}

all_cum_m <- sapply(industries, cum_ret_m)

plot(IND.M_excess$date, all_cum_m[, 1], type = "l", log = "y",  
     ylim = range(all_cum_m, na.rm = TRUE), col = 1, lwd = 1.5, xlab = "",
  ylab = "cumulative total return (log scale)",
  main = "Cumulative Returns of the 17 Industries (Monthly)")
for (i in 2:ncol(all_cum_m)) {
  lines(IND.M_excess$date, all_cum_m[, i], col = i, lwd = 1.5)
}
legend("topleft", legend = industries, col = seq_along(industries), lwd = 1.5, cex = 0.5, ncol = 3)

# --- histogram: ---

# Daily excess returns:
par(mfrow = c(3, 3))
# plot first 9 industries
for (i in 2:10) {
  hist(IND.D_excess[, i], breaks = "Sturges", main = industries[i-1])
}

# plot last 8 industries
for (i in 11:ncol(IND.D_excess)) {
  hist(IND.D_excess[, i], breaks = "Sturges", main = industries[i-1])
}
par(mfrow = c(1,1))
# Huge amount of observations and thus outliers make the histograms look not normal,
# two bars in the middle around 0, otherwise huge outliers.

# Monthly excess returns:
par(mfrow = c(3,3))
# plot first 9 industries
for (i in 2:10) {
  hist(IND.M_excess[, i], breaks = "Sturges", main = industries[i-1])
}

# plot last 8 industries
for (i in 11:ncol(IND.D_excess)) {
  hist(IND.M_excess[, i], breaks = "Sturges", main = industries[i-1])
}
# Clustered around 0, generally right skewed with fat tails - matches the theory.
# Durbl, Steel, Cars: very right-skewed, huge monthly return of 80%.
par(mfrow = c(1,1))

# handling outliers: winsorization at 99% level an option or keep as it is - it's real historical data


## -----------------------------------------------------------------------------
## 2. Definitions

## --- Volatility: ---
# Equation (1) from Moskowitz et al. (2012)
# done for each industry s (daily excess returns)
# initial function for Equation(1):
daily_var <- function(s, lambda = 60/61){
  n <- length(s)
  var_t <- numeric(n)
  var_t[1] <- 0
  for (i in 2:n) {
    var_t[i] <- lambda * var_t[i-1] + (1-lambda) * s[i]^2
  }
  var_t
}

# initialize IND.D_var data frame for storing the variance for each industry
IND.D_var <- as.data.frame(matrix(, nrow = nrow(IND.D_excess), ncol = ncol(IND.D_excess)))
IND.D_var[, 1] <- IND.D_excess$date
colnames(IND.D_var) <- colnames(IND.D_excess)

# calculate daily var for everr industry:
IND.D_var[, 2:ncol(IND.D_var)] <- apply(IND.D_excess[, -1], 2, FUN = daily_var)

#for (j in 2:ncol(IND.D_var)) {
#  IND.D_var[, j] <- daily_var(IND.D_excess[, j])
#}

# Annualized volatility:
# taking last variance each month:
# transform to xts object first
dates <- IND.D_var$date
IND.D_var_xts <- as.xts(IND.D_var[, -1], order.by = as.Date(IND.D_var$date))

# calculate annual volatility according to the task:
IND.M_vol_annual <- sqrt(apply.monthly(IND.D_var_xts, last) * 261)


## --- Returns: ---
# Monthly excess return in IND.M_excess

# Cumulative (compounded) excess return over the 12 months up to the end of month t:
# Helper to compute the 12-month compounded excess return for one vector
roll_12m_excess <- function(x) {
  n <- length(x)
  out <- rep(NA_real_, n)
  if (n >= 12) {
    for (t in 12:n) {
      out[t] <- prod(1 + x[(t - 11):t], na.rm = FALSE) - 1
    }
  }
  out
}

# 12-month compounded excess return up to the end of month t: r^s_{t-12, t}
IND.M_excess_12m <- data.frame(
  date = IND.M_excess$date,
  lapply(IND.M_excess[, -1], roll_12m_excess),
  check.names = FALSE
)

# Expanding mean monthly excess return from start of sample up to month t: r_bar^s_t
IND.M_mean_hist <- data.frame(
  date = IND.M_excess$date,
  lapply(IND.M_excess[, -1], function(x) cumsum(x) / seq_along(x)),
  check.names = FALSE
)


## --- Regressions: ---
# pooled regressions from Equations (2) and (3) in Moskowitz et al. (2012) for lags h = 1,..., 60:
dates_m <- IND.M_excess$date
ret_mat <- as.matrix(IND.M_excess[, -1])
vol_mat <- as.matrix(IND.M_vol_annual); rownames(vol_mat) <- rownames(ret_mat)

T_len <- nrow(ret_mat)
S_len <- ncol(ret_mat)

# Scaled monthly return: r^s_t / sigma^s_{t-1} (NA at t = 1)
scaled_ret <- matrix(NA_real_, nrow = T_len, ncol = S_len, dimnames = list(NULL, industries))
scaled_ret[2:T_len, ] <- ret_mat[2:T_len, ] / vol_mat[1:(T_len - 1), ]

# Storage for lag-by-lag results (h = 1..60)
eq2_res <- data.frame(
  lag = 1:60,
  alpha = NA_real_, se_alpha = NA_real_, t_alpha = NA_real_,
  beta  = NA_real_, se_beta  = NA_real_, t_beta  = NA_real_,
  n_obs = NA_integer_
)

eq3_res <- data.frame(
  lag = 1:60,
  alpha = NA_real_, se_alpha = NA_real_, t_alpha = NA_real_,
  beta  = NA_real_, se_beta  = NA_real_, t_beta  = NA_real_,
  n_obs = NA_integer_
)

for (h in 1:60) {
  # Valid t must satisfy: t - h - 1 >= 1 and t >= 2  =>  t >= h + 2
  t_idx <- (h + 2):T_len
  
  y_sub      <- scaled_ret[t_idx, , drop = FALSE]
  x_eq2_sub  <- ret_mat[t_idx - h, , drop = FALSE] / vol_mat[t_idx - h - 1, , drop = FALSE]
  x_eq3_sub  <- sign(ret_mat[t_idx - h, , drop = FALSE])
  date_sub   <- rep(dates_m[t_idx], times = S_len)
  ind_sub    <- rep(industries, each = length(t_idx))
  
  df_h <- data.frame(
    date     = date_sub,
    industry = ind_sub,
    y        = as.vector(y_sub),
    x_eq2    = as.vector(x_eq2_sub),
    x_eq3    = as.vector(x_eq3_sub)
  )
  df_h <- df_h[complete.cases(df_h), ]
  
  # --- Equation (2) ---
  fit2 <- lm(y ~ x_eq2, data = df_h)
  # Cluster by month (using cluster vector directly avoids formula/NA edge cases)
  vcl2 <- vcovCL(fit2, cluster = df_h$date, type = "HC1")
  ct2  <- coeftest(fit2, vcov. = vcl2)
  
  eq2_res$alpha[h]    <- ct2["(Intercept)", "Estimate"]
  eq2_res$se_alpha[h] <- ct2["(Intercept)", "Std. Error"]
  eq2_res$t_alpha[h]  <- ct2["(Intercept)", "t value"]
  eq2_res$beta[h]     <- ct2["x_eq2", "Estimate"]
  eq2_res$se_beta[h]  <- ct2["x_eq2", "Std. Error"]
  eq2_res$t_beta[h]   <- ct2["x_eq2", "t value"]
  eq2_res$n_obs[h]    <- nrow(df_h)
  
  # --- Equation (3) ---
  fit3 <- lm(y ~ x_eq3, data = df_h)
  vcl3 <- vcovCL(fit3, cluster = df_h$date, type = "HC1")
  ct3  <- coeftest(fit3, vcov. = vcl3)
  
  eq3_res$alpha[h]    <- ct3["(Intercept)", "Estimate"]
  eq3_res$se_alpha[h] <- ct3["(Intercept)", "Std. Error"]
  eq3_res$t_alpha[h]  <- ct3["(Intercept)", "t value"]
  eq3_res$beta[h]     <- ct3["x_eq3", "Estimate"]
  eq3_res$se_beta[h]  <- ct3["x_eq3", "Std. Error"]
  eq3_res$t_beta[h]   <- ct3["x_eq3", "t value"]
  eq3_res$n_obs[h]    <- nrow(df_h)
}

head(eq2_res)
head(eq3_res)



## -----------------------------------------------------------------------------
## 3. Portfolio Strategies
# rebalanced monthly

## --- 1. 1/N: equal weights in all industries (always long) ---
run_strategy_1 <- function(R, fixed_weights = NULL) {
  n <- nrow(R)
  weights <- matrix(NA_real_, n, ncol(R))
  excess_return <- rep(NA_real_, n)
  
  for (t in 13:n) {
    w <- fixed_weights
    weights[t, ] <- w
    excess_return[t] <- sum(w * R[t, ])     # w'R_t
  }
  list(weights = weights, excess_return = excess_return)
}

s1 <- run_strategy_1(IND.M_excess[, -1], fixed_weights = rep(1/length(industries), length(industries)))

## --- 2. TSMOM, as in Equation (5) of Moskowitz et al. (2012):
## --- r_{t+1}^{TSMOM} = 1/S_t \sum_{s} sign(r^s_{t-12,t}) * (40% / \sigma^s_t) * r^s_{t+1} ---
run_strategy_2 <- function(R, vol, cum_R) {
  n <- nrow(R)
  weights <- matrix(NA_real_, n, ncol(R))
  excess_return <- rep(NA_real_, n)
  
  for (t in 12:(n-1)) {
    w <- as.numeric(sign(cum_R[t, ]) * (0.4 / vol[t, ]))
    weights[t, ] <- w
    excess_return[t+1] <- 1/ncol(R) * sum(w * R[t+1, ])     # w'R_t
  }
  list(weights = weights, excess_return = excess_return)
}

s2 <- run_strategy_2(R = IND.M_excess[, -1], vol = as.data.frame(IND.M_vol_annual), cum_R = IND.M_excess_12m[, -1])

## --- 3. TSMOM without volatility scaling, as in Equation (19) of Huang et al. (2020):
## --- r_{t+1}^{TSMOM} = 1/S_t \sum_{s} sign(r^s_{t-12,t}) * r^s_{t+1} ---
run_strategy_3 <- function(R, cum_R) {
  n <- nrow(R)
  weights <- matrix(NA_real_, n, ncol(R))
  w_long  <- matrix(NA_real_, n, ncol(R))
  w_short <- matrix(NA_real_, n, ncol(R))
  excess_return <- rep(NA_real_, n)
  long_return   <- rep(NA_real_, n)
  short_return  <- rep(NA_real_, n)
  
  for (t in 12:(n-1)) {
    w <- as.numeric(sign(cum_R[t, ]))
    weights[t, ] <- w
    excess_return[t+1] <- 1/ncol(R) * sum(w * R[t+1, ])     # w'R_t
    
    # split into long and short leg:
    w_long[t, ]  <- ifelse(w > 0,  1, 0)
    w_short[t, ] <- ifelse(w < 0, -1, 0)
    S_t <- sum(!is.na(as.numeric(R[t + 1, ])))
    
    long_return[t + 1]  <- 1/S_t * sum(w_long[t, ]  * as.numeric(R[t + 1, ]), na.rm = TRUE)
    short_return[t + 1] <- 1/S_t * sum(w_short[t, ] * as.numeric(R[t + 1, ]), na.rm = TRUE)
  }
  list(weights = weights, w_long = w_long, w_short = w_short,
       excess_return = excess_return, long_return = long_return, short_return = short_return)
}

s3 <- run_strategy_3(R = IND.M_excess[, -1], cum_R = IND.M_excess_12m[, -1])

## --- 4. Time series history (TSH), as in Equation (20) of Huang et al. (2020):
## --- r_{t+1}^{TSH} = 1/S_t \sum_{s} sign(\bar{r^s_t}) * r^s_{t+1} ---
run_strategy_4 <- function(R, avg_R) {
  n <- nrow(R)
  weights <- matrix(NA_real_, n, ncol(R))
  w_long  <- matrix(NA_real_, n, ncol(R))
  w_short <- matrix(NA_real_, n, ncol(R))
  excess_return <- rep(NA_real_, n)
  long_return   <- rep(NA_real_, n)
  short_return  <- rep(NA_real_, n)
  
  for (t in 12:(n-1)) {
    w <- as.numeric(sign(avg_R[t, ]))
    weights[t, ] <- w
    excess_return[t+1] <- 1/ncol(R) * sum(w * R[t+1, ])     # w'R_t
    
    # split into long and short leg:
    w_long[t, ]  <- ifelse(w > 0,  1, 0)
    w_short[t, ] <- ifelse(w < 0, -1, 0)
    S_t <- sum(!is.na(as.numeric(R[t + 1, ])))
    
    long_return[t + 1]  <- 1/S_t * sum(w_long[t, ]  * as.numeric(R[t + 1, ]), na.rm = TRUE)
    short_return[t + 1] <- 1/S_t * sum(w_short[t, ] * as.numeric(R[t + 1, ]), na.rm = TRUE)
  }
  list(weights = weights, w_long = w_long, w_short = w_short,
       excess_return = excess_return, long_return = long_return, short_return = short_return)
}

s4 <- run_strategy_4(R = IND.M_excess[, -1], avg_R = IND.M_mean_hist[, -1])

# combine all strategies in one data frame:
strats <- data.frame(date                    = dates_m,
                     s1_equal_weights        = s1$excess_return,
                     s2_TSMOM                = s2$excess_return,
                     s3_TSMOM_no_vol_scaling = s3$excess_return,
                     s3_long                 = s3$long_return,
                     s3_short                = s3$short_return,
                     s4_TSH                  = s4$excess_return,
                     s4_long                 = s4$long_return,
                     s4_short                = s4$short_return)
tail(strats)

# Corresponding weight matrices
# Note: weights at row t determine return at row t + 1
weight_list <- list(
  s1_equal_weights        = s1$weights,
  s2_TSMOM                = s2$weights,
  s3_TSMOM_no_vol_scaling = s3$weights,
  s3_long                 = s3$w_long,
  s3_short                = s3$w_short,
  s4_TSH                  = s4$weights,
  s4_long                 = s4$w_long,
  s4_short                = s4$w_short
)


## -----------------------------------------------------------------------------
## 4. Performance measures
# annualized avg excess return, t-stat, volatility, Sharpe ratio, skewness, alphas wrt CAPM and Carhart 4-f model:

# Merge with Fama-French + Momentum factors (FF.M has Mom from 01/1927)
eval_df <- merge(strats, FF.M, by = "date", all.x = FALSE, all.y = FALSE)

# Restrict to months where all strategies AND Mom are non-NA so all models share the exact same sample
strat_cols <- names(weight_list)
valid_rows <- complete.cases(eval_df[, c(strat_cols, "Mkt.RF", "SMB", "HML", "Mom")])
eval_df <- eval_df[valid_rows, ]

# Map valid evaluation dates back to weight row indices (weights[t - 1, ] earns return[t])
ret_idx <- match(eval_df$date, IND.M_excess$date)
wt_idx  <- ret_idx - 1L

# Helper function to summarize one strategy
summarize_strategy <- function(col_name) {
  r <- eval_df[[col_name]]
  T_obs <- length(r)
  
  # Monthly moments
  mean_m <- mean(r)
  sd_m   <- sd(r)
  skew_m <- moments::skewness(r)
  
  # Annualized metrics (monthly -> annual)
  ann_mean <- mean_m * 12
  ann_vol  <- sd_m * sqrt(12)
  sharpe   <- ann_mean / ann_vol
  
  # t-statistic of average excess return (invariant to * 12 scaling; Newey-West or standard t-stat)
  t_mean <- mean_m / (sd_m / sqrt(T_obs))
  
  # CAPM regression: r_t = alpha + beta * Mkt.RF_t + eps_t
  capm_fit <- lm(r ~ Mkt.RF, data = eval_df)
  capm_ct  <- coeftest(capm_fit, vcov. = NeweyWest(capm_fit, lag = 6, prewhite = FALSE))
  alpha_capm_ann <- capm_ct["(Intercept)", "Estimate"] * 12
  t_alpha_capm   <- capm_ct["(Intercept)", "t value"]
  
  # Carhart 4-factor regression: r_t = alpha + b1*Mkt.RF + b2*SMB + b3*HML + b4*Mom + eps_t
  ff4_fit <- lm(r ~ Mkt.RF + SMB + HML + Mom, data = eval_df)
  ff4_ct  <- coeftest(ff4_fit, vcov. = NeweyWest(ff4_fit, lag = 6, prewhite = FALSE))
  alpha_ff4_ann <- ff4_ct["(Intercept)", "Estimate"] * 12
  t_alpha_ff4   <- ff4_ct["(Intercept)", "t value"]
  
  # Average fraction of industries held long (weights > 0) across active industries
  W_sub     <- as.matrix(weight_list[[col_name]][wt_idx, , drop = FALSE])
  frac_long <- mean(rowMeans(W_sub > 0, na.rm = TRUE), na.rm = TRUE)
  
  data.frame(
    Strategy       = col_name,
    Ann_Mean       = round(ann_mean, 4),
    t_Mean         = round(t_mean, 2),
    Ann_Vol        = round(ann_vol, 4),
    Sharpe_Ratio   = round(sharpe, 2),
    Skewness       = round(skew_m, 2),
    CAPM_Alpha     = round(alpha_capm_ann, 2),
    t_CAPM_Alpha   = round(t_alpha_capm, 2),
    FF4_Alpha      = round(alpha_ff4_ann, 2),
    t_FF4_Alpha    = round(t_alpha_ff4, 2),
    Avg_Frac_Long  = round(frac_long, 3),
    stringsAsFactors = FALSE
  )
}

perf_table <- do.call(rbind, lapply(strat_cols, summarize_strategy))
print(perf_table, row.names = FALSE)

# check if long and short leg sum to the whole strategy
max(abs((s3$long_return + s3$short_return) - s3$excess_return), na.rm = TRUE) # essentially 0
max(abs((s4$long_return + s4$short_return) - s4$excess_return), na.rm = TRUE) # essentially 0
# cecks out


main_strats <- c("s1_equal_weights", "s2_TSMOM", "s3_TSMOM_no_vol_scaling", "s4_TSH")
leg_strats  <- c("s3_long", "s3_short", "s4_long", "s4_short")

cum_main <- sapply(main_strats, function(col) {
  cumprod(1 + eval_df$RF + eval_df[[col]])
})

# Plot 1: Main Strategies (Log Scale)
plot(eval_df$date, cum_main[, 1], type = "l", log = "y", ylim = range(cum_main, na.rm = TRUE), col = 1, lwd = 2, 
     xlab = "", ylab = "Cumulative total return ($1 growth, log scale)", main = "Cumulative Total Returns: Strategies 1–4"
)
for (i in 2:ncol(cum_main)) {
  lines(eval_df$date, cum_main[, i], col = i, lwd = 2)
}
legend("topleft", legend = main_strats, col = seq_along(main_strats), lwd = 2, bty = "n")

# Plot 2: Long vs. Short Legs of Strategies 3 & 4 (Cumulative Excess Return)
cum_legs <- sapply(leg_strats, function(col) {
  cumsum(eval_df[[col]])
})

plot(eval_df$date, cum_legs[, 1], type = "l", ylim = range(cum_legs, na.rm = TRUE), col = 1, lwd = 2,
     xlab = "", ylab = "Cumulative excess return (sum)", main = "Long vs. Short Legs: Strategies 3 (TSMOM) & 4 (TSH)")
abline(h = 0, lty = 2, col = "gray50")
for (i in 2:ncol(cum_legs)) {
  lines(eval_df$date, cum_legs[, i], col = i, lwd = 2)
}
legend("topleft", legend = leg_strats, col = seq_along(leg_strats), lwd = 2, bty = "n")


## -----------------------------------------------------------------------------
## 5. Tasks

## --- 1. Continuation and reversal ---
# plot the t-statistics of \beta_h for both regressions, as in Fig. (1) in Moskowitz et al. (2012)
# Equation (2):
barplot(eq2_res$t_beta, names.arg = eq2_res$lag, ylim = c(-3, 5), cex.names = 0.5,
        xlab = "Month lag", ylab = "t-statistics", main = "Equation (2) Regression")
grid(nx = 0, ny = 8)
# 11/first 12 lags positive, but only 2 significant
# After month 12 reversal, but not steady, roughly balanced between reversal and return continuation.
# Why are returns scaled by volatility?
# To put all returns on the same scale. 

# Equation (3):
barplot(eq3_res$t_beta, names.arg = eq3_res$lag, ylim = c(-3, 5), cex.names = 0.5,
        xlab = "Month lag", ylab = "t-statistics", main = "Equation (3) Regression")
grid(nx = 0, ny = 8)
# 10/first 12 lags positive, but only 2 significant
# After month 12 reversal, but not steady, roughly balanced between reversal and return continuation as in Eq. (2).


## --- 2. Asset by asset ---
# Equation (1) in Huang et al. (2020)
# Ensure dates are Date objects and industries match
dates_m <- as.Date(IND.M_excess$date)
ret_m <- as.matrix(IND.M_excess[, -1])
cum12_m <- as.matrix(IND.M_excess_12m[, -1])
hist_m <- as.matrix(IND.M_mean_hist[, -1])

n_m <- nrow(ret_m)
ind_names <- colnames(ret_m)

# Forecast target index t + 1 is in row i, so predictor r^s_{t-12,t} is in row i - 1
# Forecast targets starting on or after 1950-01-01 (and having a non-NA 12m signal at i - 1)
oos_start_date <- as.Date("1950-01-01")
oos_targets <- which(dates_m >= oos_start_date & seq_len(n_m) >= 13)

# Choose Newey-West lag length (e.g., 12 months for overlapping 12-month predictor)
nw_lag <- 12L

results_list <- vector("list", length(ind_names))
names(results_list) <- ind_names

for (s in seq_along(ind_names)) {
  ind <- ind_names[s]
  
  # --- 1. In-sample regression: r^s_{t+1} = a + b * r^s_{t-12, t} + e_{t+1} ---
  # Row i (for i >= 13) holds r^s_{t+1}; row i - 1 holds r^s_{t-12, t}
  idx_in <- 13:n_m
  y_in   <- ret_m[idx_in, s]
  x_in   <- cum12_m[idx_in - 1L, s]
  
  df_in  <- data.frame(y = y_in, x = x_in)
  df_in  <- df_in[complete.cases(df_in), ]
  
  fit_in <- lm(y ~ x, data = df_in)
  vc_nw  <- NeweyWest(fit_in, lag = nw_lag, prewhite = FALSE)
  ct_nw  <- coeftest(fit_in, vcov. = vc_nw)
  
  slope_hat <- ct_nw["x", "Estimate"]
  t_stat_nw <- ct_nw["x", "t value"]
  r2_in     <- summary(fit_in)$r.squared
  
  # --- 2. Out-of-sample R^2_OS from 01/1950 onward (expanding window) ---
  err_model <- numeric(length(oos_targets))
  err_hist  <- numeric(length(oos_targets))
  valid_oos <- logical(length(oos_targets))
  
  for (k in seq_along(oos_targets)) {
    i_fc <- oos_targets[k] # forecasting return at row i_fc (month t+1)
    
    # Estimation sample strictly prior to i_fc:
    # Target row j in 13:(i_fc - 1) uses predictor at row j - 1
    if (i_fc >= 14L) {
      train_y_idx <- 13:(i_fc - 1L)
      train_x_idx <- train_y_idx - 1L
      
      y_tr <- ret_m[train_y_idx, s]
      x_tr <- cum12_m[train_x_idx, s]
      ok_tr <- complete.cases(y_tr, x_tr)
      
      x_fc    <- cum12_m[i_fc - 1L, s]
      y_act   <- ret_m[i_fc, s]
      rbar_fc <- hist_m[i_fc - 1L, s] # historical mean up to end of month t (row i_fc - 1)
      
      if (sum(ok_tr) >= 12L && !is.na(x_fc) && !is.na(y_act) && !is.na(rbar_fc)) {
        df_tr  <- data.frame(y = y_tr[ok_tr], x = x_tr[ok_tr])
        fit_tr <- lm(y ~ x, data = df_tr)
        y_pred <- as.numeric(predict(fit_tr, newdata = data.frame(x = x_fc)))
        
        err_model[k] <- y_act - y_pred
        err_hist[k]  <- y_act - rbar_fc
        valid_oos[k] <- TRUE
      }
    }
  }
  
  r2_oos <- 1 - sum(err_model[valid_oos]^2) / sum(err_hist[valid_oos]^2)
  
  results_list[[s]] <- data.frame(
    Industry     = ind,
    Slope        = round(slope_hat, 4),
    NW_t_Stat    = round(t_stat_nw, 2),
    R2_InSample  = round(r2_in, 4),
    R2_OOS       = round(r2_oos, 4),
    N_OOS        = sum(valid_oos),
    stringsAsFactors = FALSE
  )
}

asset_table <- do.call(rbind, results_list)
print(asset_table, row.names = FALSE)
# Clths, Durbl, cars have t-stat >= |1.96|, R^2 only positive among these 3 industries, negative elsewhere
# 


## --- 3. Fixed effects ---
dates_m   <- as.Date(IND.M_excess$date)
ret_m     <- as.matrix(IND.M_excess[, -1])
cum12_m   <- as.matrix(IND.M_excess_12m[, -1])
vol_m     <- as.matrix(IND.M_vol_annual)
rownames(vol_m) <- rownames(ret_m)

n_m       <- nrow(ret_m)
s_m       <- ncol(ret_m)
ind_names <- colnames(ret_m)

# Signal at end of month t (row t): r^s_{t-12, t} / sigma^s_t
# Outcome in month t + 1 (row t + 1): r^s_{t+1} / sigma^s_t
# Valid t: 12 <= t <= n_m - 1
t_idx <- 12L:(n_m - 1L)

y_mat <- ret_m[t_idx + 1L, , drop = FALSE] / vol_m[t_idx, , drop = FALSE]
x_mat <- cum12_m[t_idx, , drop = FALSE] / vol_m[t_idx, , drop = FALSE]

panel_df <- data.frame(
  date     = rep(dates_m[t_idx + 1L], times = s_m),
  industry = rep(ind_names, each = length(t_idx)),
  y        = as.vector(y_mat),
  x        = as.vector(x_mat),
  stringsAsFactors = FALSE
)
panel_df <- panel_df[complete.cases(panel_df), ]

# Pooled regression without fixed effects (Moskowitz et al., 2012)
fit_pooled <- lm(y ~ x, data = panel_df)
vc_pooled  <- vcovCL(fit_pooled, cluster = panel_df$date, type = "HC1")
ct_pooled  <- coeftest(fit_pooled, vcov. = vc_pooled)

# Industry-demeaned regression (Huang et al., 2020, Eq. 12)
# Subtract each industry's time-series mean from both y and x
panel_df$y_dm <- panel_df$y - ave(panel_df$y, panel_df$industry, FUN = mean)
panel_df$x_dm <- panel_df$x - ave(panel_df$x, panel_df$industry, FUN = mean)

fit_fe <- lm(y_dm ~ x_dm - 1, data = panel_df)
vc_fe  <- vcovCL(fit_fe, cluster = panel_df$date, type = "HC1")
ct_fe  <- coeftest(fit_fe, vcov. = vc_fe)

comp_table <- data.frame(
  Model        = c("Pooled (No FE)", "Industry-Demeaned (Eq. 12)"),
  Slope        = round(c(ct_pooled["x", "Estimate"], ct_fe["x_dm", "Estimate"]), 4),
  Clustered_SE = round(c(ct_pooled["x", "Std. Error"], ct_fe["x_dm", "Std. Error"]), 4),
  t_Stat       = round(c(ct_pooled["x", "t value"], ct_fe["x_dm", "t value"]), 2),
  N_Obs        = nrow(panel_df),
  stringsAsFactors = FALSE
)
print(comp_table, row.names = FALSE)

# Annualized Sharpe ratios across the 17 industries (aligned to evaluation sample)
eval_idx <- t_idx + 1L
ind_sr <- sapply(seq_along(ind_names), function(s) {
  r_s <- ret_m[eval_idx, s]
  (mean(r_s, na.rm = TRUE) * 12) / (sd(r_s, na.rm = TRUE) * sqrt(12))
})

sr_table <- data.frame(
  Industry      = ind_names,
  Annual_Sharpe = round(ind_sr, 2),
  stringsAsFactors = FALSE
)
print(sr_table, row.names = FALSE)
summary(sr_table$Annual_Sharpe)


## -----------------------------------------------------------------------------
## 4. Predictability or mean returns?
TSMOM_TSH_diff <- strats$s3_TSMOM_no_vol_scaling - strats$s4_TSH
s3_s4_diff <- data.frame(date = strats$date,
                             s3_s4_diff = TSMOM_TSH_diff)

task4_m <- lm(s3_s4_diff ~ 1, data = s3_s4_diff)
summary(task4_m)
# not significant

# Compare Strategies 1-4 side-by-side (from perf_table on common sample)
subset_1_4 <- perf_table[
  perf_table$Strategy %in% c("s1_equal_weights", "s2_TSMOM", "s3_TSMOM_no_vol_scaling", "s4_TSH"),
]
print(subset_1_4, row.names = FALSE)

# Test whether the return difference between TSMOM (Strategy 3) and TSH (Strategy 4) is significant:
# Regress (r_{t+1}^{TSMOM, no vol} - r_{t+1}^{TSH}) on a constant (with Newey-West SEs)
diff_3_4 <- eval_df$s3_TSMOM_no_vol_scaling - eval_df$s4_TSH
fit_diff <- lm(diff_3_4 ~ 1)
vc_diff  <- NeweyWest(fit_diff, lag = 12, prewhite = FALSE)
ct_diff  <- coeftest(fit_diff, vcov. = vc_diff)

cat("Monthly mean diff:   ", round(coef(fit_diff)[1], 6),
    " (Annualized: ", round(coef(fit_diff)[1] * 12 * 100, 2), "%)\n", sep = "")
cat("Newey-West t-stat:   ", round(ct_diff[1, "t value"], 2),
    " (p-value: ", round(ct_diff[1, "Pr(>|t|)"], 4), ")\n", sep = "")

# Long vs. short leg breakdown for Strategy 3 and Strategy 4
# Using the exact leg return columns already in eval_df (each scaled by 1/S_t)
leg_summary <- do.call(rbind, lapply(
  c("s3_long", "s3_short", "s4_long", "s4_short"),
  function(col) {
    r_leg <- eval_df[[col]]
    T_leg <- length(r_leg)
    ann_m <- mean(r_leg) * 12
    ann_v <- sd(r_leg) * sqrt(12)
    t_m   <- mean(r_leg) / (sd(r_leg) / sqrt(T_leg))
    data.frame(
      Leg          = col,
      Ann_Mean_Pct = round(ann_m * 100, 2),
      t_Mean       = round(t_m, 2),
      Ann_Vol_Pct  = round(ann_v * 100, 2),
      Sharpe       = round(ann_m / ann_v, 2),
      stringsAsFactors = FALSE
    )
  }
))
print(leg_summary, row.names = FALSE)

# Share of total strategy excess return coming from the long leg vs. short leg
s3_tot <- mean(eval_df$s3_TSMOM_no_vol_scaling)
s4_tot <- mean(eval_df$s4_TSH)
cat("Strategy 3 - Long share:", round(mean(eval_df$s3_long) / s3_tot, 3),
    "| Short share:", round(mean(eval_df$s3_short) / s3_tot, 3), "\n")
cat("Strategy 4 - Long share:", round(mean(eval_df$s4_long) / s4_tot, 3),
    "| Short share:", round(mean(eval_df$s4_short) / s4_tot, 3), "\n")

# How often does TSH (Strategy 4) go long each industry?
# Align weights at month t (which determine return at t+1) with eval_df sample
ret_idx_4 <- match(eval_df$date, IND.M_excess$date)
wt_idx_4  <- ret_idx_4 - 1L
w4_sub    <- as.matrix(s4$weights[wt_idx_4, , drop = FALSE])
colnames(w4_sub) <- colnames(IND.M_excess)[-1]

tsh_long_freq <- data.frame(
  Industry      = colnames(w4_sub),
  Pct_Time_Long = round(colMeans(w4_sub > 0, na.rm = TRUE) * 100, 1),
  Mean_Hist_Ret_Pct_Mo = round(colMeans(IND.M_excess[ret_idx_4, -1], na.rm = TRUE) * 100, 3),
  stringsAsFactors = FALSE
)
tsh_long_freq <- tsh_long_freq[order(-tsh_long_freq$Pct_Time_Long), ]
print(tsh_long_freq, row.names = FALSE)

# Volatility scaling comparison: Strategy 2 (vol-scaled TSMOM) vs. Strategy 3 (unscaled TSMOM)
vol_comp <- perf_table[
  perf_table$Strategy %in% c("s2_TSMOM", "s3_TSMOM_no_vol_scaling"),
  c("Strategy", "Ann_Mean", "t_Mean", "Ann_Vol", "Sharpe_Ratio", "Skewness", "CAPM_Alpha", "t_CAPM_Alpha", "FF4_Alpha", "t_FF4_Alpha")
]
print(vol_comp, row.names = FALSE)


## -----------------------------------------------------------------------------
## 5. Crises and the paper's sample
s2_xts <- xts(strats$s2_TSMOM, order.by = strats$date)
mkt_excess_xts <- xts(FF.M$Mkt.RF - FF.M$RF, order.by = FF.M$date)

s2_q <- apply.quarterly(s2_xts, function(x) prod(1 + x, na.rm = FALSE) - 1)
mkt_excess_q <- apply.quarterly(mkt_excess_xts, function(x) prod(1 + x, na.rm = FALSE) - 1)

plot.default(mkt_excess_q, s2_q, pch = 18, col = "darkgray", 
             xlab = "Market excess returns", ylab = "TSMOM returns")
abline(h = 0, v = 0, lty = 2, col = "black")

quad_fit <- lm(s2_q ~ as.numeric(mkt_excess_q) + as.numeric(I(mkt_excess_q^2)))
summary(quad_fit)

# Smooth grid over observed market return range for plotting the fitted curve
ord <- order(mkt_excess_q)
x_grid <- seq(min(mkt_excess_q, na.rm = TRUE),
              max(mkt_excess_q, na.rm = TRUE),
              length.out = 401)
y_quad <- predict(quad_fit,  newdata = data.frame(mkt_excess_q = x_grid))

lines(x_grid, y_quad, col = "firebrick", lwd = 2.5)
legend("topright", legend = c("Quarterly obs.", "Quadratic fit"), pch = c(18, NA), 
       lty = c(NA, 1), lwd = c(NA, 2), col = c("darkgray", "firebrick"), cex = 0.8)

# Sharpe ratios in paper's sample and afterwards:
eval_df$date <- as.Date(eval_df$date)
ym <- format(eval_df$date, "%Y-%m")

sub_periods <- list(
  "01/1985-12/2009" = which(ym >= "1985-01" & ym <= "2009-12"),
  "After 12/2009"   = which(ym > "2009-12")
)

main_strats <- c("s1_equal_weights", "s2_TSMOM", "s3_TSMOM_no_vol_scaling", "s4_TSH")

calc_sharpe_ann <- function(r) {
  r <- r[!is.na(r)]
  ann_mean <- mean(r) * 12
  ann_vol <- sd(r) * sqrt(12)
  ann_mean / ann_vol
}

sr_sub_list <- lapply(names(sub_periods), function(lbl) {
  idx <- sub_periods[[lbl]]
  data.frame(
    Period          = lbl,
    N_Months        = length(idx),
    s1_equal_weights = round(calc_sharpe_ann(eval_df$s1_equal_weights[idx]), 2),
    s2_TSMOM        = round(calc_sharpe_ann(eval_df$s2_TSMOM[idx]), 2),
    s3_TSMOM_no_vol = round(calc_sharpe_ann(eval_df$s3_TSMOM_no_vol_scaling[idx]), 2),
    s4_TSH          = round(calc_sharpe_ann(eval_df$s4_TSH[idx]), 2),
    stringsAsFactors = FALSE
  )
})

sr_sub_table <- do.call(rbind, sr_sub_list)
print(sr_sub_table, row.names = FALSE)
