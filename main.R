# PMA 2C - time series momentum in 17 US industry portfolios, 07/1926 - 09/2026
# run with Rscript main.R; needs only 2026wt_2C.RData (instructor file), in the same folder as this script or in data/
# writes all tables and charts to output/ next to the script

pkgs <- c("data.table", "sandwich", "lmtest", "knitr", "ggplot2", "scales")
new <- pkgs[!pkgs %in% rownames(installed.packages())]
if (length(new)) install.packages(new, repos = "https://cloud.r-project.org")
invisible(lapply(pkgs, library, character.only = TRUE))

# wd = folder of this script
f <- gsub("~+~", " ", sub("--file=", "", grep("--file=", commandArgs(FALSE), value = TRUE)), fixed = TRUE)  # rscript writes spaces as ~+~
if (!length(f)) f <- tryCatch(sys.frame(1)$ofile, error = function(e) NULL)
if (length(f)) setwd(dirname(normalizePath(f)))
dir.create("output/tables", recursive = TRUE, showWarnings = FALSE)
dir.create("output/figures", recursive = TRUE, showWarnings = FALSE)
set.seed(2026)


# ---- data ----
# FF.M, FF.D: factors in pct; IND.M, IND.D: 17 value-weighted industry returns in pct
load(if (file.exists("2026wt_2C.RData")) "2026wt_2C.RData" else "data/2026wt_2C.RData")
inds <- setdiff(names(IND.M), "date")
stopifnot(length(inds) == 17, all(IND.M$date == FF.M$date), all(IND.D$date == FF.D$date),
          !anyNA(IND.M), !anyNA(IND.D), !anyNA(FF.D[, !"date"]), !anyNA(FF.M[, !"Mom"]))

# monthly excess returns in decimals (return - RF)
rm <- as.matrix(IND.M[, inds, with = FALSE]) / 100 - FF.M$RF / 100
rd <- as.matrix(IND.D[, inds, with = FALSE]) / 100 - FF.D$RF / 100
n  <- nrow(rm)                      # 1203 months, row 1 = jul 1926
mo <- format(IND.M$date, "%Y-%m")
stopifnot(identical(mo, unique(format(IND.D$date, "%Y-%m"))))

# data check: do daily returns compound to the monthly ones?
dm <- format(IND.D$date, "%Y-%m")
cmp <- sapply(inds, function(s) tapply(1 + IND.D[[s]] / 100, dm, prod) - 1 - IND.M[[s]] / 100)
cmp_bad <- which(abs(cmp) > 0.005, arr.ind = TRUE)   # gaps above 0.5pp
cmp_tab <- data.table(month = rownames(cmp)[cmp_bad[, 1]], ind = inds[cmp_bad[, 2]],
                      gap_pp = 100 * cmp[cmp_bad])[order(-abs(gap_pp))]
print(head(cmp_tab, 8))
cat("daily-vs-monthly gap: max", round(100 * max(abs(cmp)), 2), "pp, share of cells above 0.5pp:",
    round(100 * mean(abs(cmp) > 0.005), 3), "%\n")


# ---- volatility (simplified eq. 1 of MOP 2012) ----
lam <- 60 / 61
sig <- sapply(inds, function(s) {
  x <- (1 - lam) * rd[, s]^2
  x[1] <- 0                                          # sigma_1^2 = 0
  v <- as.numeric(stats::filter(x, lam, method = "recursive"))
  sqrt(261 * tapply(v, dm, function(z) z[length(z)]))   # last value in month, annualised
})
sig[1:12, ] <- NA                                    # first year of daily data = burn-in
stopifnot(all(dim(sig) == dim(rm)), all(is.finite(sig[13:n, ])))


# ---- panel: row (s, t) holds what an investor knows at end of month t, plus the return of month t + 1 ----
panel <- rbindlist(lapply(inds, function(s) {
  r <- rm[, s]
  r12 <- c(rep(NA, 11), sapply(12:n, function(t) prod(1 + r[(t - 11):t]) - 1))   # 12m compounded return up to t
  data.table(ind = s, t = 1:n, date = IND.M$date, r = r, sig = sig[, s], r12 = r12,
             rbar = cumsum(r) / seq_len(n),                     # hist mean from the start up to t
             rnext = c(r[-1], NA))
}))
panel[, ind := factor(ind, levels = inds)]
setkey(panel, ind, t)
panel[, sig_lag := shift(sig), by = ind]                # vol at the end of t - 1
# check value: vol is known only from jul 1927 and the first 12m return too
stopifnot(min(panel[!is.na(sig), t]) == 13, min(panel[!is.na(r12), t]) == 12)

nw  <- function(m, lag = 12) NeweyWest(m, lag = lag, prewhite = FALSE)   # NW with 12 lags throughout
tn  <- function(m, lag = 12) { z <- coeftest(m, vcov. = nw(m, lag)); list(est = z[, 1], t = z[, 3]) }
skw <- function(x) mean((x - mean(x))^3) / sd(x)^3
dd  <- function(x) { w <- cumprod(1 + x); min(w / cummax(w) - 1) }   # max drawdown of the compounded index


# ---- data check: summary, plots ----
ds <- rbindlist(lapply(inds, function(s) {
  r <- rm[, s]
  data.table(ind = s, mean_ann = 1200 * mean(r), vol_ann = 100 * sqrt(12) * sd(r), sr = sqrt(12) * mean(r) / sd(r),
             min = 100 * min(r), min_date = mo[which.min(r)], max = 100 * max(r), max_date = mo[which.max(r)], skew = skw(r))
}))
ew_all <- rowMeans(rm)
ds <- rbind(ds, data.table(ind = "Mkt-RF", mean_ann = 1200 * mean(FF.M$Mkt.RF / 100), vol_ann = 100 * sqrt(12) * sd(FF.M$Mkt.RF / 100),
  sr = sqrt(12) * mean(FF.M$Mkt.RF) / sd(FF.M$Mkt.RF), min = min(FF.M$Mkt.RF), min_date = mo[which.min(FF.M$Mkt.RF)],
  max = max(FF.M$Mkt.RF), max_date = mo[which.max(FF.M$Mkt.RF)], skew = skw(FF.M$Mkt.RF)))
fwrite(ds, "output/data_summary.csv")
cat("\n== data check ==\n"); print(ds[, .(ind, mean_ann = round(mean_ann, 1), vol_ann = round(vol_ann, 1), sr = round(sr, 2),
  min = round(min, 1), min_date, max = round(max, 1), max_date, skew = round(skew, 2))])
# number of months with the five largest absolute monthly moves
big <- data.table(month = rep(mo, 17), ind = rep(inds, each = n), r = as.vector(rm))[order(-abs(r))][1:5]
print(big)


# average pairwise correlation of the 17 industries (full sample and post-1985), relevant for diversification
cm <- cor(rm); avg_cor <- mean(cm[upper.tri(cm)])
cm2 <- cor(rm[mo >= "1985-01", ]); avg_cor85 <- mean(cm2[upper.tri(cm2)])
cat("avg pairwise corr of industries:", round(avg_cor, 2), " since 1985:", round(avg_cor85, 2), "\n")


# ---- strategies ----
sg <- panel[!is.na(sig) & !is.na(r12) & !is.na(rnext)]       # signal dates t = 13 ... n - 1
S  <- length(inds)
stopifnot(all(sg[, .N, by = t]$N == S))
sg[, `:=`(sg12 = sign(r12), sgm = sign(rbar))]
sg[, `:=`(w_tsmom = sg12 * 0.4 / sig / S, w_nv = sg12 / S, w_tsh = sgm / S, w_ew = 1 / S)]
# returns of month t + 1, by signal month
strat <- sg[, .(date = date[1], ew = sum(w_ew * rnext), tsmom = sum(w_tsmom * rnext), tsmom_nv = sum(w_nv * rnext), tsh = sum(w_tsh * rnext),
               nv_long = sum(w_nv * (sg12 > 0) * rnext), nv_short = sum(w_nv * (sg12 < 0) * rnext),
               tsh_long = sum(w_tsh * (sgm > 0) * rnext), tsh_short = sum(w_tsh * (sgm < 0) * rnext),
               fl_nv = mean(sg12 > 0), fl_tsh = mean(sgm > 0)), by = t]
strat[, rdate := IND.M$date[t + 1]]                     # month in which the return is earned
fm <- merge(strat, data.table(rdate = FF.M$date, mkt = FF.M$Mkt.RF / 100, smb = FF.M$SMB / 100, hml = FF.M$HML / 100, mom = FF.M$Mom / 100), by = "rdate")
stopifnot(nrow(fm) == nrow(strat), all.equal(fm$ew, rowMeans(rm[fm$t + 1, ])))
cat("\nstrategy sample:", format(min(fm$rdate)), "-", format(max(fm$rdate)), ",", nrow(fm), "months\n")

snames <- c(ew = "1/N", tsmom = "TSMOM", tsmom_nv = "TSMOM no vol scaling", tsh = "TSH")
perf <- function(x, d = fm) {
  y <- d[[x]]
  m1 <- lm(y ~ 1); m2 <- lm(y ~ mkt, d); m3 <- lm(y ~ mkt + smb + hml + mom, d)
  tm <- tn(m1); t2 <- tn(m2); t3 <- tn(m3)
  data.table(mean = 1200 * mean(y), t_mean = tm$t[1], vol = 100 * sqrt(12) * sd(y), sr = sqrt(12) * mean(y) / sd(y), skew = skw(y),
             alpha_capm = 1200 * t2$est[1], t_capm = t2$t[1], beta = t2$est[2],
             alpha_c4 = 1200 * t3$est[1], t_c4 = t3$t[1], b_mom = t3$est[5], t_mom = t3$t[5])
}
tab_s <- rbindlist(lapply(names(snames), function(k) cbind(strategy = snames[k], perf(k))))
tab_s[, frac_long := c(1, mean(fm$fl_nv), mean(fm$fl_nv), mean(fm$fl_tsh))]
fwrite(tab_s, "output/strategies.csv")
cat("\n== strategies, ann. pct ==\n"); print(tab_s[, lapply(.SD, function(z) if (is.numeric(z)) round(z, 2) else z)])

# legs of strategies 3 and 4
legs <- rbindlist(list(
  cbind(strategy = "TSMOM no vol scaling", leg = c("long", "short", "long - short"), rbindlist(lapply(c("nv_long", "nv_short", "tsmom_nv"), perf))),
  cbind(strategy = "TSH", leg = c("long", "short", "long - short"), rbindlist(lapply(c("tsh_long", "tsh_short", "tsh"), perf)))))
fwrite(legs, "output/legs.csv")
cat("\n== legs ==\n"); print(legs[, .(strategy, leg, mean = round(mean, 2), t_mean = round(t_mean, 2), alpha_c4 = round(alpha_c4, 2), t_c4 = round(t_c4, 2))])

# tsmom_nv - tsh
fm[, dnv := tsmom_nv - tsh]
dm_ <- tn(lm(dnv ~ 1, fm))
dif <- data.table(mean_ann = 1200 * mean(fm$dnv), t = dm_$t[1], sd_ann = 100 * sqrt(12) * sd(fm$dnv))
cat("\nTSMOM(no scaling) - TSH: mean", round(dif$mean_ann, 2), "pct p.a., NW t", round(dif$t, 2), "\n")
fwrite(dif, "output/diff_nv_tsh.csv")
dif_c4 <- tn(lm(dnv ~ mkt + smb + hml + mom, fm))
cat("  alpha diff C4:", round(1200 * dif_c4$est[1], 2), " t", round(dif_c4$t[1], 2), "\n")

# how often tsh is long each industry
lg <- sg[, .(share_long_tsh = mean(sgm > 0), share_long_12m = mean(sg12 > 0),
             last_short_tsh = if (any(sgm < 0)) format(max(date[sgm < 0]), "%Y-%m") else "never"), by = ind]
fwrite(lg, "output/long_share.csv")
cat("TSH long share by industry: min", round(min(lg$share_long_tsh), 2), "mean", round(mean(lg$share_long_tsh), 2), "max", round(max(lg$share_long_tsh), 2), "\n")

# beyond the task: the 40%/sigma scaling of strategy 2 without the 12m signal (tsh and 1/N scaled the same way)
# if these match strategy 2, the gain of 2 over 3 is the scaling, not the signal
vs <- sg[, .(tsh_sc = sum(sgm * 0.4 / sig / S * rnext), ew_sc = sum(0.4 / sig / S * rnext)), by = t]
fm <- merge(fm, vs, by = "t")
vnames <- c(tsmom_nv = "TSMOM no vol scaling", tsmom = "TSMOM", tsh_sc = "TSH, vol-scaled", ew_sc = "1/N, vol-scaled")
tab_v <- rbindlist(lapply(names(vnames), function(k) cbind(strategy = vnames[k], perf(k), maxdd = 100 * dd(fm[[k]]))))
d_v <- tn(lm(I(tsmom - tsh_sc) ~ 1, fm))
tab_v[, `:=`(diff_tsmom = c(NA, NA, 1200 * mean(fm$tsmom - fm$tsh_sc), 1200 * mean(fm$tsmom - fm$ew_sc)),
             t_diff = c(NA, NA, d_v$t[1], tn(lm(I(tsmom - ew_sc) ~ 1, fm))$t[1]))]
fwrite(tab_v, "output/vol_scaling.csv")
cat("\n== vol scaling without the signal ==\n"); print(tab_v[, .(strategy, mean = round(mean, 2), t_mean = round(t_mean, 2), vol = round(vol, 1), sr = round(sr, 2),
                                                                  maxdd = round(maxdd, 0), alpha_c4 = round(alpha_c4, 2), diff_tsmom = round(diff_tsmom, 2), t_diff = round(t_diff, 2))])

# HLWZ eq. (16): with no predictability, Pr(r_{t-12,t} > 0) = Phi(sqrt(12) mu / sigma), so TSMOM is long high-SR industries
pl <- data.table(ind = inds, sr_m = colMeans(rm) / apply(rm, 2, sd))
pl[, p_iid := pnorm(sqrt(12) * sr_m)]
pl <- merge(pl, lg[, .(ind, share_long_12m)], by = "ind")[order(-p_iid)]
fwrite(pl, "output/prob_long.csv")
cat("eq. (16): predicted long share", round(100 * mean(pl$p_iid), 1), "% vs actual", round(100 * mean(pl$share_long_12m), 1),
    "%, corr across industries", round(cor(pl$p_iid, pl$share_long_12m), 2), "\n")

# transaction costs: same one-way cost for every strategy, applied to the weight change
cost_bp <- 10
tc <- sg[, .(t, ind, w_ew, w_tsmom, w_nv, w_tsh)]
setkey(tc, ind, t)
turn <- tc[, .(t = t[-1], ew = abs(diff(w_ew)), tsmom = abs(diff(w_tsmom)), tsmom_nv = abs(diff(w_nv)), tsh = abs(diff(w_tsh))), by = ind][, lapply(.SD, sum), by = t, .SDcols = names(snames)]
turn <- merge(fm[, .(t)], turn, by = "t", all.x = TRUE)
net <- rbindlist(lapply(names(snames), function(k) {
  tt <- turn[[k]]; tt[is.na(tt)] <- 0
  y <- fm[[k]] - cost_bp / 1e4 * tt
  data.table(strategy = snames[k], turnover = 12 * mean(tt), sr_gross = sqrt(12) * mean(fm[[k]]) / sd(fm[[k]]), sr_net = sqrt(12) * mean(y) / sd(y),
             mean_net = 1200 * mean(y))
}))
fwrite(net, "output/costs.csv")
cat("\n== costs (", cost_bp, "bp one-way) ==\n"); print(net[, lapply(.SD, function(z) if (is.numeric(z)) round(z, 2) else z)])

# cost grid, and the break-even one-way cost at which the net SR of TSMOM falls to that of TSH
srn <- function(k, c) { tt <- turn[[k]]; tt[is.na(tt)] <- 0; y <- fm[[k]] - c / 1e4 * tt; sqrt(12) * mean(y) / sd(y) }
cgrid <- c(0, 5, 10, 25, 50)
cg <- cbind(data.table(strategy = snames, turnover = net$turnover), as.data.table(sapply(cgrid, function(c) sapply(names(snames), srn, c = c))))
setnames(cg, c("strategy", "turnover", paste0("bp", cgrid)))
fwrite(cg, "output/cost_grid.csv")
be_f <- function(c) srn("tsmom", c) - srn("tsh", c)
be <- if (be_f(0) > 0 && be_f(1000) < 0) uniroot(be_f, c(0, 1000))$root else NA
cat("cost grid (SR net):\n"); print(cg[, lapply(.SD, function(z) if (is.numeric(z)) round(z, 2) else z)])
cat("break-even one-way cost, TSMOM vs TSH:", round(be, 1), "bp\n")


# ---- task 1: pooled regressions, h = 1 ... 60 ----
reg1 <- rbindlist(lapply(1:60, function(h) {
  d <- panel[, .(t, y = r / sig_lag, x = shift(r, h) / shift(sig, h + 1), sx = sign(shift(r, h))), by = ind][complete.cases(y, x)]
  m1 <- lm(y ~ x, d); m2 <- lm(y ~ sx, d)
  c1 <- coeftest(m1, vcov. = vcovCL(m1, cluster = d$t)); c2 <- coeftest(m2, vcov. = vcovCL(m2, cluster = d$t))
  data.table(h = h, nobs = nrow(d), b_ret = c1[2, 1], t_ret = c1[2, 3], b_sign = c2[2, 1], t_sign = c2[2, 3])
}))
fwrite(reg1, "output/pooled_by_lag.csv")
cat("\n== task 1: t-stats by lag ==\n"); print(round(reg1[h %in% c(1, 3, 6, 9, 12, 13, 18, 24, 36, 48, 60), .(h, t_ret, t_sign)], 2))
cat("lags 1-12 with t > 1.96: ret", sum(reg1[h <= 12, t_ret] > 1.96), "sign", sum(reg1[h <= 12, t_sign] > 1.96),
    "; lags 13-60 with t < -1.96: ret", sum(reg1[h > 12, t_ret] < -1.96), "sign", sum(reg1[h > 12, t_sign] < -1.96), "\n")

# joint tests by block of lags (60 single t-stats give about 3 false positives at 5%): all lags of a block in one
# regression, t-stat of the sum of the slopes and wald p-value of all slopes = 0, clustered by month
blk <- list("1-12" = 1:12, "13-24" = 13:24, "25-60" = 25:60)
jl <- rbindlist(lapply(names(blk), function(b) {
  hs <- blk[[b]]
  d <- copy(panel[, .(ind, t, r, sig, sig_lag)])
  for (h in hs) d[, paste0("x", h) := shift(r, h) / shift(sig, h + 1), by = ind]
  d[, y := r / sig_lag]
  d <- d[complete.cases(d[, c("y", paste0("x", hs)), with = FALSE])]
  m <- lm(reformulate(paste0("x", hs), "y"), d)
  V <- vcovCL(m, cluster = d$t)[-1, -1]; bb <- coef(m)[-1]
  data.table(lags = b, nobs = nrow(d), sum_b = sum(bb), t_sum = sum(bb) / sqrt(sum(V)),
             wald_p = 1 - pchisq(drop(bb %*% solve(V, bb)), length(hs)))
}))
fwrite(jl, "output/lag_blocks.csv")
cat("\n== joint tests by lag block ==\n"); print(jl[, lapply(.SD, function(z) if (is.numeric(z)) round(z, 4) else z)])


# ---- task 2: asset by asset ----
reg2 <- rbindlist(lapply(inds, function(s) {
  d <- panel[ind == s & !is.na(r12) & !is.na(rnext)]     # t = 12 ... n - 1, longest sample
  m <- lm(rnext ~ r12, d); z <- tn(m)
  z50 <- tn(lm(rnext ~ r12, d[IND.M$date[t + 1] >= as.Date("1950-01-01")]))   # same slope, returns from 1950
  # oos: expanding window, forecasts for month t + 1 >= jan 1950, info up to t only
  tt <- d$t[IND.M$date[d$t + 1] >= as.Date("1950-01-01")]
  e_reg <- e_mean <- cw <- numeric(length(tt))
  for (i in seq_along(tt)) {
    t0 <- tt[i]
    tr <- d[t <= t0 - 1]                                  # pairs (r12_u, r_u+1) with u + 1 <= t0
    b <- cov(tr$rnext, tr$r12) / var(tr$r12); a <- mean(tr$rnext) - b * mean(tr$r12)
    f1 <- a + b * d[t == t0, r12]
    f0 <- mean(panel[ind == s & t <= t0, r])              # hist mean of all excess rets up to t0
    y <- d[t == t0, rnext]
    e_reg[i] <- y - f1; e_mean[i] <- y - f0
    cw[i] <- e_mean[i]^2 - (e_reg[i]^2 - (f0 - f1)^2)
  }
  cwm <- lm(cw ~ 1); cwt <- coeftest(cwm)[1, 3]
  ds <- d[!is.na(sig) & !is.na(sig_lag)]                  # same regression on vol-scaled returns (as in the pooled test)
  zs <- tn(lm(I(rnext / sig) ~ I(r12 / sig_lag), ds))
  data.table(ind = s, slope = coef(m)[2], t_nw = z$t[2], t_nw50 = z50$t[2], r2 = 100 * summary(m)$r.squared,
             slope_sc = zs$est[2], t_nw_sc = zs$t[2],
             r2_oos = 100 * (1 - sum(e_reg^2) / sum(e_mean^2)), cw_t = cwt, cw_p = 1 - pnorm(cwt), n_oos = length(tt))
}))
fwrite(reg2, "output/asset_by_asset.csv")
cat("\n== task 2 ==\n"); print(reg2[, lapply(.SD, function(z) if (is.numeric(z)) round(z, 3) else z)])
cat("significant slopes: 10%:", sum(abs(reg2$t_nw) > 1.645), " 5%:", sum(abs(reg2$t_nw) > 1.96),
    "; positive & significant 5%:", sum(reg2$t_nw > 1.96), "\n")
cat("vol-scaled slopes: significant 5%:", sum(abs(reg2$t_nw_sc) > 1.96), " 10%:", sum(abs(reg2$t_nw_sc) > 1.645),
    "; positive:", sum(reg2$slope_sc > 0), "; mean NW t raw / scaled:", round(mean(reg2$t_nw), 2), round(mean(reg2$t_nw_sc), 2), "\n")
cat("OOS R2 > 0:", sum(reg2$r2_oos > 0), "; CW p < 0.10:", sum(reg2$cw_p < 0.10), " p < 0.05:", sum(reg2$cw_p < 0.05),
    "; mean OOS R2:", round(mean(reg2$r2_oos), 2), "\n")


# ---- task 3: fixed effects ----
# task text: predictor r_{t-12,t} / sigma_{t-1}, dependent r_{t+1} / sigma_t
d3 <- panel[!is.na(sig_lag) & !is.na(r12) & !is.na(rnext), .(ind, t, y = rnext / sig, x = r12 / sig_lag)]
m_p <- lm(y ~ x, d3)
d3[, `:=`(yd = y - mean(y), xd = x - mean(x)), by = ind]
m_f <- lm(yd ~ xd - 1, d3)
cl <- function(m) coeftest(m, vcov. = vcovCL(m, cluster = d3$t))
cp <- cl(m_p); cf <- cl(m_f)
# decomposition of the pooled slope: within-industry and between-industry (industry means) parts
x_bar <- mean(d3$x)
sxy_w <- sum(d3$xd * d3$yd); sxx_w <- sum(d3$xd^2)
bm <- d3[, .(mx = mean(x) - x_bar, my = mean(y) - mean(d3$y), n = .N), by = ind]
sxy_b <- sum(bm$n * bm$mx * bm$my); sxx_b <- sum(bm$n * bm$mx^2)
tab3 <- data.table(spec = c("pooled, as in MOP", "industry means removed"), slope = c(cp[2, 1], cf[1, 1]), t_cluster = c(cp[2, 3], cf[1, 3]), nobs = nrow(d3))
fwrite(tab3, "output/fixed_effects.csv")
dec <- data.table(beta_pooled = coef(m_p)[2], beta_within = sxy_w / sxx_w, between_share_xy = sxy_b / (sxy_w + sxy_b), between_share_xx = sxx_b / (sxx_w + sxx_b))
fwrite(dec, "output/fe_decomposition.csv")
cat("\n== task 3 ==\n"); print(tab3); print(dec)
# same with the single lagged month, h = 12, as in MOP eq. (2) -> check value: matches reg1 at h = 12
d3b <- panel[, .(t, y = r / sig_lag, x = shift(r, 12) / shift(sig, 13)), by = ind][complete.cases(y, x)]
stopifnot(abs(coeftest(lm(y ~ x, d3b), vcov. = vcovCL(lm(y ~ x, d3b), cluster = d3b$t))[2, 3] - reg1[h == 12, t_ret]) < 1e-8)
d3b[, `:=`(yd = y - mean(y), xd = x - mean(x)), by = ind]
m_fb <- lm(yd ~ xd - 1, d3b)
cat("h = 12 single month: FE t =", round(coeftest(m_fb, vcov. = vcovCL(m_fb, cluster = d3b$t))[1, 3], 2), " pooled t =", round(reg1[h == 12, t_ret], 2), "\n")
# fe t-stat by lag, for the chart
reg3 <- rbindlist(lapply(1:60, function(h) {
  d <- panel[, .(t, y = r / sig_lag, x = shift(r, h) / shift(sig, h + 1)), by = ind][complete.cases(y, x)]
  d[, `:=`(yd = y - mean(y), xd = x - mean(x)), by = ind]
  m <- lm(yd ~ xd - 1, d)
  data.table(h = h, t_fe = coeftest(m, vcov. = vcovCL(m, cluster = d$t))[1, 3])
}))
reg1 <- merge(reg1, reg3, by = "h")
# sharpe ratios of the industries, full sample and strategy sample
sr_ind <- data.table(ind = inds, sr_full = sqrt(12) * colMeans(rm) / apply(rm, 2, sd),
                     sr_eval = { z <- rm[fm$t + 1, ]; sqrt(12) * colMeans(z) / apply(z, 2, sd) })
fwrite(sr_ind, "output/sharpe_industries.csv")
cat("Sharpe ratios of the 17 industries: min", round(min(sr_ind$sr_full), 2), "max", round(max(sr_ind$sr_full), 2),
    "sd", round(sd(sr_ind$sr_full), 2), "mean", round(mean(sr_ind$sr_full), 2), "\n")
# test: equal sharpe ratios? (not rejected would mean no fixed effect) - asset-by-asset t-stats of the mean
cat("annualised t-stats of the means: min", round(min(sr_ind$sr_full * sqrt(n / 12)), 2), "max", round(max(sr_ind$sr_full * sqrt(n / 12)), 2), "\n")


# does the pooled evidence depend on the 1930s or on scaling? same regression from different start months, raw and scaled
rob <- rbindlist(lapply(c("1927-07", "1940-01", "1950-01"), function(f0) {
  d <- panel[!is.na(sig_lag) & !is.na(r12) & !is.na(rnext) & format(date, "%Y-%m") >= f0]
  one <- function(y, x, fe) {
    dd <- data.table(ind = d$ind, t = d$t, y = y, x = x)
    if (fe) dd[, `:=`(y = y - mean(y), x = x - mean(x)), by = ind]
    m <- if (fe) lm(y ~ x - 1, dd) else lm(y ~ x, dd)
    z <- coeftest(m, vcov. = vcovCL(m, cluster = dd$t)); z[nrow(z), c(1, 3)]
  }
  a <- one(d$rnext / d$sig, d$r12 / d$sig_lag, FALSE); b <- one(d$rnext / d$sig, d$r12 / d$sig_lag, TRUE); c0 <- one(d$rnext, d$r12, FALSE)
  data.table(from = f0, slope_scaled = a[1], t_scaled = a[2], t_scaled_fe = b[2], slope_raw = c0[1], t_raw = c0[2])
}))
fwrite(rob, "output/pooled_robustness.csv")
cat("\n== pooled slope, 12m cumulative predictor, by start ==\n"); print(rob[, lapply(.SD, function(z) if (is.numeric(z)) round(z, 4) else z)])
stopifnot(abs(rob[from == "1927-07", t_scaled] - tab3$t_cluster[1]) < 1e-6)


# ---- task 5: crises and sub-samples ----
q <- copy(fm)
q[, qtr := paste0(format(rdate, "%Y"), "-Q", (as.integer(format(rdate, "%m")) - 1) %/% 3 + 1)]
qq <- q[, .(tsmom = prod(1 + tsmom) - 1, mkt = prod(1 + mkt) - 1, nm = .N), by = qtr][nm == 3]
mq <- lm(tsmom ~ mkt + I(mkt^2), qq); zq <- tn(mq, lag = 2)
cat("\n== task 5: quadratic fit, quarterly ==\n"); print(round(cbind(est = zq$est, t = zq$t), 3))
# curvature by sub-period, and without 1932-33 (two quarters with market +78% and +91% carry most of the fit)
qq[, yr := as.integer(substr(qtr, 1, 4))]
qsub <- list("full sample" = qq$yr > 0, "1927-1945" = qq$yr <= 1945, "1946-2026" = qq$yr >= 1946, "1985-2009 (MOP)" = qq$yr >= 1985 & qq$yr <= 2009,
             "2010-2026" = qq$yr >= 2010, "full, without 1932-33" = !qq$yr %in% 1932:1933)
smile_sub <- rbindlist(lapply(names(qsub), function(p) {
  z <- tn(lm(tsmom ~ mkt + I(mkt^2), qq[qsub[[p]]]), lag = 2)
  data.table(period = p, n = sum(qsub[[p]]), b_mkt = z$est[2], t_mkt = z$t[2], c_sq = z$est[3], t_sq = z$t[3])
}))
fwrite(smile_sub, "output/smile_subsamples.csv"); print(smile_sub[, lapply(.SD, function(z) if (is.numeric(z)) round(z, 2) else z)])
lo <- quantile(qq$mkt, .1); hi <- quantile(qq$mkt, .9)
ext <- data.table(group = c("worst 10% market quarters", "middle", "best 10% market quarters"),
                  tsmom = 100 * c(mean(qq[mkt <= lo, tsmom]), mean(qq[mkt > lo & mkt < hi, tsmom]), mean(qq[mkt >= hi, tsmom])),
                  mkt = 100 * c(mean(qq[mkt <= lo, mkt]), mean(qq[mkt > lo & mkt < hi, mkt]), mean(qq[mkt >= hi, mkt])),
                  n = c(sum(qq$mkt <= lo), sum(qq$mkt > lo & qq$mkt < hi), sum(qq$mkt >= hi)))
fwrite(ext, "output/extreme_quarters.csv"); print(ext)
fwrite(data.table(term = c("const", "mkt", "mkt^2"), est = zq$est, t_nw = zq$t, n = nrow(qq)), "output/quadratic_fit.csv")

per <- list("1927-08 to 1984-12" = c("1927-08-01", "1984-12-31"), "1985-01 to 2009-12" = c("1985-01-01", "2009-12-31"),
            "2010-01 to 2026-09" = c("2010-01-01", "2026-09-30"), "full sample" = c("1927-08-01", "2026-09-30"))
sub <- rbindlist(lapply(names(per), function(p) {
  d <- fm[rdate >= as.Date(per[[p]][1]) & rdate <= as.Date(per[[p]][2])]
  data.table(period = p, months = nrow(d), `1/N` = sqrt(12) * mean(d$ew) / sd(d$ew), TSMOM = sqrt(12) * mean(d$tsmom) / sd(d$tsmom),
             `TSMOM no vol scaling` = sqrt(12) * mean(d$tsmom_nv) / sd(d$tsmom_nv), TSH = sqrt(12) * mean(d$tsh) / sd(d$tsh),
             mkt = sqrt(12) * mean(d$mkt) / sd(d$mkt))
}))
fwrite(sub, "output/sharpe_subsamples.csv")
cat("\n== sharpe ratios by period ==\n"); print(sub[, lapply(.SD, function(z) if (is.numeric(z)) round(z, 2) else z)])
# t-stats of the sharpe difference tsmom - 1/N in the paper sample are not needed; keep means and t for tsmom by period
sub_t <- rbindlist(lapply(names(per), function(p) {
  d <- fm[rdate >= as.Date(per[[p]][1]) & rdate <= as.Date(per[[p]][2])]
  data.table(period = p, tsmom_mean = 1200 * mean(d$tsmom), tsmom_t = tn(lm(tsmom ~ 1, d))$t[1],
             alpha_c4 = 1200 * tn(lm(tsmom ~ mkt + smb + hml + mom, d))$est[1], alpha_c4_t = tn(lm(tsmom ~ mkt + smb + hml + mom, d))$t[1],
             corr_mkt = cor(d$tsmom, d$mkt))
}))
fwrite(sub_t, "output/tsmom_by_period.csv"); print(sub_t[, lapply(.SD, function(z) if (is.numeric(z)) round(z, 2) else z)])

# strategies 1-4 yearly check of the 2008-09 episode
yr <- fm[, .(tsmom = prod(1 + tsmom) - 1, mkt = prod(1 + mkt) - 1), by = .(year = as.integer(format(rdate, "%Y")))]
cat("\nworst market years and tsmom:\n"); print(round(yr[order(mkt)][1:6], 3))
fwrite(yr, "output/yearly.csv")


# ---- check values against the papers ----
# MOP table 6: pooled monthly regression of the return on the past 12m return (no scaling), reported slope 0.019 (t = 3.57) for futures 1985-2009
dr <- panel[!is.na(r12) & !is.na(rnext), .(ind, t, y = rnext, x = r12)]
mr <- lm(y ~ x, dr); zr <- coeftest(mr, vcov. = vcovCL(mr, cluster = dr$t))
cat("\npooled raw slope of r(t+1) on r(t-12,t): ", round(zr[2, 1], 4), " t =", round(zr[2, 3], 2), " R2 =", round(100 * summary(mr)$r.squared, 2), "%\n")
# HLWZ table 10: equal-weighted tsm and tsh, 1986-2015, monthly pct
hl <- function(a, b) {
  d <- fm[rdate >= as.Date(a) & rdate <= as.Date(b)]
  pr <- function(x, nm) { z <- tn(lm(d[[x]] ~ 1)); c(mean = 100 * mean(d[[x]]), t = z$t[1]) }
  dd <- tn(lm(I(d$tsmom_nv - d$tsh) ~ 1))
  data.table(window = paste(substr(a, 1, 7), "to", substr(b, 1, 7)),
    tsm_ls = pr("tsmom_nv")[1], tsm_ls_t = pr("tsmom_nv")[2], tsm_long = pr("nv_long")[1], tsm_short = pr("nv_short")[1],
    tsh_ls = pr("tsh")[1], tsh_ls_t = pr("tsh")[2], tsh_long = pr("tsh_long")[1], tsh_short = pr("tsh_short")[1],
    diff = 100 * mean(d$tsmom_nv - d$tsh), diff_t = dd$t[1], diff_p = 2 * (1 - pnorm(abs(dd$t[1]))))
}
hlwz <- rbind(hl("1986-01-01", "2015-12-31"), hl("1985-01-01", "2009-12-31"), hl("1927-08-01", "2026-09-30"))
fwrite(hlwz, "output/hlwz_check.csv"); cat("\n== HLWZ table 10 on industries (monthly %) ==\n"); print(hlwz[, lapply(.SD, function(z) if (is.numeric(z)) round(z, 2) else z)])
# do the 17 industries have the same mean? welch anova (HLWZ table 3 does this for 55 futures)
av <- oneway.test(as.vector(rm) ~ factor(rep(inds, each = n)), var.equal = FALSE)
cat("Welch ANOVA, equal means across industries: F =", round(av$statistic, 2), " p =", signif(av$p.value, 3), "\n")
# welch treats the industries as independent samples, but they move together (avg corr 0.71), which makes mean
# differences more precise; wald test on the 16 differences vs Food with a NW (12 lags) long-run covariance
D <- rm[, -1] - rm[, 1]; mu_d <- colMeans(D); TT <- nrow(D)
e <- sweep(D, 2, mu_d); S0 <- crossprod(e) / TT
for (l in 1:12) { G <- crossprod(e[-(1:l), ], e[1:(TT - l), ]) / TT; S0 <- S0 + (1 - l / 13) * (G + t(G)) }
wald <- TT * drop(mu_d %*% solve(S0, mu_d)); wald_p <- 1 - pchisq(wald, ncol(D))
cat("Wald (NW, accounts for correlation), equal means: W =", round(wald, 2), " df =", ncol(D), " p =", signif(wald_p, 3), "\n")


# ---- task 6: tsmom as diversifier for the stock market ----
mix <- rbindlist(lapply(names(per), function(p) {
  d <- fm[rdate >= as.Date(per[[p]][1]) & rdate <= as.Date(per[[p]][2])]
  # ex-ante rule: fixed weights, rescale tsmom to the market's own volatility over the sample is look-ahead, so use raw tsmom (40% vol target per asset)
  sr <- function(x) sqrt(12) * mean(x) / sd(x)
  data.table(period = p, sr_mkt = sr(d$mkt), sr_tsmom = sr(d$tsmom), corr = cor(d$mkt, d$tsmom),
             sr_80_20 = sr(0.8 * d$mkt + 0.2 * d$tsmom), sr_50_50 = sr(0.5 * d$mkt + 0.5 * d$tsmom),
             vol_mkt = 100 * sqrt(12) * sd(d$mkt), vol_tsmom = 100 * sqrt(12) * sd(d$tsmom),
             sr_50_50_tsh = sr(0.5 * d$mkt + 0.5 * d$tsh))
}))
fwrite(mix, "output/diversifier.csv")
cat("\n== diversifier ==\n"); print(mix[, lapply(.SD, function(z) if (is.numeric(z)) round(z, 2) else z)])
# why futures should do better: single-industry TSMOM strategies, their average SR and average pairwise correlation;
# an equal-weight portfolio of S strategies with equal vol has SR of about avg SR x sqrt(S / (1 + (S - 1) rho))
si <- dcast(sg[, .(t, ind, ret = sg12 * 0.4 / sig * rnext)], t ~ ind, value.var = "ret")
sm <- as.matrix(si[, -1])
sr_si <- sqrt(12) * colMeans(sm) / apply(sm, 2, sd)
cs_ <- cor(sm); rho_si <- mean(cs_[upper.tri(cs_)])
sr_imp <- mean(sr_si) * sqrt(S / (1 + (S - 1) * rho_si)); sr_zero <- mean(sr_si) * sqrt(S)
cat("single-industry TSMOM: avg SR", round(mean(sr_si), 2), " avg corr", round(rho_si, 2), " implied portfolio SR", round(sr_imp, 2),
    " if uncorrelated", round(sr_zero, 2), "\n")
fwrite(data.table(ind = inds, sr = sr_si), "output/single_tsmom.csv")

# worst drawdown of tsmom and market
stopifnot(min(fm$tsmom) > -1)                         # drawdown formula needs every monthly return above -100%
cat("max drawdown, tsmom:", round(dd(fm$tsmom), 3), " market:", round(dd(fm$mkt), 3), " tsh:", round(dd(fm$tsh), 3), " 1/N:", round(dd(fm$ew), 3), "\n")
fwrite(data.table(strategy = c(snames, "Market"), maxdd = c(dd(fm$ew), dd(fm$tsmom), dd(fm$tsmom_nv), dd(fm$tsh), dd(fm$mkt))), "output/drawdowns.csv")


# ---- simulated data check ----
# 17 independent assets with the means and vols of the data; scenarios: (a) iid, no predictability, (b) iid but means spread out 4x (like the futures in HLWZ),
# (c) monthly ar(1) with true predictability, phi = 0.10
# expected: pooled slope rejects too often in (b) while the industry-means-removed slope does not; (c) has power and tsmom beats tsh
mu0 <- colMeans(rm); sdv <- apply(rm, 2, sd)
Tn <- 1190; nsim <- 150
one_sim <- function(phi, spread) {
  mu <- mean(mu0) + spread * (mu0 - mean(mu0))
  z <- matrix(rnorm(Tn * 17), Tn); r <- matrix(NA, Tn, 17)
  r[1, ] <- mu + sdv * z[1, ]
  for (t in 2:Tn) r[t, ] <- mu + phi * (r[t - 1, ] - mu) + sdv * sqrt(1 - phi^2) * z[t, ]
  r12 <- apply(r, 2, function(x) c(rep(NA, 11), sapply(12:Tn, function(t) prod(1 + x[(t - 11):t]) - 1)))
  rb <- apply(r, 2, function(x) cumsum(x) / seq_along(x))
  idx <- 12:(Tn - 1)
  y <- as.vector(sweep(r[idx + 1, ], 2, sdv, "/")); x <- as.vector(sweep(r12[idx, ], 2, sdv, "/"))
  g <- rep(1:17, each = length(idx)); tt <- rep(idx, 17)
  m1 <- lm(y ~ x); m2 <- lm(I(y - ave(y, g)) ~ I(x - ave(x, g)) - 1)
  t1 <- coeftest(m1, vcov. = vcovCL(m1, cluster = tt))[2, 3]; t2 <- coeftest(m2, vcov. = vcovCL(m2, cluster = tt))[1, 3]
  tsm <- rowMeans(sign(r12[idx, ]) * r[idx + 1, ]); tsh <- rowMeans(sign(rb[idx, ]) * r[idx + 1, ])
  c(b_pool = coef(m1)[2], b_fe = coef(m2)[1], t_pool = t1, t_fe = t2, d_ann = 1200 * mean(tsm - tsh))
}
# true pooled slope in scenario (c), standardised returns: sum(phi^(1:12)) / var of a 12m sum of ar(1) shocks
ph <- 0.10; th_slope <- sum(ph^(1:12)) / (12 + 2 * sum((12 - 1:11) * ph^(1:11)))
sc <- data.table(label = c("iid, no predictability", "iid, means spread 4x", "AR(1), phi = 0.10"), phi = c(0, 0, 0.10), spread = c(1, 4, 1))
sim <- rbindlist(lapply(seq_len(nrow(sc)), function(i) {
  o <- t(replicate(nsim, one_sim(sc$phi[i], sc$spread[i])))
  data.table(label = sc$label[i], b_pool = mean(o[, 1]), b_fe = mean(o[, 2]), t_pool = mean(o[, 3]), t_fe = mean(o[, 4]),
             rej_pool = mean(o[, 3] > 1.96), rej_fe = mean(o[, 4] > 1.96), tsmom_minus_tsh = mean(o[, 5]))
}))
fwrite(sim, "output/simulation.csv")
cat("\n== simulation,", nsim, "runs each; theoretical slope in (c) approx.", round(th_slope, 4), "==\n"); print(sim[, lapply(.SD, function(z) if (is.numeric(z)) round(z, 3) else z)])


# ---- numbers used in the slide text ----
fmt <- function(x, d = 2) formatC(x, format = "f", digits = d)
pf  <- function(p) if (p < 0.001) "<0.001" else fmt(p, 3)
nm <- c(
  nobsM = n, nobsS = nrow(fm), startS = format(min(fm$rdate), "%b %Y"), endS = format(max(fm$rdate), "%b %Y"),
  cmpMax = fmt(100 * max(abs(cmp)), 1), cmpShare = fmt(100 * mean(abs(cmp) > 0.005), 2),
  sigMin = fmt(min(sig[13:n, ]), 2), sigMax = fmt(max(sig[13:n, ]), 2),
  pooledTx = fmt(reg1[h == 12, t_ret], 1), poolFEx = fmt(reg1[h == 12, t_fe], 1),
  srMin = fmt(min(sr_ind$sr_full), 2), srMax = fmt(max(sr_ind$sr_full), 2), srSd = fmt(sd(sr_ind$sr_full), 2),
  cwSig = sum(reg2$cw_p < 0.10), slopeSigTen = sum(abs(reg2$t_nw) > 1.645), slopeSigFive = sum(abs(reg2$t_nw) > 1.96),
  oosPos = sum(reg2$r2_oos > 0), oosMean = fmt(mean(reg2$r2_oos), 2),
  tsmomSR = fmt(tab_s[strategy == "TSMOM", sr], 2), tshSR = fmt(tab_s[strategy == "TSH", sr], 2), ewSR = fmt(tab_s[strategy == "1/N", sr], 2),
  difT = fmt(dif$t, 2), difMean = fmt(dif$mean_ann, 2),
  simTheo = fmt(th_slope, 4), avgCor = fmt(avg_cor, 2), avgCorB = fmt(avg_cor85, 2), rawSlope = fmt(zr[2, 1], 3), robTforty = fmt(rob[from == "1940-01", t_scaled], 1), robTfifty = fmt(rob[from == "1950-01", t_scaled], 1), robRfifty = fmt(rob[from == "1950-01", t_raw], 1), robFEfifty = fmt(rob[from == "1950-01", t_scaled_fe], 1), rawT = fmt(zr[2, 3], 2), anovaP = signif(av$p.value, 2),
  feSlopeP = fmt(tab3$slope[1], 4), feTP = fmt(tab3$t_cluster[1], 2), feSlopeF = fmt(tab3$slope[2], 4), feTF = fmt(tab3$t_cluster[2], 2),
  feTPone = fmt(tab3$t_cluster[1], 1), feTFone = fmt(tab3$t_cluster[2], 1), feSlopeShort = fmt(tab3$slope[2], 3),
  betweenShare = fmt(100 * dec$between_share_xy, 0),
  waldW = fmt(wald, 1), waldP = pf(wald_p),
  jlSumA = fmt(jl$sum_b[1], 3), jlTA = fmt(jl$t_sum[1], 2), jlPA = pf(jl$wald_p[1]),
  jlSumB = fmt(jl$sum_b[2], 3), jlTB = fmt(jl$t_sum[2], 2), jlPB = pf(jl$wald_p[2]),
  jlSumC = fmt(jl$sum_b[3], 3), jlTC = fmt(jl$t_sum[3], 2), jlPC = pf(jl$wald_p[3]),
  costBE = if (is.na(be)) "none" else fmt(be, 0),
  srSingle = fmt(mean(sr_si), 2), rhoSingle = fmt(rho_si, 2), srImplied = fmt(sr_imp, 2), srZero = fmt(sr_zero, 2),
  carsTfifty = fmt(reg2[ind == "Cars", t_nw50], 2), durblTfifty = fmt(reg2[ind == "Durbl", t_nw50], 2),
  slopeSigFifty = sum(abs(reg2$t_nw50) > 1.645),
  slopePos = sum(reg2$slope > 0), slopeSigFiveSc = sum(abs(reg2$t_nw_sc) > 1.96), slopePosSc = sum(reg2$slope_sc > 0),
  tMeanRaw = fmt(mean(reg2$t_nw), 1), tMeanSc = fmt(mean(reg2$t_nw_sc), 1),
  rsqMin = fmt(min(reg2$r2), 1), rsqMax = fmt(max(reg2$r2), 1), tIndep = fmt(sum(reg2$t_nw_sc) / sqrt(nrow(reg2)), 0),
  carsOos = fmt(reg2[ind == "Cars", r2_oos], 2), carsCwp = fmt(reg2[ind == "Cars", cw_p], 3),
  nvSR = fmt(tab_v[strategy == "TSMOM no vol scaling", sr], 2), tshScSR = fmt(tab_v[strategy == "TSH, vol-scaled", sr], 2), ewScSR = fmt(tab_v[strategy == "1/N, vol-scaled", sr], 2),
  tshScDiff = fmt(tab_v[strategy == "TSH, vol-scaled", diff_tsmom], 1), tshScT = fmt(tab_v[strategy == "TSH, vol-scaled", t_diff], 2),
  probIid = fmt(100 * mean(pl$p_iid), 0), probAct = fmt(100 * mean(pl$share_long_12m), 0), probCor = fmt(cor(pl$p_iid, pl$share_long_12m), 2),
  smileC = fmt(unname(zq$est[3]), 2), smileT = fmt(unname(zq$t[3]), 1),
  smileNoDep = fmt(smile_sub[period == "full, without 1932-33", c_sq], 2), smileNoDepT = fmt(smile_sub[period == "full, without 1932-33", t_sq], 1),
  smileMop = fmt(smile_sub[period == "1985-2009 (MOP)", c_sq], 2), smileMopT = fmt(smile_sub[period == "1985-2009 (MOP)", t_sq], 1)
)
writeLines(paste0("\\newcommand{\\n", names(nm), "}{", nm, "}"), "output/tables/numbers.tex")


# ---- tables for the slides ----
st  <- function(t) ifelse(abs(t) > 2.58, "$^{***}$", ifelse(abs(t) > 1.96, "$^{**}$", ifelse(abs(t) > 1.645, "$^{*}$", "")))
f2  <- function(x, d = 2) formatC(x, format = "f", digits = d)
tex <- function(x, file, al = c("l", rep("r", ncol(x) - 1))) writeLines(kable(x, "latex", booktabs = TRUE, escape = FALSE, linesep = "", align = al), file.path("output/tables", file))

tex(data.table(Series = ds$ind, `Mean (\\% p.a.)` = f2(ds$mean_ann, 1), `Vol (\\% p.a.)` = f2(ds$vol_ann, 1), SR = f2(ds$sr),
               `Min (\\%)` = f2(ds$min, 1), `Min month` = ds$min_date, `Max (\\%)` = f2(ds$max, 1), `Max month` = ds$max_date, Skew = f2(ds$skew)), "tab_data.tex")

tex(data.table(Strategy = tab_s$strategy, `Mean` = paste0(f2(tab_s$mean), st(tab_s$t_mean)), `t` = f2(tab_s$t_mean), Vol = f2(tab_s$vol, 1), SR = f2(tab_s$sr), Skew = f2(tab_s$skew),
               `$\\alpha$ CAPM` = paste0(f2(tab_s$alpha_capm), st(tab_s$t_capm)), `t ` = f2(tab_s$t_capm),
               `$\\alpha$ 4F` = paste0(f2(tab_s$alpha_c4), st(tab_s$t_c4)), `t  ` = f2(tab_s$t_c4), `UMD $\\beta$` = f2(tab_s$b_mom), `\\% long` = f2(100 * tab_s$frac_long, 0)), "tab_strategies.tex")

tex(data.table(Strategy = legs$strategy, Leg = legs$leg, Mean = paste0(f2(legs$mean), st(legs$t_mean)), t = f2(legs$t_mean), Vol = f2(legs$vol, 1), SR = f2(legs$sr),
               `$\\alpha$ 4F` = paste0(f2(legs$alpha_c4), st(legs$t_c4)), `t ` = f2(legs$t_c4)), "tab_legs.tex")

tex(data.table(Industry = reg2$ind, Slope = f2(reg2$slope, 3), `NW t` = paste0(f2(reg2$t_nw), st(reg2$t_nw)), `NW t from 1950` = paste0(f2(reg2$t_nw50), st(reg2$t_nw50)), `NW t, vol-scaled` = paste0(f2(reg2$t_nw_sc), st(reg2$t_nw_sc)), `$R^2$ (\\%)` = f2(reg2$r2, 2),
               `$R^2_{OOS}$ (\\%)` = f2(reg2$r2_oos, 2), `CW p` = f2(reg2$cw_p, 3)), "tab_asset.tex")

tex(data.table(Specification = tab3$spec, Slope = f2(tab3$slope, 3), `t (month-clustered)` = f2(tab3$t_cluster)), "tab_fe.tex")

tex(data.table(Period = sub$period, Months = sub$months, `1/N` = f2(sub$`1/N`), TSMOM = f2(sub$TSMOM), `TSMOM no vol sc.` = f2(sub$`TSMOM no vol scaling`), TSH = f2(sub$TSH), `Market` = f2(sub$mkt)), "tab_sub.tex")

tex(data.table(Period = mix$period, `SR market` = f2(mix$sr_mkt), `SR TSMOM` = f2(mix$sr_tsmom), Corr = f2(mix$corr), `SR 80/20` = f2(mix$sr_80_20), `SR 50/50` = f2(mix$sr_50_50)), "tab_mix.tex")

tex(data.table(`Strategy` = cg$strategy, `Turnover (x p.a.)` = f2(cg$turnover, 1), `SR gross` = f2(cg$bp0), `5 bp` = f2(cg$bp5), `10 bp` = f2(cg$bp10),
               `25 bp` = f2(cg$bp25), `50 bp` = f2(cg$bp50)), "tab_costs.tex")

tex(data.table(Industry = lg$ind, `TSH long (\\%)` = f2(100 * lg$share_long_tsh, 0), `TSH last short` = lg$last_short_tsh,
               `TSMOM long (\\%)` = f2(100 * lg$share_long_12m, 0)), "tab_long.tex")

tex(data.table(Strategy = tab_v$strategy, Signal = c("12m sign", "12m sign", "sign of mean", "none (long)"), Scaling = c("none", "$40\\%/\\sigma$", "$40\\%/\\sigma$", "$40\\%/\\sigma$"),
               Mean = paste0(f2(tab_v$mean), st(tab_v$t_mean)), Vol = f2(tab_v$vol, 1), SR = f2(tab_v$sr), `Max DD` = f2(tab_v$maxdd, 0),
               `$\\alpha$ 4F` = paste0(f2(tab_v$alpha_c4), st(tab_v$t_c4)), `TSMOM $-$ it` = ifelse(is.na(tab_v$diff_tsmom), "", paste0(f2(tab_v$diff_tsmom), st(tab_v$t_diff))),
               `t ` = ifelse(is.na(tab_v$t_diff), "", f2(tab_v$t_diff))), "tab_volscale.tex", al = c("l", "l", "l", rep("r", 7)))

tex(data.table(Industry = pl$ind, `SR (p.a.)` = f2(sqrt(12) * pl$sr_m), `Predicted long (\\%)` = f2(100 * pl$p_iid, 0), `Actual long (\\%)` = f2(100 * pl$share_long_12m, 0)), "tab_problong.tex")

tex(data.table(Period = smile_sub$period, Quarters = smile_sub$n, `Market` = paste0(f2(smile_sub$b_mkt), st(smile_sub$t_mkt)), `t` = f2(smile_sub$t_mkt),
               `Market$^2$` = paste0(f2(smile_sub$c_sq), st(smile_sub$t_sq)), `t ` = f2(smile_sub$t_sq)), "tab_smile_sub.tex")

tex(data.table(Lags = jl$lags, Obs = jl$nobs, `Sum of slopes` = f2(jl$sum_b, 3), `t (sum)` = paste0(f2(jl$t_sum), st(jl$t_sum)),
               `Wald p (all = 0)` = sapply(jl$wald_p, pf)), "tab_lags.tex")

tex(data.table(Scenario = sim$label, `Slope` = f2(sim$b_pool, 3), `Slope FE` = f2(sim$b_fe, 3), `Rej. (\\%)` = f2(100 * sim$rej_pool, 0),
               `Rej. FE (\\%)` = f2(100 * sim$rej_fe, 0), `TSMOM$-$TSH (\\% p.a.)` = f2(sim$tsmom_minus_tsh)), "tab_sim.tex")


# ---- charts ----
grid <- "#D9D9D9"; wublue <- "#0096D3"; navy <- "#002350"; red <- "#C8102E"; grey <- "#7F7F7F"
theme_set(theme_minimal(base_size = 11) +
  theme(panel.grid.minor = element_blank(), panel.grid.major = element_line(colour = grid, linewidth = 0.3),
        legend.position = "bottom", legend.title = element_blank(), plot.title = element_text(face = "bold", size = 11)))
save <- function(p, name, w = 4.6, h = 3.5) {
  ggsave(file.path("output/figures", paste0(name, ".pdf")), p, width = w, height = h)
  ggsave(file.path("output/figures", paste0(name, ".png")), p, width = w, height = h, dpi = 200)
}

# data: equal-weight monthly excess return and histogram
g1 <- ggplot(data.table(date = IND.M$date, r = 100 * ew_all), aes(date, r)) + geom_line(colour = wublue, linewidth = 0.3) +
  labs(x = NULL, y = "% per month", title = "Equal-weight excess return, 17 industries")
g2 <- ggplot(data.table(r = 100 * as.vector(rm)), aes(r)) + geom_histogram(bins = 80, fill = wublue, colour = "white", linewidth = 0.1) +
  coord_cartesian(xlim = c(-30, 40)) + labs(x = "monthly excess return, %", y = "count", title = "All industries pooled")
save(g1, "data_ts"); save(g2, "data_hist")

# task 1: t-stats by lag
tl <- melt(reg1[, .(h, `scaled return (eq. 2)` = t_ret, `sign (eq. 3)` = t_sign)], id.vars = "h")
g <- ggplot(tl, aes(h, value)) + geom_col(fill = wublue, width = 0.8) +
  geom_hline(yintercept = c(-1.96, 1.96), colour = red, linetype = "dashed", linewidth = 0.3) +
  facet_wrap(~variable, ncol = 1) + labs(x = "lag h (months)", y = "t-statistic (clustered by month)")
save(g, "t_by_lag")
tl2 <- melt(reg1[, .(h, `pooled` = t_ret, `industry means removed` = t_fe)], id.vars = "h")
g <- ggplot(tl2, aes(h, value, colour = variable)) + geom_line(linewidth = 0.6) + geom_point(size = 0.8) +
  geom_hline(yintercept = c(-1.96, 1.96), colour = grey, linetype = "dashed", linewidth = 0.3) +
  scale_colour_manual(values = c(wublue, red)) + labs(x = "lag h (months)", y = "t-statistic")
save(g, "t_fe_by_lag")

# task 2: oos r2
g <- ggplot(reg2, aes(reorder(ind, r2_oos), r2_oos, fill = cw_p < 0.10)) + geom_col() + coord_flip() +
  scale_fill_manual(values = c(`FALSE` = grey, `TRUE` = wublue), labels = c("n.s.", "CW p < 0.10")) +
  labs(x = NULL, y = expression(R[OOS]^2 ~ "vs historical mean (%), forecasts from 1950"))
save(g, "oos_r2")
g <- ggplot(reg2, aes(reorder(ind, t_nw), t_nw)) + geom_col(fill = wublue) + coord_flip() +
  geom_hline(yintercept = c(-1.96, 1.96), colour = red, linetype = "dashed", linewidth = 0.3) + labs(x = NULL, y = "Newey-West t-stat of the 12m slope")
save(g, "asset_t")
tl3 <- melt(reg2[, .(ind, `unscaled (the task)` = t_nw, `vol-scaled` = t_nw_sc)], id.vars = "ind")
g <- ggplot(tl3, aes(reorder(ind, value, FUN = max), value, fill = variable)) + geom_col(position = "dodge", width = 0.75) + coord_flip() +
  geom_hline(yintercept = c(-1.96, 1.96), colour = red, linetype = "dashed", linewidth = 0.3) +
  scale_fill_manual(values = c(grey, wublue)) + labs(x = NULL, y = "Newey-West t-stat of the 12m slope")
save(g, "asset_t_scaled")

# task 3: sharpe ratios of the industries
g <- ggplot(sr_ind, aes(reorder(ind, sr_full), sr_full)) + geom_col(fill = wublue) + coord_flip() +
  labs(x = NULL, y = "annualised Sharpe ratio, 1926-2026")
save(g, "sharpe_ind")

# task 4: cumulative returns
cs <- melt(fm[, .(date = rdate, `1/N` = ew, TSMOM = tsmom, `TSMOM no vol scaling` = tsmom_nv, TSH = tsh)], id.vars = "date")
cs[, cum := cumprod(1 + value), by = variable]
g <- ggplot(cs, aes(date, cum, colour = variable)) + geom_line(linewidth = 0.4) + scale_y_log10(labels = label_number(accuracy = 1)) +
  scale_colour_manual(values = c(grey, red, navy, wublue)) + labs(x = NULL, y = "growth of 1 in excess returns (log scale)") +
  guides(colour = guide_legend(nrow = 2))
save(g, "cum_returns")
fl <- melt(fm[, .(date = rdate, `TSMOM (12m sign)` = frollmean(fl_nv, 12, align = "right"), `TSH (sign of hist. mean)` = frollmean(fl_tsh, 12, align = "right"))], id.vars = "date")
g <- ggplot(fl, aes(date, 100 * value, colour = variable)) + geom_line(linewidth = 0.4) + scale_colour_manual(values = c(navy, wublue)) +
  labs(x = NULL, y = "% of industries held long (12m average)") + coord_cartesian(ylim = c(0, 100)) + guides(colour = guide_legend(nrow = 1))
save(g, "frac_long")

# task 5: crisis smile
g <- ggplot(qq, aes(100 * mkt, 100 * tsmom)) + geom_point(colour = wublue, alpha = 0.5, size = 1.2) +
  geom_smooth(method = "lm", formula = y ~ poly(x, 2), colour = red, fill = red, alpha = 0.15, linewidth = 0.7) +
  labs(x = "market excess return, quarterly (%)", y = "TSMOM return, quarterly (%)")
save(g, "smile")
sb <- melt(sub[period != "full sample", .(period, `1/N`, TSMOM, `TSMOM no vol scaling`, TSH)], id.vars = "period")
g <- ggplot(sb, aes(period, value, fill = variable)) + geom_col(position = "dodge") +
  scale_fill_manual(values = c(grey, red, navy, wublue)) + labs(x = NULL, y = "annualised Sharpe ratio") + guides(fill = guide_legend(nrow = 2))
save(g, "sr_periods")

# yearly tsmom vs market
g <- ggplot(yr, aes(100 * mkt, 100 * tsmom)) + geom_hline(yintercept = 0, colour = grey, linewidth = 0.3) + geom_vline(xintercept = 0, colour = grey, linewidth = 0.3) +
  geom_point(colour = wublue, alpha = 0.7) + labs(x = "market excess return, calendar year (%)", y = "TSMOM return, calendar year (%)")
save(g, "yearly")

cat("\ndone.\n")
