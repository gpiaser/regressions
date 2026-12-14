# =============================================================================
# 12_spurious_regression_sp500_brent.R
# Part 6, technical problems with time series (real data): spurious regression.
#   (a) S&P 500 on Brent oil, in levels: a huge R-squared and a slope that
#       halves when the period changes (10 points per dollar, then 5).
#   (b) The warning signs: residuals that are almost equal to yesterday's,
#       a Durbin-Watson statistic close to 0, and R-squared > Durbin-Watson
#       (Granger and Newbold's rule of thumb, 1974).
#   (c) The same regression in daily changes, for both periods.
#   (d) Two independent random walks look "significantly" related.
# Packages: lmtest (see 00_install_packages.R).
# Data: finance/sp500_brent_daily_2009_2018.csv
#       (S&P 500: Yahoo Finance via the Python 'arch' package; Brent: U.S. EIA)
# =============================================================================
# ---- Helpers (repeated in every script so that each one runs on its own) ----
# read_course_csv() looks for the file in your copy of the repository first
# (working directory = repository root or the R/ folder), then downloads it from GitHub.
repo_url <- "https://raw.githubusercontent.com/gpiaser/regressions/main/"
read_course_csv <- function(path) {
  for (p in c(path, file.path("..", path))) if (file.exists(p)) return(read.csv(p))
  read.csv(paste0(repo_url, path))
}
# Stars as in the course slides and in R's own summary(): * 5%, ** 1%, *** 0.1%
# (summary() also prints "." for 10%; we do the same).
stars <- function(p) ifelse(p < 0.001, "***", ifelse(p < 0.01, "**", ifelse(p < 0.05, "*", ifelse(p < 0.10, ".", ""))))
# reg_table() prints coefficient, standard error, p-value and stars, one row per variable.
# It accepts a fitted lm() model or a coefficient table from lmtest::coeftest().
reg_table <- function(x, digits = 3) {
  if (inherits(x, "lm")) x <- summary(x)$coefficients
  data.frame(estimate = round(x[, 1], digits), std_error = round(x[, 2], digits),
             p_value = signif(x[, 4], 3), stars = stars(x[, 4]))
}
# -----------------------------------------------------------------------------
library(lmtest)

d <- read_course_csv("finance/sp500_brent_daily_2009_2018.csv")
d$date <- as.Date(d$date)
before <- d[d$date <  as.Date("2014-07-01"), ]   # 2009 to mid-2014
after  <- d[d$date >= as.Date("2014-07-01"), ]   # mid-2014 (oil crash) to 2018
c(nrow(before), nrow(after))

# ---- (a) S&P 500 on Brent, in levels -------------------------------------------
m_before <- lm(sp500 ~ brent, data = before)
reg_table(m_before); summary(m_before)$r.squared   # about 10 points per dollar, R2 0.55
m_after <- lm(sp500 ~ brent, data = after)
reg_table(m_after); summary(m_after)$r.squared     # about 5 points per dollar, R2 0.08
# Both slopes are "***", yet they disagree: a "law" that halves overnight was
# never a law. Both series simply trend, and least squares lines the trends up.

# ---- (b) Warning signs in the residuals ------------------------------------------
# One residual per day. In a sound regression, today's residual tells us nothing
# about tomorrow's. Here it is almost the same number:
u <- residuals(m_before)
cor(u[-1], head(u, -1))        # about 0.99: the residuals are a slow wave
plot(before$date, u, type = "l", xlab = "", ylab = "Residual (S&P 500 points)")
abline(h = 0, col = "grey60")  # long swings above and below 0, not noise

# Durbin-Watson statistic: about 2 when residuals are independent, close to 0
# when each residual is close to the previous one (DW is about 2 * (1 - that correlation)).
dwtest(m_before)               # DW close to 0, p-value tiny
dwtest(m_after)

# Granger and Newbold's rule of thumb: if R-squared > Durbin-Watson, suspect a
# spurious regression.
warning_signs <- function(m) c(R2 = summary(m)$r.squared, DW = unname(dwtest(m)$statistic))
rbind(before = warning_signs(m_before), after = warning_signs(m_after))
# Both periods: R2 far above DW (0.55 vs 0.007, then 0.08 vs 0.004), the textbook
# warning. Even with a small R2, the residuals are a slow wave and the stars lie.

# ---- (c) The same regression in daily changes -------------------------------------
# Daily changes do not trend, so they cannot line up by accident.
# First in points (same units as the levels: S&P points per dollar of Brent)...
changes <- function(x) data.frame(sp500 = diff(x$sp500), brent = diff(x$brent))
m_chg_before <- lm(sp500 ~ brent, data = changes(before))
m_chg_after  <- lm(sp500 ~ brent, data = changes(after))
reg_table(m_chg_before); summary(m_chg_before)$r.squared
reg_table(m_chg_after);  summary(m_chg_after)$r.squared
# About 3.2 then 2.8 points per dollar: close to each other, unlike 10 then 5.
# ...then in returns (% changes), the usual way in finance.
returns <- function(x) data.frame(sp500 = 100 * diff(log(x$sp500)), brent = 100 * diff(log(x$brent)))
m_ret_before <- lm(sp500 ~ brent, data = returns(before))
m_ret_after  <- lm(sp500 ~ brent, data = returns(after))
reg_table(m_ret_before); summary(m_ret_before)$r.squared
reg_table(m_ret_after);  summary(m_ret_after)$r.squared
rbind(before = warning_signs(m_ret_before), after = warning_signs(m_ret_after))   # DW about 2 now
# About 0.23 then 0.08: after 2014 oil moves much more from day to day, so a 1%
# move in oil goes with a smaller move in the S&P 500. Still "***" in both periods.
# What is left is a real but modest day-to-day co-movement (on "risk-on" days
# both rise): a small R-squared and residuals without memory (DW about 2).
# Not the 10-points-per-dollar "law" that the levels suggested.

# ---- (d) Two random walks that have nothing to do with each other -------------
set.seed(1)
n_sims <- 1000; n <- 1250
p_levels <- p_changes <- numeric(n_sims)
for (s in 1:n_sims) {
  a <- cumsum(rnorm(n)); b <- cumsum(rnorm(n))    # two independent random walks
  p_levels[s]  <- summary(lm(a ~ b))$coefficients[2, 4]
  p_changes[s] <- summary(lm(diff(a) ~ diff(b)))$coefficients[2, 4]
}
mean(p_levels  < 0.001)  # most of the time "***" (p < 0.1%), in levels
mean(p_changes < 0.001)  # about 0.1%: as it should be, in changes
