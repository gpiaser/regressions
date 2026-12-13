# =============================================================================
# 10_finance_time_series.R
# Part 6, technical problems with time series (real data).
#   (a) Prices on their own past: R-squared 0.996... and no predictive power.
#   (b) Returns on their own past: R-squared about 0.
#   (c) Spurious regression: S&P 500 on Brent oil, in levels versus returns.
#   (d) Two independent random walks look "significantly" related.
# Data: finance/sp500_daily_1999_2018.csv and finance/sp500_brent_daily_2009_2018.csv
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
library(tseries)

sp <- read_course_csv("finance/sp500_daily_1999_2018.csv")
sp$date <- as.Date(sp$date)

# with_lags(x, k) builds a table: x(t) in column "now", then x(t-1), ..., x(t-k)
with_lags <- function(x, k) {
  out <- data.frame(now = x)
  for (j in 1:k) out[[paste0("lag", j)]] <- c(rep(NA, j), head(x, -j))
  out
}

# Sample used in the slides: 2014-2018
p <- sp$sp500_adj_close[sp$date >= as.Date("2014-01-01")]
length(p)

# ---- (a) Price today on the last 5 closing prices -----------------------------
prices <- with_lags(p, 5)
head(prices, 7)
m_levels <- lm(now ~ lag1 + lag2 + lag3 + lag4 + lag5, data = prices)
reg_table(m_levels)
summary(m_levels)$r.squared         # about 0.996
cor(prices$lag1, prices$lag2, use = "complete.obs")  # yesterday vs the day before: 0.998
# The R-squared is huge because a price is close to yesterday's price.
# That is not a forecast: a stock price is (close to) a random walk.
adf.test(p)   # Augmented Dickey-Fuller: large p-value = cannot reject a unit root
# (The slides report p = 0.63 from Python's adfuller, constant only; adf.test also
#  includes a trend, so its p-value differs a little. Same conclusion.)

# ---- (b) Returns on the last 5 returns ---------------------------------------
r <- 100 * diff(log(p))              # daily return, in %
returns <- with_lags(r, 5)
m_returns <- lm(now ~ lag1 + lag2 + lag3 + lag4 + lag5, data = returns)
reg_table(m_returns)
summary(m_returns)$r.squared         # about 0.006
f <- summary(m_returns)$fstatistic
pf(f[1], f[2], f[3], lower.tail = FALSE)   # joint F test: p about 0.22
plot(head(r, -1), r[-1], pch = 19, cex = 0.4,
     xlab = "Yesterday's return (%)", ylab = "Today's return (%)")

# ---- (c) Spurious regression: S&P 500 on Brent --------------------------------
d <- read_course_csv("finance/sp500_brent_daily_2009_2018.csv")
d$date <- as.Date(d$date)
before <- d[d$date <  as.Date("2014-07-01"), ]
after  <- d[d$date >= as.Date("2014-07-01"), ]

m_before <- lm(sp500 ~ brent, data = before)
reg_table(m_before); summary(m_before)$r.squared   # Brent "explains" the S&P 500...
m_after <- lm(sp500 ~ brent, data = after)
reg_table(m_after); summary(m_after)$r.squared     # ...until it does not.

# In returns (daily changes), the R-squared falls from 0.55 to about 0.13.
# What is left is a real but modest day-to-day co-movement (on "risk-on" days both
# rise), not the 10-points-per-dollar "law" that the levels suggested.
ret <- data.frame(sp500 = 100 * diff(log(before$sp500)), brent = 100 * diff(log(before$brent)))
reg_table(lm(sp500 ~ brent, data = ret))
summary(lm(sp500 ~ brent, data = ret))$r.squared

# ---- (d) Two random walks that have nothing to do with each other -------------
set.seed(1)
n_sims <- 1000; n <- 1250
p_levels <- p_changes <- numeric(n_sims)
for (s in 1:n_sims) {
  a <- cumsum(rnorm(n)); b <- cumsum(rnorm(n))    # two independent random walks
  p_levels[s]  <- summary(lm(a ~ b))$coefficients[2, 4]
  p_changes[s] <- summary(lm(diff(a) ~ diff(b)))$coefficients[2, 4]
}
mean(p_levels  < 0.01)   # about 90%: "***" most of the time, in levels
mean(p_changes < 0.01)   # about 1%: as it should be, in changes
