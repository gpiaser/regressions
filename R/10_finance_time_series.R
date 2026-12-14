# =============================================================================
# 10_finance_time_series.R
# Part 6, technical problems with time series (real data).
#   (a) Prices on their own past: R-squared 0.99... and no predictive power.
#   (b) Returns on their own past: R-squared about 0.
#   For (a) and (b): two charts (today on yesterday), and two tables with 7 lags,
#   ordinary least squares (OLS) next to Newey-West standard errors, which allow
#   the residuals to have a changing variance and to be correlated over time.
#   (c) Spurious regression: S&P 500 on Brent oil, in levels versus returns.
#   (d) Two independent random walks look "significantly" related.
# Charts and tables are also saved as PNG files in a folder "figures".
# Packages: ggplot2, sandwich, lmtest, tseries (see 00_install_packages.R).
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
library(sandwich)
library(lmtest)
library(ggplot2)

dir.create("figures", showWarnings = FALSE)   # where the PNG files go
navy <- "#14213D"; orange <- "#D9662B"; blue <- "#2F6DB5"   # the slides' colours

sp <- read_course_csv("finance/sp500_daily_1999_2018.csv")
sp$date <- as.Date(sp$date)

# with_lags(x, k) builds a table: x(t) in column "now", then x(t-1), ..., x(t-k)
with_lags <- function(x, k) {
  out <- data.frame(now = x)
  for (j in 1:k) out[[paste0("lag", j)]] <- c(rep(NA, j), head(x, -j))
  out
}

# ---- Tables: OLS next to Newey-West ---------------------------------------------
# OLS standard errors assume residuals with the same variance every day and no
# link between one day's residual and the next. Daily market data break both:
# calm weeks alternate with stormy weeks (volatility clustering).
# Newey-West standard errors (sandwich::NeweyWest) drop both assumptions: the
# coefficients do not change, only their standard errors, p-values and stars.
# Lag window: the usual rule of thumb, 4 * (n / 100)^(2/9), i.e. 7 days here.
nw_lag <- function(m) floor(4 * (nobs(m) / 100)^(2 / 9))
nw_vcov <- function(m) NeweyWest(m, lag = nw_lag(m), prewhite = FALSE)

# reg_compare() puts models side by side, the way papers print them:
# coefficient with its stars, standard error in parentheses on the line below.
# Each column is a model plus a choice of standard errors ("OLS" or "Newey-West").
reg_compare <- function(columns, digits = 3) {
  vars <- unique(unlist(lapply(columns, function(cl) names(coef(cl$model)))))
  fmt  <- function(x) formatC(x, format = "f", digits = digits)
  body <- matrix("", 2 * length(vars), length(columns),
                 dimnames = list(as.vector(rbind(vars, "")), names(columns)))
  foot <- matrix("", 3, length(columns), dimnames = list(
    c("Observations", "R-squared", "F test, all lags = 0: p"), names(columns)))
  for (k in seq_along(columns)) {
    m <- columns[[k]]$model
    V <- if (columns[[k]]$se == "OLS") vcov(m) else nw_vcov(m)
    ct <- coeftest(m, vcov = V)
    i <- match(rownames(ct), vars)
    star3 <- sub(".", "", stars(ct[, 4]), fixed = TRUE)   # tables: no "." for 10%
    body[2 * i - 1, k] <- paste0(fmt(ct[, 1]), formatC(star3, width = -3))
    body[2 * i, k]     <- paste0("(", fmt(ct[, 2]), ")   ")
    joint <- waldtest(m, vcov = V, test = "F")$"Pr(>F)"[2]   # F test, robust if V is
    foot[, k] <- paste0(c(nobs(m), formatC(summary(m)$r.squared, format = "f", digits = 3),
                   ifelse(joint < 0.001, "< 0.001", formatC(joint, format = "f", digits = 2))), "   ")
  }
  out <- rbind(body, " " = "", foot)
  out[] <- formatC(out, width = max(nchar(out)))   # right-align every column
  noquote(out)
}

# table_png() saves a table from reg_compare() as an image, for the slides.
table_png <- function(tab, file, title) {
  tab <- unclass(tab)
  lines <- c(title, "",
             paste(formatC(c("", rownames(tab)), width = -24),
                   apply(rbind(colnames(tab), tab), 1, paste, collapse = "   ")),
             "", "* p < 0.05   ** p < 0.01   *** p < 0.001   (standard errors in parentheses)")
  png(file, width = 14 * max(nchar(lines)) + 200, height = 70 + 44 * length(lines), res = 160)
  par(mar = c(0, 0, 0, 0), family = "mono", bg = "#F7F5F0")
  plot.new(); plot.window(c(0, 1), c(length(lines) + 0.5, 0.5))
  text(0.03, seq_along(lines), lines, adj = 0, cex = 0.8,
       col = ifelse(seq_along(lines) == 1, orange, navy),
       font = ifelse(seq_along(lines) == 1, 2, 1))
  invisible(dev.off())
}

# Sample used in the slides: 2014-2018
p <- sp$sp500_adj_close[sp$date >= as.Date("2014-01-01")]
length(p)

# ---- (a) Price today on past closing prices -------------------------------------
prices <- with_lags(p, 7)
head(prices, 9)

# Chart: today's price against yesterday's price
m_p1 <- lm(now ~ lag1, data = prices)
reg_table(m_p1)                      # slope about 1, R-squared about 0.99
chart_prices <- ggplot(na.omit(prices), aes(lag1, now)) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", colour = "grey55") +
  geom_point(colour = blue, alpha = 0.35, size = 1) +
  geom_smooth(method = "lm", formula = y ~ x, se = FALSE, colour = orange, linewidth = 1) +
  annotate("label", x = -Inf, y = Inf, hjust = -0.05, vjust = 1.2, size = 4,
           label.size = 0, fill = "white", colour = navy,
           label = sprintf("p(t) = %.1f + %.3f p(t-1)\nR-squared = %.3f",
                           coef(m_p1)[1], coef(m_p1)[2], summary(m_p1)$r.squared)) +
  labs(title = "S&P 500: today's price against yesterday's price",
       subtitle = "Daily closes 2014-2018. Orange: least-squares line. Dashed: today = yesterday.",
       x = "Yesterday's close, p(t-1)", y = "Today's close, p(t)") +
  theme_minimal(base_size = 13) +
  theme(plot.title = element_text(face = "bold", colour = navy),
        plot.subtitle = element_text(colour = "grey35"))
print(chart_prices)
ggsave("figures/10_prices_today_vs_yesterday.png", chart_prices, width = 8, height = 5.5, dpi = 200, bg = "white")

# Table: price today on the last 7 closes, OLS and Newey-West
m_levels <- lm(now ~ ., data = prices)       # "." = all the lag columns
tab_prices <- reg_compare(list(
  "(1) OLS"        = list(model = m_levels, se = "OLS"),
  "(2) Newey-West" = list(model = m_levels, se = "Newey-West")))
tab_prices
table_png(tab_prices, "figures/10_table_prices_7_lags.png",
          "S&P 500 close p(t) on its last 7 closes, 2014-2018")
sum(coef(m_levels)[-1])              # the 7 slopes add up to about 1
cor(prices$lag1, prices$lag2, use = "complete.obs")  # yesterday vs the day before: 0.998
# The R-squared is huge because a price is close to yesterday's price.
# That is not a forecast: a stock price is (close to) a random walk.
# Newey-West fixes the standard errors for a changing variance and correlated
# residuals, but not the real problem here: prices are NOT stationary (they
# wander without coming back to an average). With non-stationary variables the
# t statistics do not follow the usual law, robust or not, so the stars in both
# columns should not be trusted. The cure is to work with returns, in (b).
adf.test(p)   # Augmented Dickey-Fuller: large p-value = cannot reject a unit root
# (The slides report p = 0.63 from Python's adfuller, constant only; adf.test also
#  includes a trend, so its p-value differs a little. Same conclusion.)

# ---- (b) Returns on past returns ------------------------------------------------
r <- 100 * diff(log(p))              # daily return, in %
returns <- with_lags(r, 7)

# Chart: today's return against yesterday's return
m_r1 <- lm(now ~ lag1, data = returns)
reg_table(m_r1)                      # slope about 0, R-squared about 0
chart_returns <- ggplot(na.omit(returns), aes(lag1, now)) +
  geom_hline(yintercept = 0, colour = "grey75") +
  geom_vline(xintercept = 0, colour = "grey75") +
  geom_point(colour = blue, alpha = 0.35, size = 1) +
  geom_smooth(method = "lm", formula = y ~ x, se = FALSE, colour = orange, linewidth = 1) +
  annotate("label", x = -Inf, y = Inf, hjust = -0.05, vjust = 1.2, size = 4,
           label.size = 0, fill = "white", colour = navy,
           label = sprintf("r(t) = %.3f %s %.3f r(t-1)\nR-squared = %.3f",
                           coef(m_r1)[1], ifelse(coef(m_r1)[2] < 0, "-", "+"),
                           abs(coef(m_r1)[2]), summary(m_r1)$r.squared)) +
  labs(title = "S&P 500: today's return against yesterday's return",
       subtitle = "Daily log returns 2014-2018, in %. Orange: least-squares line.",
       x = "Yesterday's return, r(t-1) (%)", y = "Today's return, r(t) (%)") +
  theme_minimal(base_size = 13) +
  theme(plot.title = element_text(face = "bold", colour = navy),
        plot.subtitle = element_text(colour = "grey35"))
print(chart_returns)
ggsave("figures/10_returns_today_vs_yesterday.png", chart_returns, width = 8, height = 5.5, dpi = 200, bg = "white")

# Table: return today on the last 7 returns, OLS and Newey-West
m_returns <- lm(now ~ ., data = returns)
tab_returns <- reg_compare(list(
  "(1) OLS"        = list(model = m_returns, se = "OLS"),
  "(2) Newey-West" = list(model = m_returns, se = "Newey-West")))
tab_returns
table_png(tab_returns, "figures/10_table_returns_7_lags.png",
          "S&P 500 daily return r(t) on its last 7 returns, 2014-2018")
# Returns are stationary, so here Newey-West is the right fix. The residuals are
# not "the same every day": squared residuals are correlated (calm and stormy
# periods), which the OLS standard errors ignore.
bptest(m_returns)                         # Breusch-Pagan: variance not constant
cor(residuals(m_returns)[-1]^2, head(residuals(m_returns), -1)^2)  # stormy days follow stormy days
# Notice how the stars change between columns (1) and (2) while the coefficients
# stay the same: with OLS errors some lags look "significant"; with Newey-West
# errors that allow for stormy periods, the evidence is weaker.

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
mean(p_levels  < 0.001)  # most of the time "***" (p < 0.1%), in levels
mean(p_changes < 0.001)  # about 0.1%: as it should be, in changes
