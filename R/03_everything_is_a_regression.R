# =============================================================================
# 03_everything_is_a_regression.R
# Classic tests are regressions in disguise.
#   t test of two means  = regression on one dummy
#   correlation test     = regression on one variable (same p-value)
#   one-way ANOVA        = regression on dummies + F test
# Data: simulated/stores.csv and simulated/campaigns_manova.csv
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

stores    <- read_course_csv("simulated/stores.csv")
campaigns <- read_course_csv("simulated/campaigns_manova.csv")

# ---- t test = regression on a dummy ------------------------------------------
# Do South stores sell less than the others? (Raw difference, no controls.)
stores$south <- as.numeric(stores$region == "South")
t.test(sales ~ south, data = stores, var.equal = TRUE)
reg_table(lm(sales ~ south, data = stores))
# Same t statistic (sign aside), same p-value. The coefficient on "south" is the
# difference between the two means.

# ---- Correlation = regression on one variable --------------------------------
cor.test(stores$sales, stores$ad)
reg_table(lm(sales ~ ad, data = stores))
# Same p-value. And R-squared = correlation squared:
cor(stores$sales, stores$ad)^2
summary(lm(sales ~ ad, data = stores))$r.squared

# ---- A/B/C test (one-way ANOVA) = regression on dummies ----------------------
summary(aov(basket ~ campaign, data = campaigns))   # the "ANOVA" way
m <- lm(basket ~ campaign, data = campaigns)          # the regression way
reg_table(m)
anova(m)   # same F, same p-value
# A finance example of the same idea, the CAPM beta, is simply the slope of
# lm(stock_return ~ market_return): try it with any stock you like.
