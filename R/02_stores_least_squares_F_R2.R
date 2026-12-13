# =============================================================================
# 02_stores_least_squares_F_R2.R
# Parts 2, 3 and 4 of the course: least squares, F test, R-squared, p-values,
# and a qualitative variable (region) entered as dummies.
# Data: simulated/stores.csv, 240 simulated stores.
#   sales  : monthly sales (k EUR)
#   ad     : monthly advertising spend (k EUR)
#   price  : price index (100 = market average)
#   region : North, South or East
# True model used to simulate:
#   sales = 120 + 3.0 * ad - 1.2 * (price - 100) - 8 * South + 2 * East + noise (sd 12)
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

stores <- read_course_csv("simulated/stores.csv")
# North is the reference region: the South and East coefficients are
# differences with the North, all else equal.
stores$region <- relevel(factor(stores$region), ref = "North")
head(stores)

# ---- 1. Least squares with one variable -------------------------------------
m1 <- lm(sales ~ ad, data = stores)
reg_table(m1)
plot(stores$ad, stores$sales, pch = 19, col = "grey50",
     xlab = "Advertising spend (k EUR / month)", ylab = "Sales (k EUR / month)")
abline(m1, col = "steelblue", lwd = 3)
# Least squares = the line that makes the sum of squared vertical distances
# (the residuals) as small as possible:
sum(residuals(m1)^2)

# ---- 2. The full model -------------------------------------------------------
m <- lm(sales ~ ad + price + region, data = stores)
summary(m)     # R's own output (remember: its stars are not the slides' stars)
reg_table(m)   # the course convention: * 5%, ** 1%, *** 0.1% (. 10%)
# Expected: ad about 2.96***, price about -1.05***, South about -6.2**, East about 3.8 (.)
# R-squared about 0.64, F about 103.

# ---- 3. Reading the F test and the R-squared ---------------------------------
s <- summary(m)
s$r.squared                     # share of the variance of sales explained
s$fstatistic                    # F test: are ALL the coefficients (but the intercept) zero?
pf(s$fstatistic[1], s$fstatistic[2], s$fstatistic[3], lower.tail = FALSE)  # its p-value

# Joint test on the region dummies only (is region useful at all?)
car::linearHypothesis(m, c("regionSouth = 0", "regionEast = 0"))
# Same thing by comparing the model with and without region:
anova(lm(sales ~ ad + price, data = stores), m)

# ---- 4. What a p-value means: a permutation experiment -----------------------
# Take the first 40 stores. Shuffle the advertising column many times: in these
# shuffled worlds, advertising has NO effect on sales. How often does chance alone
# produce a slope as large as the one we observe?
set.seed(1)
small <- stores[1:40, ]
observed <- coef(lm(sales ~ ad, data = small))["ad"]
null_slopes <- replicate(1500, {
  shuffled <- small
  shuffled$ad <- sample(shuffled$ad)
  coef(lm(sales ~ ad, data = shuffled))["ad"]
})
hist(null_slopes, breaks = 45, col = "grey80", xlim = range(c(null_slopes, observed)),
     main = "Slopes when the true effect is zero", xlab = "Estimated effect of 1 k EUR of advertising")
abline(v = observed, col = "darkorange", lwd = 4)
mean(abs(null_slopes) >= abs(observed))   # permutation p-value (here: 0)
