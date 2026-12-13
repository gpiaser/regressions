# =============================================================================
# 08_heteroskedasticity_robust_bootstrap.R
# Part 6, technical problems: the residuals do not behave as the textbook assumes.
# Here the noise grows with store size (heteroskedasticity).
# Solutions shown: robust standard errors, and the bootstrap.
# Data: simulated inside the script.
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
library(sandwich)
library(lmtest)

set.seed(7)
n <- 200
size  <- runif(n, 1, 20)                          # store size (hundreds of m2)
sales <- 20 + 4 * size + rnorm(n) * size * 1.4    # noise proportional to size
m <- lm(sales ~ size)

# The residuals fan out: a funnel, not a band
plot(size, residuals(m), pch = 19, col = "grey50",
     xlab = "Store size (hundreds of m2)", ylab = "Residual (k EUR)")
abline(h = 0)
bptest(m)   # Breusch-Pagan test: small p-value = heteroskedasticity

# ---- Solution 1: robust (White / HC) standard errors ----------------------------
reg_table(m)                                            # classical standard errors
reg_table(coeftest(m, vcov = vcovHC(m, type = "HC1")))  # robust standard errors
# The coefficient is the same; only its standard error (and the stars) change.

# ---- Solution 2: the bootstrap -------------------------------------------------
# Draw 2,000 new samples of 200 stores WITH replacement from our 200 stores,
# re-estimate the slope each time, and look at how much it moves.
B <- 2000
boot_slopes <- replicate(B, {
  i <- sample(n, replace = TRUE)
  coef(lm(sales[i] ~ size[i]))[2]
})
sd(boot_slopes)                          # bootstrap standard error of the slope
quantile(boot_slopes, c(0.025, 0.975))   # 95% bootstrap confidence interval
hist(boot_slopes, breaks = 40, col = "grey80", main = "Bootstrap slopes", xlab = "Slope")
