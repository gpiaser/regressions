# =============================================================================
# 09_omitted_variable_more_data.R
# Part 6, structural problems: an omitted variable. More data does NOT help:
# the estimate becomes more precise... around the wrong value.
# Story: log wage explained by a diploma. Talent raises both the chance of
# getting the diploma and the wage, but talent is not in the data.
# True diploma premium = 10%.  Data: simulated inside the script.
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

set.seed(7)
true_premium <- 0.10
simulate <- function(n) {
  talent  <- rnorm(n)
  diploma <- as.numeric(0.8 * talent + rnorm(n) > 0)
  logwage <- 2.5 + true_premium * diploma + 0.12 * talent + rnorm(n, sd = 0.3)
  data.frame(logwage, diploma, talent)
}

sizes <- c(50, 200, 1000, 5000, 25000)
res <- t(sapply(sizes, function(n) {
  d  <- simulate(n)
  ct <- summary(lm(logwage ~ diploma, data = d))$coefficients["diploma", ]
  c(n = n, estimate = ct[[1]], lower_95 = ct[[1]] - 1.96 * ct[[2]], upper_95 = ct[[1]] + 1.96 * ct[[2]])
}))
round(res, 3)
# With 25,000 people the interval is narrow... around 0.22, not the true 0.10.

plot(seq_along(sizes), res[, 2], ylim = c(0, 0.4), pch = 19, xaxt = "n",
     xlab = "Number of observations", ylab = "Estimated diploma premium")
axis(1, at = seq_along(sizes), labels = format(sizes, big.mark = ","))
arrows(seq_along(sizes), res[, 3], seq_along(sizes), res[, 4], angle = 90, code = 3, length = 0.08)
abline(h = true_premium, lty = 2, col = "darkgreen")

# If we could observe talent, the bias would disappear:
d <- simulate(25000)
reg_table(lm(logwage ~ diploma, data = d))            # biased: about 0.22
reg_table(lm(logwage ~ diploma + talent, data = d))   # close to the true 0.10
