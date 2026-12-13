# =============================================================================
# 01_galton_regression_to_the_mean.R
# Part 1 of the course: why is it called "regression"?
# Data: simulated/galton_simulated.csv (300 simulated father-son pairs,
#       built in the spirit of Francis Galton's 1886 data on heights).
# True model used to simulate: son = 175 + 0.5 * (father - 175) + noise.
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

galton <- read_course_csv("simulated/galton_simulated.csv")
summary(galton)

# Fit the line: son's height explained by father's height
m <- lm(son_height ~ father_height, data = galton)
reg_table(m)
# The slope is about 0.47, well below 1: tall fathers have sons who are tall,
# but less tall than them. Heights "regress" toward the mean. Galton's word stuck.

# Picture: the 45-degree line (son = father) versus the fitted line
plot(galton$father_height, galton$son_height, pch = 19, col = "grey50",
     xlab = "Father's height (cm)", ylab = "Son's height (cm)")
abline(0, 1, lty = 2)              # son = father
abline(m, col = "darkorange", lwd = 3) # fitted line
legend("topleft", c("Son = father", "Fitted line"), lty = c(2, 1),
       col = c("black", "darkorange"), lwd = c(1, 3), bty = "n")
