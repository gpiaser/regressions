# =============================================================================
# 06_manova_several_outcomes.R
# Part 5: MANOVA = a regression with several dependent variables (Y) and the
# same explanatory variables (x).
# Data: simulated/campaigns_manova.csv, 180 simulated customers (60 per campaign).
#   campaign : A, B or C
#   basket   : basket (EUR) ;  satisfaction : score /10 ;  visits : visits per month
# True means used to simulate:  A (50, 7.0, 3.0), B (54, 7.3, 3.4), C (53, 6.6, 3.6)
# The three outcomes are positively correlated (a happy customer buys more, comes more).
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

d <- read_course_csv("simulated/campaigns_manova.csv")
d$campaign <- factor(d$campaign)
cor(d[, c("basket", "satisfaction", "visits")])

# ---- Step 1: one regression per outcome (three separate ANOVAs) ---------------
for (y in c("basket", "satisfaction", "visits")) {
  m <- lm(as.formula(paste(y, "~ campaign")), data = d)
  cat("\n=====", y, "=====\n")
  print(reg_table(m))
  f <- summary(m)$fstatistic
  cat("F test, all campaigns equal: p =",
      signif(pf(f[1], f[2], f[3], lower.tail = FALSE), 3), "\n")
}

# ---- Step 2: one MANOVA, all outcomes at once --------------------------------
# cbind() stacks the three Y. lm() estimates the same three regressions...
mm <- lm(cbind(basket, satisfaction, visits) ~ campaign, data = d)
coef(mm)
# ...and the MANOVA tests "campaign has no effect on ANY of the three" in one go,
# taking into account that the outcomes are correlated.
summary(manova(cbind(basket, satisfaction, visits) ~ campaign, data = d), test = "Wilks")
summary(manova(cbind(basket, satisfaction, visits) ~ campaign, data = d), test = "Pillai")
# Expected: Wilks' lambda 0.805, Pillai's trace 0.198, p < 0.001
