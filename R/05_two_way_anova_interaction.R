# =============================================================================
# 05_two_way_anova_interaction.R
# Part 4/5: two qualitative variables and their interaction (two-way ANOVA).
# Data: simulated/campaign_region.csv, 240 simulated customers.
#   campaign : A, B or C ;  region : North or South ;  basket : basket (EUR)
# True means used to simulate (sd 9):
#   North: A 52, B 55, C 58     South: A 50, B 60, C 49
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

d <- read_course_csv("simulated/campaign_region.csv")
d$campaign <- factor(d$campaign)   # reference: A
d$region   <- factor(d$region)     # reference: North

# Mean basket in each cell
tapply(d$basket, list(d$campaign, d$region), mean)
interaction.plot(d$campaign, d$region, d$basket, lwd = 3,
                 xlab = "Campaign", ylab = "Average basket (EUR)", trace.label = "Region")

# Regression with interaction
m <- lm(basket ~ campaign * region, data = d)
reg_table(m)
# How to read the coefficients when there is an interaction:
#   campaignB         = effect of B versus A IN THE NORTH (the reference region) only
#   regionSouth       = South versus North FOR CAMPAIGN A only
#   campaignB:regionSouth = how much the B effect differs in the South

# The two-way ANOVA table (type II, as in most software for this course)
car::Anova(m, type = 2)
# Expected: campaign F = 4.86 (p = 0.009), region F = 0.32 (ns),
#           interaction F = 3.26 (p = 0.04)
