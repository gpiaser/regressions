# =============================================================================
# 07_ancova.R
# "To go further": ANCOVA = ANOVA + a quantitative control variable.
# Data: simulated/campaigns_ancova.csv, 180 simulated customers.
#   campaign : A, B or C ;  income : customer income (k EUR / year) ;  basket (EUR)
# True model used to simulate: basket = 20 + 0.5 * income + (B: +6, C: +3) + noise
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

d <- read_course_csv("simulated/campaigns_ancova.csv")
d$campaign <- factor(d$campaign)

# ANOVA only: campaign effects, without controlling for income
reg_table(lm(basket ~ campaign, data = d))

# ANCOVA: same campaign dummies + income. One line per campaign, same slope.
m <- lm(basket ~ campaign + income, data = d)
reg_table(m)
# Expected: B about +6.9, C about +1.7, income about 0.52
car::Anova(m, type = 2)

# Picture: three parallel lines
cols <- c(A = "steelblue", B = "darkorange", C = "darkgreen")
plot(d$income, d$basket, col = cols[d$campaign], pch = 19,
     xlab = "Customer income (k EUR / year)", ylab = "Basket (EUR)")
b <- coef(m)
abline(b["(Intercept)"], b["income"], col = cols["A"], lwd = 3)
abline(b["(Intercept)"] + b["campaignB"], b["income"], col = cols["B"], lwd = 3)
abline(b["(Intercept)"] + b["campaignC"], b["income"], col = cols["C"], lwd = 3)
legend("topleft", paste("Campaign", names(cols)), col = cols, lwd = 3, bty = "n")

# Are the lines really parallel? Test the campaign x income interaction:
anova(m, lm(basket ~ campaign * income, data = d))
