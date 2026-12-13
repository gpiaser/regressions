# =============================================================================
# 04_exam_anova_omitted_variable.R
# Part 5 (ANOVA as a regression) and Part 6.1 (omitted variable).
# Data: exam/exam_grades.csv, 90 anonymous exam copies (simulated).
#   prof            : grading professor (A, B or C); prof C teaches the international track
#   foreign_student : 1 if the student is a foreign student
#   grade           : grade out of 20
# The data were simulated so that professors grade the SAME way
# (true prof effect = 0) and foreign students lose about 3.5 points.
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

exam <- read_course_csv("exam/exam_grades.csv")
exam$prof <- factor(exam$prof)   # A is the reference professor

# ---- Descriptive statistics --------------------------------------------------
aggregate(cbind(grade, foreign_student) ~ prof, data = exam, FUN = mean)
# Prof C has the lowest mean... and 60% of foreign students in the pile.
tapply(exam$grade, list(exam$prof, exam$foreign_student), mean)

# ---- (1) ANOVA = regression of grade on prof dummies -------------------------
m1 <- lm(grade ~ prof, data = exam)
reg_table(m1)
# Expected: Prof B -0.22 (ns), Prof C -2.15**, R-squared 0.11
car::linearHypothesis(m1, c("profB = 0", "profC = 0"))   # F = 5.19, p = 0.007
summary(aov(grade ~ prof, data = exam))                   # the textbook ANOVA: same F

# ---- (2) Add the omitted variable --------------------------------------------
m2 <- lm(grade ~ prof + foreign_student, data = exam)
reg_table(m2)
# Expected: Prof C -0.08 (ns), foreign student -4.43***, R-squared 0.48
car::linearHypothesis(m2, c("profB = 0", "profC = 0"))   # F = 0.01, p = 0.99
# Prof C was not harsh: the regression without foreign_student blamed the prof
# for the language penalty of the students in the pile.

# ---- (3) Interaction: is the penalty different from one prof to another? -----
m3 <- lm(grade ~ prof * foreign_student, data = exam)
reg_table(m3)
anova(m2, m3)   # F = 0.02, p = 0.98: no interaction
# Reading m3: "foreign_student" is the penalty with prof A (the reference);
# "profC:foreign_student" is how much larger or smaller it is with prof C.
