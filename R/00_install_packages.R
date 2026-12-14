# =============================================================================
# 00_install_packages.R
# Run this once. It installs the few packages used by the course scripts.
# Everything else is base R.
#   lmtest, sandwich : tests on coefficients with robust standard errors
#   car              : joint F tests (linearHypothesis) and ANOVA tables (Anova)
#   tseries          : Augmented Dickey-Fuller unit-root test (adf.test)
#   ggplot2          : charts (script 10)
# =============================================================================
needed  <- c("lmtest", "sandwich", "car", "tseries", "ggplot2")
missing <- needed[!needed %in% rownames(installed.packages())]
if (length(missing) > 0) install.packages(missing)
cat("All packages ready:", paste(needed, collapse = ", "), "\n")
