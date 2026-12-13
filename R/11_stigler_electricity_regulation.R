# =============================================================================
# 11_stigler_electricity_regulation.R
# Part 6, structural problems, with REAL historical data:
# Stigler, G. J. and Friedland, C. (1962), "What Can Regulators Regulate?
# The Case of Electricity", Journal of Law and Economics 5, 1-16.
#
# Question of the paper: did the state commissions that regulated electricity
# prices (created 1907-1930s) actually lower those prices?
#
# Data: the tables printed in the paper's appendix (see stigler/README.md).
#   commissions_tableA1.csv  : year each state created its commission (Table A1)
#   revenue_per_kwh_tableA2.csv : average revenue per kWh, cents, 1907-1937 (Table A2)
#   revenue_by_customer_tableA3.csv : same, domestic vs commercial/industrial (Table A3)
#   companies_table7.csv     : 20 utilities, value of $1,000 invested in 1907 (Table 7)
#   published_results.csv    : the regression results printed in Tables 3, 4 and 8
#
# What can and cannot be replicated:
#   - Tables 1, 6 and 8 can be recomputed from the printed data (done below).
#   - Tables 3 and 4 (the main regressions) need control variables (urban
#     population, fuel cost, income, hydro share) that are NOT printed in the paper.
#     We rebuilt them from the censuses of the time (files in stigler/, sources in
#     the README): Table 4 is replicated for 1912, 1922, 1932 and 1937
#     (sections 8-10), Table 3 for 1922 (section 9).
# Logs: the paper writes "log p" without saying which log. We use log10 (the usual
# choice in 1962; it also fits the constants). A coefficient b on a dummy means
# prices are multiplied by 10^b, i.e. a change of (10^b - 1) x 100 %.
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
# From a log10 coefficient to a percentage change in price.
pct <- function(b) round((10^b - 1) * 100, 1)
# -----------------------------------------------------------------------------

com  <- read_course_csv("stigler/commissions_tableA1.csv")
rev  <- read_course_csv("stigler/revenue_per_kwh_tableA2.csv")
pub  <- read_course_csv("stigler/published_results.csv")

# ---- 1. Who is regulated, and when? ------------------------------------------
# Rule of the paper (footnote 2): a state counts as regulated from 3 years after
# its commission was created (time to get organised). No commission = NA.
# Some small states are only published together with a neighbour ("Vermont + Rhode
# Island"...). Such a group takes the LATEST commission year of its members
# (Delaware is ignored, as in the paper: it is too small to matter).
members <- list(
  "Vermont + Rhode Island" = c("Vermont", "Rhode Island"),
  "Montana + Utah"         = c("Montana", "Utah"),
  "Delaware + Maryland + D.C."                 = c("Maryland", "Washington, D.C."),
  "Delaware + Maryland + D.C. + West Virginia" = c("Maryland", "Washington, D.C.", "West Virginia"))
commission_year <- setNames(com$commission_year, com$state)
unit_commission <- function(u) {
  states <- if (u %in% names(members)) members[[u]] else u
  y <- commission_year[states]
  if (any(is.na(y))) NA else max(y)
}
rev$commission_year <- sapply(rev$unit, unit_commission)
rev <- rev[!is.na(rev$revenue_cents), ]             # drop cells hidden by the Census
rev$regulated <- as.integer(!is.na(rev$commission_year) & rev$commission_year <= rev$year - 3)
rev$log_price <- log10(rev$revenue_cents)
table(rev$year, rev$regulated)                       # number of states per year and status

# ---- 2. Table 1: average price, regulated vs unregulated ---------------------
tab1 <- aggregate(revenue_cents ~ year + regulated, data = rev,
                  FUN = function(x) c(states = length(x), mean = round(mean(x), 2)))
tab1
# Published Table 1 (states, cents):
#          regulated     unregulated
#   1912   6   2.30      41   2.99   <- identical
#   1917  31   1.88      16   3.20   <- we get 30 / 1.93 and 17 / 3.04
#   1922  33   2.44      12   3.87   <- we get 35 / 2.47 and 12 / 3.88
#   1927  35   2.85      10   4.21
#   1932  34   2.91       8   3.69
#   1937  34   2.32       6   3.04   <- we get 32 / 2.31 and 7 / 3.04
# 1912 is exact; later years are close but the counts differ by 1 or 2 states.
# The paper does not say exactly how it handled the combined states each year.
#
# Either way the raw comparison is striking: regulated states pay 30-40% less.
# Did regulation lower prices? Look at Table 2 of the paper first...

# ---- 3. Selection: future regulators were ALREADY cheaper --------------------
# In 1907 almost no state had a commission. Compare the 1907 price of states
# that would be regulated by 1917 with the others.
p1907 <- subset(rev, year == 1907)
p1907 <- subset(p1907, is.na(commission_year) | commission_year > 1904)  # not yet regulated in 1907
p1907$future_regulator <- as.integer(!is.na(p1907$commission_year) & p1907$commission_year <= 1914)
m0 <- lm(log_price ~ future_regulator, data = p1907)
reg_table(m0)
pct(coef(m0)["future_regulator"])
# About -37%**, BEFORE any commission existed. Regulation cannot have caused this.
# States that chose to regulate were different (more urban, more industrial,
# cheaper power): the "regulated" dummy is NOT assigned at random. That is
# endogeneity (here: self-selection, a form of omitted variable).

# ---- 4. Cross-section 1922: adding controls shrinks the "effect" -------------
d22 <- merge(subset(rev, year == 1922),
             setNames(p1907[, c("unit", "log_price")], c("unit", "log_price_1907")))
m1 <- lm(log_price ~ regulated, data = d22)                    # naive
m2 <- lm(log_price ~ regulated + log_price_1907, data = d22)   # + price before regulation
reg_table(m1); pct(coef(m1)["regulated"])   # about -0.21**   (-38%)
reg_table(m2); pct(coef(m2)["regulated"])   # about -0.12*    (-25%)
# The paper controls for what drives costs and demand instead of the 1907 price:
subset(pub, table == 3 & dependent == "log revenue per kWh",
       c(variable, estimate, std_error))
subset(pub, table == 4 & sample == "all sales" & variable == "regulation",
       c(year, n_states, estimate, std_error))
# Table 3 (1922, full controls): regulation -0.0109 (s.e. 0.0068), about -2.5%, not significant.
# Table 4 (1922, fewer controls): regulation -0.0708 (s.e. 0.0596), about -15%, not significant.
# Different specifications, same year: the more we control for what makes states different,
# the smaller the regulation coefficient: -37% -> -24% -> -15% -> -2.5%.
# Note: in 1937 the paper DOES find a significant effect (-0.102, s.e. 0.043, *),
# mostly for commercial and industrial customers; the authors argue it would
# vanish with a fuller analysis.
# We cannot re-run Tables 3 and 4: the control variables are not printed.

# ---- 5. Table 6: domestic vs industrial price, 1937 --------------------------
# If regulators protected households, the domestic/industrial price ratio
# should be LOWER in regulated states.
a3 <- read_course_csv("stigler/revenue_by_customer_tableA3.csv")
a3 <- subset(a3, year == 1937 & !is.na(revenue_cents))
w  <- reshape(a3[, c("unit", "customer_class", "revenue_cents")],
              idvar = "unit", timevar = "customer_class", direction = "wide")
w  <- na.omit(w)
w$ratio <- w$revenue_cents.domestic / w$revenue_cents.commercial_industrial
cy <- sapply(w$unit, unit_commission)
w$regulated <- as.integer(!is.na(cy) & cy <= 1934)   # regulated in 1937 (3-year lag)
aggregate(ratio ~ regulated, data = w, FUN = function(x) c(states = length(x), mean = round(mean(x), 3)))
# Published: regulated 2.459 (32 states), unregulated 2.047 (7 states) -> replicated.
# The ratio is HIGHER in regulated states: the opposite of what was expected.
reg_table(lm(ratio ~ regulated, data = w))
# p = 0.10 here; the paper calls the 1937 difference significant at the 10% level.

# ---- 6. Table 8: did investors do worse under regulation? --------------------
co <- read_course_csv("stigler/companies_table7.csv")
co$growth_sales <- log10(1 + co$sales_change_1907_1920_pct / 100)
# Years under regulation during the investment period 1907-1920 (0 if never):
co$years_regulated <- 1920 - pmax(ifelse(is.na(co$regulation_year), 1920, co$regulation_year), 1907)
m8 <- lm(log10(market_value_1920) ~ growth_sales + years_regulated, data = co)
reg_table(m8); summary(m8)$r.squared
subset(pub, table == 8 & year == 1920, c(variable, estimate, std_error, r2_with_regulation))
# Ours:      constant 3.24, growth 0.44 (0.22), years regulated -0.016 (0.010), R2 0.26
# Published: constant 3.27, growth 0.40 (0.23), regulation      -0.017 (0.010), R2 0.21
# Close but not identical: the paper does not define its variables exactly, and
# Table 7 prints sales growth rounded. Regulation: small and not significant.

# ---- 7. Going further: compare each state with ITSELF ------------------------
# State fixed effects (one dummy per state) + year dummies: the regulation
# coefficient now only uses the change in price WHEN a state starts regulating.
# Permanent differences between states (urbanisation, hydro...) drop out.
panel <- subset(rev, !grepl("+", unit, fixed = TRUE))   # single states only
m_fe <- lm(log_price ~ regulated + factor(unit) + factor(year), data = panel)
reg_table(m_fe)["regulated", ]
pct(coef(m_fe)["regulated"])
# About +13%*: within a state, prices did not fall after regulation. If anything
# they rose. (Caveat: states also chose WHEN to regulate, so this is not perfect either.)

# ---- 8. Table 4, 1912: the paper's regression, with the controls rebuilt ----
# The paper does not print its controls, so we collected them from the 1910
# census (urban population) and the 1912 electrical census (hydro share).
# See stigler/README.md for sources and checks.
u10 <- subset(read_course_csv("stigler/urban_population_25000plus.csv"), census_year == 1910)
hp  <- read_course_csv("stigler/horsepower_1912.csv")
d12 <- subset(rev, year == 1912)
group_of <- function(u) if (u == "Delaware + Maryland + D.C.") c("Delaware", "Maryland", "District of Columbia") else u
d12$urban_thousands <- sapply(d12$unit, function(u) sum(u10$pop_places_25000_plus[u10$state %in% group_of(u)])) / 1000
d12$hydro_share     <- sapply(d12$unit, function(u) {h <- hp[hp$state %in% group_of(u), ]
                                                     sum(h$hp_water_wheels_turbines) / sum(h$hp_all_prime_movers)})
# 9 states had no city of 25,000 in 1910 (log of 0 is impossible): we use log10(U + 1).
# The paper does not say how it handled them.
m4 <- lm(log_price ~ log10(urban_thousands + 1) + hydro_share + regulated, data = d12)
reg_table(m4, digits = 4); summary(m4)$r.squared
summary(lm(log_price ~ log10(urban_thousands + 1) + hydro_share, data = d12))$r.squared
subset(pub, table == 4 & sample == "all sales" & year == 1912, c(variable, estimate, std_error))
#                     ours (47 units)     published (47 states)
#   constant          0.688               0.663
#   log urban pop    -0.040 (0.018)*     -0.029 (0.013)
#   hydro share      -0.561 (0.063)***   -0.552 (0.062)
#   regulation       -0.003 (0.059)       0.003 (0.059)
#   R2 with / without regulation  0.657 / 0.657   vs   0.654 / 0.654
# Replicated: hydro power makes electricity much cheaper, and regulation has
# no effect at all in 1912 (only 6 states were regulated then).

# ---- 9. Tables 3 and 4, 1922: the controls rebuilt from the 1922 census -----
# Sources (see stigler/README.md): hydro share and fuel cost from the 1922
# electrical census, urban population from the 1920 census, income per head
# interpolated between Leven (1919-21) and the OBE (1929-31), as the paper says.
u20  <- subset(read_course_csv("stigler/urban_population_25000plus.csv"), census_year == 1920)
hp22 <- read_course_csv("stigler/horsepower_1922.csv")
fu22 <- read_course_csv("stigler/fuel_1922.csv")
lev  <- read_course_csv("stigler/income_per_capita_1919_1921.csv")
obe  <- read_course_csv("stigler/income_per_capita_1929_1937.csv")
pop  <- read_course_csv("stigler/state_population_1920_1930.csv")
group_of <- function(u) switch(u,
  "Delaware + Maryland + D.C."   = c("Delaware", "Maryland", "District of Columbia"),
  "Delaware + Maryland + D.C. + West Virginia" = c("Delaware", "Maryland", "District of Columbia", "West Virginia"),
  "Vermont + Rhode Island" = c("Vermont", "Rhode Island"),
  "Montana + Utah"         = c("Montana", "Utah"),
  u)
# Income per head of a group of states = average weighted by population.
income_avg <- function(df, s, years) mean(df$income_per_capita_dollars[df$state == s & df$year %in% years])
group_income <- function(u, f, census_year) {
  s <- group_of(u)
  if (length(s) == 1) return(f(s))
  w <- sapply(s, function(x) pop$population[pop$state == x & pop$census_year == census_year])
  sum(sapply(s, f) * w) / sum(w)
}
income_1922 <- function(s) {          # 1922 = 1919-21 + 0.2 x (1929-31 minus 1919-21)
  a <- income_avg(lev, s, 1919:1921); b <- income_avg(obe, s, 1929:1931); a + 0.2 * (b - a)
}
d22 <- subset(rev, year == 1922)
d22$urban_thousands <- sapply(d22$unit, function(u) sum(u20$pop_places_25000_plus[u20$state %in% group_of(u)])) / 1000
d22$hydro_share <- sapply(d22$unit, function(u) hp22$hydro_share[hp22$state == u])
d22$income      <- sapply(d22$unit, group_income, f = income_1922, census_year = 1920)
# The census printed North and South Carolina together for fuel: both get the same price.
d22$fuel_price  <- sapply(d22$unit, function(u) {
  if (u %in% c("North Carolina", "South Carolina")) u <- "North and South Carolina"
  fu22$fuel_price_per_coal_ton[fu22$state == u] })
nrow(d22); sum(d22$regulated)          # 47 units, 35 regulated

# Table 4, 1922 (urban population, hydro share, regulation)
m4_22 <- lm(log_price ~ log10(urban_thousands + 1) + hydro_share + regulated, data = d22)
reg_table(m4_22, digits = 4); summary(m4_22)$r.squared
#                     ours                published
#   constant          0.737               0.730
#   log urban pop    -0.055 (0.022)*     -0.053 (0.024)
#   hydro share      -0.474 (0.075)***   -0.508 (0.081)
#   regulation       -0.084 (0.055)      -0.071 (0.060)
#   R2 with / without regulation  0.568 / 0.544   vs   0.546 / 0.531
# Close to the published table.

# Table 3, 1922 (adds fuel price and income per head)
m3_22 <- lm(log_price ~ log10(urban_thousands + 1) + log10(fuel_price) + log10(income) +
              hydro_share + regulated, data = d22)
reg_table(m3_22, digits = 4); summary(m3_22)$r.squared
subset(pub, table == 3 & dependent == "log revenue per kWh" & year == 1922, c(variable, estimate, std_error))
#                     ours                published
#   log urban pop    -0.077 (0.023)**    -0.059 (0.025)
#   log fuel price   -0.238 (0.110)*     +0.060 (0.167)
#   log income        0.357 (0.177).      0.230 (0.204)
#   hydro share      -0.403 (0.077)***   -0.498 (0.083)
#   regulation       -0.140 (0.059)*     -0.0109 (0.0068)
#   R2 with / without regulation  0.627 / 0.576   vs   0.567 / 0.540
# Look at the regulation row. The published coefficient AND its standard error
# are about 10 times smaller than ours, and 10 times smaller than the same
# coefficient in Table 4 for the same year (s.e. 0.0596). Adding two controls
# cannot shrink a standard error tenfold: this looks like the error Claire
# Friedland found later (see the Discussion). With the error corrected,
# regulation lowers the price by about 28% (pct(-0.140)), significant at 5%.
pct(coef(m3_22)["regulated"])
# The fuel price converts every fuel into tons of coal with the Bureau of Mines
# ratios that the Census itself used for 1922 (see README). Idaho is an outlier:
# it burns almost no fuel (99% hydro), so its price per ton is absurd ($89).
# Without Idaho, the fuel coefficient falls to -0.06 and regulation stays -0.12 (0.06).
reg_table(update(m3_22, data = subset(d22, unit != "Idaho")), digits = 4)

# ---- 10. Table 4, 1932 and 1937 -------------------------------------------------
# Hydro share = hydroelectric kW / all generator kW (1932 and 1937 electrical
# censuses), as in the paper for these years. Urban population: 1930 census for
# both years (our choice). Income per head: OBE, same year.
kw  <- read_course_csv("stigler/generator_kw_1932_1937.csv")
u30 <- subset(read_course_csv("stigler/urban_population_25000plus.csv"), census_year == 1930)
# The electrical census prints some states together; map our units to its rows.
census_rows <- function(u) switch(u,
  "Vermont + Rhode Island"     = "Vermont and Rhode Island",
  "Montana + Utah"             = c("Montana", "Utah"),
  "Delaware + Maryland + D.C." = "Delaware, District of Columbia, and Maryland",
  "Delaware + Maryland + D.C. + West Virginia" = c("Delaware, District of Columbia, and Maryland", "West Virginia"),
  u)
build_year <- function(yr) {
  d <- subset(rev, year == yr)
  k <- subset(kw, year == yr)
  d$urban_thousands <- sapply(d$unit, function(u) sum(u30$pop_places_25000_plus[u30$state %in% group_of(u)])) / 1000
  d$hydro_share <- sapply(d$unit, function(u) {r <- k[k$state %in% census_rows(u), ]
                                               sum(r$kw_hydro) / sum(r$kw_total)})
  d$income <- sapply(d$unit, group_income, f = function(s) income_avg(obe, s, yr), census_year = 1930)
  d
}
for (yr in c(1932, 1937)) {
  d <- build_year(yr)
  m <- lm(log_price ~ log10(urban_thousands + 1) + log10(income) + hydro_share + regulated, data = d)
  cat("\nTable 4,", yr, ":", nrow(d), "units,", sum(d$regulated), "regulated\n")
  print(reg_table(m, digits = 4))
  cat("R2 with regulation:", round(summary(m)$r.squared, 3),
      " without:", round(summary(update(m, . ~ . - regulated))$r.squared, 3), "\n")
  print(subset(pub, table == 4 & sample == "all sales" & year == yr, c(variable, estimate, std_error)))
}
#                     1932 ours          1932 published     1937 ours          1937 published
#   units             42                 42                 39                 39
#   log urban pop    -0.069 (0.018)***  -0.048 (0.014)     -0.075 (0.019)***  -0.049 (0.016)
#   log income        0.184 (0.088)*     0.141 (0.090)      0.205 (0.122)      0.123 (0.121)
#   hydro share      -0.344 (0.055)***  -0.336 (0.058)     -0.287 (0.059)***  -0.257 (0.059)
#   regulation       -0.057 (0.039)     -0.063 (0.041)     -0.089 (0.042)*    -0.102 (0.043)
#   R2 with / without regulation  .617/.595 vs .580/.554     .526/.465 vs .496/.413
# Replicated: regulation lowers prices by about 12% in 1932 (not significant)
# and 19% in 1937 (significant at 5%), as in the paper. Our urban coefficient is
# a bit larger in every year: the paper's exact definition of U is unknown.
# ---- Discussion ---------------------------------------------------------------
# 1. The naive comparison says regulation cuts prices by ~40%. With the right
#    controls, Stigler and Friedland find no significant effect (except 1937).
# 2. Why? Regulation is not randomly assigned: the states that chose it were
#    already cheaper in 1907. Omitting what makes them different gives a biased
#    coefficient. More states or more years would not fix this (see script 09).
# 3. Postscript: Peltzman (1993) reports that Claire Friedland later found an
#    error in the 1962 paper, which had understated the regulation effect by
#    about an order of magnitude, though it remained only marginally significant
#    (as cited by Lyon and Wilson, J. Regulatory Economics). Section 9 shows
#    where: with the controls rebuilt, the regulation coefficient of Table 3
#    (1922) is -0.14 (0.06), not -0.0109 (0.0068). Even famous papers deserve
#    to be replicated.
