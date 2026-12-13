# Builds stigler/regression_dataset.csv: one row per state (or group of states)
# and year, with every variable of Tables 3 and 4 already computed.
# Run from the repository root:  Rscript stigler/make_regression_dataset.R
# It reuses the code of R/11 (sections 1, 8, 9 and 10), so the numbers are the same.
invisible(capture.output(source("R/11_stigler_electricity_regulation.R")))
keep <- function(d, yr, measure) {
  data.frame(unit = d$unit, year = yr, revenue_cents = d$revenue_cents,
             log_price = round(d$log_price, 6),
             commission_year = d$commission_year, regulated = d$regulated,
             urban_thousands = round(d$urban_thousands, 3),
             log_urban = round(log10(d$urban_thousands + 1), 6),
             hydro_share = round(d$hydro_share, 6), hydro_measure = measure,
             income = if (is.null(d$income)) NA else round(d$income, 2),
             log_income = if (is.null(d$income)) NA else round(log10(d$income), 6),
             fuel_price = if (is.null(d$fuel_price)) NA else round(d$fuel_price, 4),
             log_fuel_price = if (is.null(d$fuel_price)) NA else round(log10(d$fuel_price), 6))
}
out <- rbind(keep(d12, 1912, "horsepower"), keep(d22, 1922, "horsepower"),
             keep(build_year(1932), 1932, "kilowatts"), keep(build_year(1937), 1937, "kilowatts"))
write.csv(out, "stigler/regression_dataset.csv", row.names = FALSE, na = "")
table(out$year)
