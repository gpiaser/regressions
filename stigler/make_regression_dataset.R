# Builds stigler/regression_dataset.csv: one row per state (or group of states)
# and year, with every variable of Tables 3 and 4 already computed.
# Run from the repository root:  Rscript stigler/make_regression_dataset.R
# It reuses the code of R/11 (sections 1, 8, 9 and 10), so the numbers are the same.
invisible(capture.output(source("R/11_stigler_electricity_regulation.R")))
keep <- function(d, yr, measure) {
  data.frame(unit = d$unit, year = yr,
             P = d$revenue_cents, logP = round(d$log_price, 6),
             R = d$regulated, commission_year = d$commission_year,
             U = round(d$urban_thousands, 3), logU = round(log10(d$urban_thousands + 1), 6),
             F = if (is.null(d$fuel_price)) NA else round(d$fuel_price, 4),
             logF = if (is.null(d$fuel_price)) NA else round(log10(d$fuel_price), 6),
             Y = if (is.null(d$income)) NA else round(d$income, 2),
             logY = if (is.null(d$income)) NA else round(log10(d$income), 6),
             H = round(d$hydro_share, 6), H_measure = measure)
}
out <- rbind(keep(d12, 1912, "horsepower"), keep(d22, 1922, "horsepower"),
             keep(build_year(1932), 1932, "kilowatts"), keep(build_year(1937), 1937, "kilowatts"))
write.csv(out, "stigler/regression_dataset.csv", row.names = FALSE, na = "")
table(out$year)
