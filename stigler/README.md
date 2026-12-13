# Stigler and Friedland (1962): electricity regulation data

Real historical data transcribed from the tables printed in:

> Stigler, G. J. and Friedland, C. (1962). "What Can Regulators Regulate? The Case of Electricity". *Journal of Law and Economics*, 5, 1–16.

The underlying source is the U.S. Census Bureau, *Census of Electrical Industries* (quinquennial). Only values printed in the paper are included. Nothing was imputed. Cells the Census withheld (marked `*` in the paper) are left empty.

The script `R/11_stigler_electricity_regulation.R` uses these files.

## Files

### `commissions_tableA1.csv` (Table A1, p. 13)

| Column | Description |
|---|---|
| `state` | State (48 states and Washington, D.C.; Delaware's 1949 date is included but unused) |
| `commission_year` | Year the state commission got jurisdiction over electric rates. Empty = none through 1960 (Iowa, Minnesota, South Dakota, Texas) or none in cities (Nebraska) |
| `footnotes` | Footnote letters of Table A1 |
| `footnote_text` | Footnotes, shortened |

The paper counts a state as regulated from **three years after** its commission was created (footnote 2, p. 4).

### `revenue_per_kwh_tableA2.csv` (Table A2, p. 14)

Average revenue per kWh (cents) by state, 1907, 1912, 1917, 1922, 1927, 1932, 1937. Long format: `unit`, `year`, `revenue_cents`.
`unit` is a state, or one of the four combinations that the paper gives in the table's footnote when the Census published states together (`Vermont + Rhode Island`, `Montana + Utah`, `Delaware + Maryland + D.C.`, `Delaware + Maryland + D.C. + West Virginia`).

### `revenue_by_customer_tableA3.csv` (Table A3, p. 15)

Average revenue per kWh (cents) for `domestic` and `commercial_industrial` customers, 1932 and 1937. Same `unit` convention. Values marked `*` in the paper (combined data) are the combination rows.

### `companies_table7.csv` (Table 7, p. 10)

20 electric utilities: `state`, `company`, `regulation_year` (empty = not regulated in 1920), `market_value_1920` (value in 1920 of $1,000 invested in 1907, dividends reinvested), `sales_change_1907_1920_pct`.

### `published_results.csv` (Tables 3, 4 and 8, pp. 6, 7, 10)

The regression coefficients and standard errors printed in the paper, one row per coefficient, with the R² including and excluding regulation. Logs are base 10 (assumed: the paper does not say).
Note: Table 4, domestic customers 1937, prints a standard error of .409 for the hydro share. It is probably a typo for .049, but it is kept as printed.

## Checks of the transcription

- Table A2 and Table A3 were read from the PDF text and checked against the page images. Every number in Table A3 matches the PDF text.
- **Table 1 (p. 5)**: recomputed from A1 + A2. 1912 is identical (6 states at 2.30 cents, 41 at 2.99). Later years are within a few hundredths of a cent, but the state counts differ by 1 or 2: the paper does not say exactly which combined units it used each year.
- **Table 6 (p. 9), 1937**: ratio of domestic to industrial price recomputed from A3: 2.460 (32 regulated states) vs 2.047 (7 unregulated). The published figures are 2.459 and 2.047.
- **Table 8 (p. 10), 1920**: re-estimated from Table 7. We get a constant of 3.24, sales growth 0.44 (0.22), years regulated −0.016 (0.010), and R² 0.26. Published: 3.27, 0.40 (0.23), −0.017 (0.010), R² 0.21. Close but not identical.
- **Tables 3 and 4 (the main regressions) cannot be re-estimated**: the control variables (urban population, fuel cost, income per head, hydro share) are not printed in the paper.
