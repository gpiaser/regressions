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

## Control variables of Tables 3 and 4 (collected from the original sources)

The paper does not print its controls, so they are being rebuilt from the sources it names (or, when it names none, the obvious census source). Each file has a `source` column. **Status: urban population (1910–1930), income (1919–21, 1929–37) and the 1912 hydro share are done. With them, Table 4 for 1912 is replicated (section 8 of the R script). The hydro share for 1922, 1932 and 1937 and the fuel price are still missing.**

### `urban_population_25000plus.csv`

`U` in the paper: "population in cities over 25,000 (in thousands)". The paper gives no source and no rule for the years between censuses.
Columns: `state`, `census_year` (1910, 1920, 1930), `pop_cities_100000_plus`, `pop_places_25000_to_100000`, `pop_places_25000_plus` (the sum: use this one, divided by 1,000).

- 1930: Fifteenth Census, *Population*, Vol. I, Table 10, p. 16.
- 1920 and 1910: Fourteenth Census, *Population*, Vol. I, Table 35, pp. 53–56.
- Check: for every census year and both size classes, the state values add up exactly to the census's own totals for the 9 geographic divisions.
- Which census goes with which year of Table 4 (1910 for 1912, 1920 for 1922, 1930 for 1932 and 1937?) is our choice: the paper does not say.

### `income_per_capita_1929_1937.csv`

`Y` in the paper: per capita state income, in dollars. Columns: `state`, `year` (1929, 1930, 1931, 1932, 1937), `income_per_capita_dollars`.

- Source: U.S. Office of Business Economics, *Personal Income by States since 1929* (Supplement to the Survey of Current Business, 1956), Table 2, p. 142. This is the source the paper cites (Table 3, note). Scan: [FRASER](https://fraser.stlouisfed.org/title/personal-income-states-since-1929-6154).
- 1922 (Table 3) also needs the 1919–21 average from M. Leven, *Income in the Various States* (NBER, 1925), which is still missing. The paper interpolates linearly between the 1919–21 and 1929–31 averages.

### `income_per_capita_1919_1921.csv`

Per capita total individual income from all sources, current dollars, 1919, 1920 and 1921. Source: M. Leven, *Income in the Various States* (NBER, 1925), Table XLIV, p. 256 (scan: [Internet Archive](https://archive.org/details/incomeinvariouss00leve)). Read from the page image and checked against the OCR text. The paper cites Leven but does not say which of his income concepts it used: this is the only per capita table Leven prints for all states.

### `horsepower_1912.csv`

Horsepower of prime movers in commercial and municipal central stations, 1912: total, steam, water wheels and turbines, gas and oil engines, and `hydro_share` = water / total (the paper's definition for 1912 and 1922).
Source: Census of Electrical Industries 1912, *Central Electric Light and Power Stations and Street and Electric Railways* (1915), Table 62, pp. 98–99 (scan: [Internet Archive](https://archive.org/details/cu31924030113058)).
Check: for every state, total = steam + water + gas, and each column adds up to the printed U.S. total.

### Replication of Table 4, 1912

| | Ours (47 units) | Published |
|---|---|---|
| Constant | 0.688 | 0.663 |
| log urban population | −0.040 (0.018) | −0.029 (0.013) |
| Hydro share | −0.561 (0.063) | −0.552 (0.062) |
| Regulation | −0.003 (0.059) | 0.003 (0.059) |
| R² with / without regulation | 0.657 / 0.657 | 0.654 / 0.654 |

Logs are base 10: natural logs give a hydro coefficient of −1.29. Nine states had no city of 25,000 in 1910, so we use log10(U + 1); the paper does not say what it did. That probably explains the small gap on urban population.

### Still missing

- `H` for 1922 (Table 3 and Table 4), 1932 and 1937 (Table 4): Census of Electrical Industries, *Central Electric Light and Power Stations*, 1922, 1932 and 1937 volumes. We found no scan we could download (HathiTrust blocks automated downloads).
- `pF`, the price of fuel in dollars per BTU-equivalent ton of bituminous coal (1922 only). The paper does not name its source.

## Checks of the transcription

- Table A2 and Table A3 were read from the PDF text and checked against the page images. Every number in Table A3 matches the PDF text.
- **Table 1 (p. 5)**: recomputed from A1 + A2. 1912 is identical (6 states at 2.30 cents, 41 at 2.99). Later years are within a few hundredths of a cent, but the state counts differ by 1 or 2: the paper does not say exactly which combined units it used each year.
- **Table 6 (p. 9), 1937**: ratio of domestic to industrial price recomputed from A3: 2.460 (32 regulated states) vs 2.047 (7 unregulated). The published figures are 2.459 and 2.047.
- **Table 8 (p. 10), 1920**: re-estimated from Table 7. We get a constant of 3.24, sales growth 0.44 (0.22), years regulated −0.016 (0.010), and R² 0.26. Published: 3.27, 0.40 (0.23), −0.017 (0.010), R² 0.21. Close but not identical.
- **Tables 3 and 4 (the main regressions) cannot be re-estimated**: the control variables (urban population, fuel cost, income per head, hydro share) are not printed in the paper.
