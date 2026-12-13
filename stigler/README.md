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

## `regression_dataset.csv`: everything in one file

One row per state (or group of states) and year: 1912 (47 rows), 1922 (47), 1932 (42), 1937 (39). Built by `stigler/make_regression_dataset.R` from the files below, with the same code as `R/11`.

| Column | Meaning |
|---|---|
| `unit`, `year` | State or group of states (see Table A2), year |
| `revenue_cents`, `log_price` | Average revenue per kWh (Table A2), and its log10 |
| `commission_year`, `regulated` | Year of the commission (latest in a group); `regulated` = 1 if commission year ≤ year − 3 |
| `urban_thousands`, `log_urban` | Population of places of 25,000+ in thousands (1910 census for 1912, 1920 for 1922, 1930 for 1932 and 1937); `log_urban` = log10(U + 1), because some states have no such city (U = 0) |
| `hydro_share`, `hydro_measure` | Hydro share, measured with horsepower (1912, 1922) or kilowatts (1932, 1937) |
| `income`, `log_income` | Income per head in dollars (1922 interpolated, 1932 and 1937 OBE; empty for 1912), and its log10 |
| `fuel_price`, `log_fuel_price` | Dollars per ton of coal equivalent (1922 only), and its log10 |

Tables 3 and 4 in R, straight from the file:

```r
d <- read.csv("https://raw.githubusercontent.com/gpiaser/regressions/main/stigler/regression_dataset.csv")
# Table 4, 1912 and 1922
lm(log_price ~ log_urban + hydro_share + regulated, data = subset(d, year == 1912))
lm(log_price ~ log_urban + hydro_share + regulated, data = subset(d, year == 1922))
# Table 3, 1922
lm(log_price ~ log_urban + log_fuel_price + log_income + hydro_share + regulated, data = subset(d, year == 1922))
# Table 4, 1932 and 1937
lm(log_price ~ log_urban + log_income + hydro_share + regulated, data = subset(d, year == 1932))
lm(log_price ~ log_urban + log_income + hydro_share + regulated, data = subset(d, year == 1937))
```

## Control variables of Tables 3 and 4 (collected from the original sources)

The paper does not print its controls, so they are being rebuilt from the sources it names (or, when it names none, the obvious census source). Each file has a `source` column. **Status: all controls are rebuilt. Table 4 is replicated for 1912, 1922, 1932 and 1937, and Table 3 for 1922 (sections 8–10 of the R script). In Table 3 the published regulation coefficient looks about ten times too small: see below.**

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
- 1922 (Table 3) also needs the 1919–21 average from M. Leven (next file). The paper interpolates linearly between the 1919–21 and 1929–31 averages: 1922 = 1919–21 + 0.2 × (1929–31 − 1919–21).

### `income_per_capita_1919_1921.csv`

Per capita total individual income from all sources, current dollars, 1919, 1920 and 1921. Source: M. Leven, *Income in the Various States* (NBER, 1925), Table XLIV, p. 256 (scan: [Internet Archive](https://archive.org/details/incomeinvariouss00leve)). Read from the page image and checked against the OCR text. The paper cites Leven but does not say which of his income concepts it used: this is the only per capita table Leven prints for all states.

### `horsepower_1912.csv`

Horsepower of prime movers in commercial and municipal central stations, 1912: total, steam, water wheels and turbines, gas and oil engines, and `hydro_share` = water / total (the paper's definition for 1912 and 1922).
Source: Census of Electrical Industries 1912, *Central Electric Light and Power Stations and Street and Electric Railways* (1915), Table 62, pp. 98–99 (scan: [Internet Archive](https://archive.org/details/cu31924030113058)).
Check: for every state, total = steam + water + gas, and each column adds up to the printed U.S. total.

### `horsepower_1922.csv`

Same variables for 1922 (commercial and municipal stations; `hp_internal_combustion` replaces gas and oil engines). Source: Census of Electrical Industries 1922, *Central Electric Light and Power Stations* (1925), Table 35, pp. 66–68. Delaware, Maryland and D.C. are printed together. Check: for every state, total = steam + water + internal combustion, and each column adds up to the printed U.S. total.

### `fuel_1922.csv`

`pF` in Table 3: "cost of fuel per BTU-equivalent ton of bituminous coal". Source: same volume, Table 81, pp. 142–145 (cost of fuel and quantity by kind, commercial and municipal stations). Columns: cost in dollars, quantities of anthracite (long tons), bituminous coal, coke (short tons), fuel oil (barrels), gas (thousand cubic feet), then `coal_equivalent_tons` and `fuel_price_per_coal_ton` = cost / coal equivalent.
- Conversion to tons of coal: the ratios "supplied by the Bureau of Mines" that the Census used for its own 1922 total (Census of Electrical Industries 1927, Table 9 and its footnote, p. 26): 4 barrels of oil, 23,000 cubic feet of natural gas or 1.15 tons of coke = 1 ton of coal; anthracite is converted from long to short tons (× 1.12). The 1922 census does not separate natural from manufactured gas, and the Census treated all 1922 gas as natural. Check: with these ratios, the states add up to 30,200,529 tons, exactly the Census's 1922 figure.
- Sensitivity: `coal_equivalent_tons_btu1937` and `fuel_price_per_coal_ton_btu1937` use the Bureau of Mines heat values printed in the 1937 census (Table 3, footnote, p. 11): anthracite 13,600 BTU per pound, bituminous and coke 13,100, fuel oil 6,000,000 per barrel, natural gas 1,075 per cubic foot. Table 3 hardly changes (regulation −0.141 instead of −0.140).
- The paper does not say which factors it used.
- The census gives no split of bituminous coal and lignite, and no heat value by state: every ton of coal counts the same.
- North and South Carolina are printed together (both get the same price), and so are Delaware, Maryland and D.C.
- West Virginia's gas quantity is illegible in the scan; 2,488,646 is the division total minus the other states.
- Check: each division and the U.S. total add up exactly.
- Idaho is an outlier: almost no fuel ($2,067 for 93 barrels of oil; 99% hydro), so a price of $89 per ton. This comes from the data, not from the conversion.

### `generator_kw_1932_1937.csv`

For 1932 and 1937 the paper measures the hydro share with generator capacity: hydroelectric kW / all kW. Columns: `kw_total`, `kw_fuel`, `kw_hydro`, `hydro_share`.
- 1932: Census of Electrical Industries 1932, *Central Electric Light and Power Stations*, Table 27, p. 46.
- 1937: Census of Electrical Industries 1937, *Electric Light and Power Industry*, Table 23, p. 39.
- Printed together: Vermont and Rhode Island; Delaware, D.C. and Maryland; Arizona and New Mexico.
- Check: total = fuel + hydro for every row, the printed percentages match, and each division and the U.S. total add up exactly.

### `state_population_1920_1930.csv`

Population of the states that the paper groups together, used to weight income per head inside a group. Source: Fifteenth Census (1930), *Population*, Vol. I, Table 5, p. 10.

### Replication of Table 4, 1912

| | Ours (47 units) | Published |
|---|---|---|
| Constant | 0.688 | 0.663 |
| log urban population | −0.040 (0.018) | −0.029 (0.013) |
| Hydro share | −0.561 (0.063) | −0.552 (0.062) |
| Regulation | −0.003 (0.059) | 0.003 (0.059) |
| R² with / without regulation | 0.657 / 0.657 | 0.654 / 0.654 |

Logs are base 10: natural logs give a hydro coefficient of −1.29. Nine states had no city of 25,000 in 1910, so we use log10(U + 1); the paper does not say what it did. That probably explains the small gap on urban population.

### Replication of Tables 3 and 4, 1922–1937

| | Table 4 1922 | Table 3 1922 | Table 4 1932 | Table 4 1937 |
|---|---|---|---|---|
| Units | 47 | 47 | 42 | 39 |
| log urban population | −0.055 (0.022) / −0.053 (0.024) | −0.077 (0.023) / −0.059 (0.025) | −0.069 (0.018) / −0.048 (0.014) | −0.075 (0.019) / −0.049 (0.016) |
| log fuel price | | −0.238 (0.110) / +0.060 (0.167) | | |
| log income per head | | 0.357 (0.177) / 0.230 (0.204) | 0.184 (0.088) / 0.141 (0.090) | 0.205 (0.122) / 0.123 (0.121) |
| Hydro share | −0.474 (0.075) / −0.508 (0.081) | −0.403 (0.077) / −0.498 (0.083) | −0.344 (0.055) / −0.336 (0.058) | −0.287 (0.059) / −0.257 (0.059) |
| **Regulation** | −0.084 (0.055) / −0.071 (0.060) | **−0.140 (0.059) / −0.0109 (0.0068)** | −0.057 (0.039) / −0.063 (0.041) | −0.089 (0.042) / −0.102 (0.043) |
| R² with / without regulation | .568/.544 / .546/.531 | .627/.576 / .567/.540 | .617/.595 / .580/.554 | .526/.465 / .496/.413 |

Each cell: ours / published. Table 4 is close in every year. Our urban coefficient is somewhat larger from 1932 on (we use the 1930 census for both 1932 and 1937; the paper does not say what it used).

**Table 3, regulation.** The published coefficient and its standard error are both about ten times smaller than ours, and ten times smaller than Table 4's for the same year (s.e. 0.0068 vs 0.0596): adding two controls cannot do that. This matches the error Claire Friedland later found in the paper, which, according to Peltzman (1993), understated the effect of regulation by about an order of magnitude. Corrected, regulation lowers prices by about 28% in 1922, significant at 5%. The fuel price coefficient also differs (−0.24 vs +0.06): this comes from Idaho. Without Idaho it is −0.06 (0.15), and regulation is still −0.12 (0.06).

### Still missing

- The output equation of Table 3 (log kWh sold) is not re-estimated: total kWh by state is not in this folder.

## Checks of the transcription

- Table A2 and Table A3 were read from the PDF text and checked against the page images. Every number in Table A3 matches the PDF text.
- **Table 1 (p. 5)**: recomputed from A1 + A2. 1912 is identical (6 states at 2.30 cents, 41 at 2.99). Later years are within a few hundredths of a cent, but the state counts differ by 1 or 2: the paper does not say exactly which combined units it used each year.
- **Table 6 (p. 9), 1937**: ratio of domestic to industrial price recomputed from A3: 2.460 (32 regulated states) vs 2.047 (7 unregulated). The published figures are 2.459 and 2.047.
- **Table 8 (p. 10), 1920**: re-estimated from Table 7. We get a constant of 3.24, sales growth 0.44 (0.22), years regulated −0.016 (0.010), and R² 0.26. Published: 3.27, 0.40 (0.23), −0.017 (0.010), R² 0.21. Close but not identical.
- **Tables 3 and 4**: the controls are not printed in the paper; they were rebuilt from the censuses (see above).
