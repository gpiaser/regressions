# Regressions: course datasets and R scripts

Datasets and R scripts for the linear regression course (Master, business school).
Every regression shown in the slides can be reproduced with the scripts in `R/`.

## Getting started

1. Install R (and, if you like, RStudio).
2. Download this repository (green **Code** button, then **Download ZIP**), unzip it, and open R in the unzipped folder.
3. Run `R/00_install_packages.R` once. It installs five packages: `lmtest`, `sandwich`, `car`, `tseries`, `ggplot2`.
4. Open any script and run it line by line. Each script runs on its own: it reads its data from your copy of the repository, or downloads it from GitHub if it can't find it.

Stars follow R's own `summary()` convention, which is also the one in the slides: \* 5%, \*\* 1%, \*\*\* 0.1% (and `.` for 10%). The scripts also print a small table, `reg_table()`, with the coefficient, standard error, p-value and stars on one line.

## R scripts

| Script | Course part | What it shows |
|---|---|---|
| `R/00_install_packages.R` | | Installs the packages (run once) |
| `R/01_galton_regression_to_the_mean.R` | 1 | Why "regression": sons of tall fathers are tall, but less so |
| `R/02_stores_least_squares_F_R2.R` | 2, 3, 4 | Least squares, F test, R², p-values (with a permutation experiment), region dummies |
| `R/03_everything_is_a_regression.R` | 5 | t test, correlation test and one-way ANOVA are regressions |
| `R/04_exam_anova_omitted_variable.R` | 5, 6 | ANOVA on the exam copies; the "harsh" prof C disappears once foreign students are accounted for; interaction |
| `R/05_two_way_anova_interaction.R` | 4, 5 | Two qualitative variables, interaction, reading the coefficients |
| `R/06_manova_several_outcomes.R` | 5 | MANOVA: several outcomes (basket, satisfaction, visits), same explanatory variable |
| `R/07_ancova.R` | To go further | ANCOVA: campaign effects controlling for income (parallel lines) |
| `R/08_heteroskedasticity_robust_bootstrap.R` | 6 (technical) | Heteroskedasticity, robust standard errors, bootstrap |
| `R/09_omitted_variable_more_data.R` | 6 (structural) | Omitted talent in a wage regression: more data gives a more precise wrong answer |
| `R/10_finance_time_series.R` | 6 (technical) | S&P 500 prices vs returns (charts, 7-lag tables, OLS vs Newey-West standard errors), Dickey-Fuller test |
| `R/11_stigler_electricity_regulation.R` | 6 (structural) | Real data: did state commissions lower electricity prices? Stigler and Friedland (1962), self-selection of regulated states |
| `R/12_spurious_regression_sp500_brent.R` | 6 (technical) | Spurious regression: S&P 500 on Brent in levels, autocorrelated residuals, Durbin-Watson, R² > DW rule, same regression in daily changes; two independent random walks |

## Simulated data for the slides' examples (`simulated/`)

These datasets were simulated, so the true values are known: compare them with your estimates.

| File | Rows | Columns | True model |
|---|---|---|---|
| `galton_simulated.csv` | 300 | `father_height`, `son_height` (cm) | son = 175 + 0.5 × (father − 175) + noise |
| `stores.csv` | 240 | `sales`, `ad` (k€/month), `price` (index, 100 = market), `region` (North, South, East) | sales = 120 + 3·ad − 1.2·(price − 100) − 8·South + 2·East + noise |
| `campaign_region.csv` | 240 | `campaign` (A, B, C), `region` (North, South), `basket` (€) | cell means North 52/55/58, South 50/60/49 |
| `campaigns_manova.csv` | 180 | `campaign`, `basket` (€), `satisfaction` (/10), `visits` (per month) | means A (50, 7.0, 3.0), B (54, 7.3, 3.4), C (53, 6.6, 3.6), correlated outcomes |
| `campaigns_ancova.csv` | 180 | `campaign`, `income` (k€/year), `basket` (€) | basket = 20 + 0.5·income + 6·B + 3·C + noise |

The heteroskedasticity and wage examples (scripts 08 and 09) simulate their own data.

## `exam/exam_grades.csv` (simulated)

90 anonymous exam copies graded by three professors. **Simulated data**, built for teaching (ANOVA and omitted-variable bias).

| Column | Description |
|---|---|
| `copy_id` | Anonymous copy identifier (C001 to C090) |
| `prof` | Grading professor: A, B or C (prof C teaches the international track) |
| `foreign_student` | 1 if the student is a foreign student, 0 otherwise |
| `grade` | Exam grade out of 20 |

Regressing `grade` on `prof` alone makes professor C look harsh; adding `foreign_student` makes the professor effect vanish (omitted variable).

## `finance/sp500_daily_1999_2018.csv` (real data)

S&P 500 daily adjusted close, 1999-01-04 to 2018-12-31 (5,031 trading days).
Source: Yahoo Finance, as bundled in the `arch` Python package (`arch.data.sp500`, Kevin Sheppard).

| Column | Description |
|---|---|
| `date` | Trading date (YYYY-MM-DD) |
| `sp500_adj_close` | Adjusted closing level of the S&P 500 |

## `finance/sp500_brent_daily_2009_2018.csv` (real data)

The S&P 500 series above merged with the Brent crude oil spot price, 2009 to 2018 (2,500 days).
Brent source: U.S. Energy Information Administration (EIA), via github.com/datasets/oil-prices (`brent-daily.csv`).

| Column | Description |
|---|---|
| `date` | Trading date (YYYY-MM-DD) |
| `sp500` | S&P 500 adjusted close |
| `brent` | Brent spot price, USD per barrel |

Used to show spurious regression between two trending series (levels vs. returns).

## `stigler/` (real data)

Tables transcribed from Stigler and Friedland (1962), "What Can Regulators Regulate? The Case of Electricity", *Journal of Law and Economics* 5: state commission dates, average revenue per kWh by state (1907 to 1937), and the 20 utilities of the investor test. The paper's published regression results are included too. See [`stigler/README.md`](stigler/README.md) for sources, page numbers and transcription checks.

Regulated states had prices 30 to 40% lower, but they were already cheaper in 1907, before any commission existed. Once the paper controls for what makes states different, the regulation effect is small and not significant.
