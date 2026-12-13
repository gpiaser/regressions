# Regressions: course datasets

Datasets used in the linear regression course (Master, business school).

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
