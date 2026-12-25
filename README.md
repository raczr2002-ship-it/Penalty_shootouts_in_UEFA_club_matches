# Penalty shootouts in UEFA club competitions

R code for Csató, L., and Rácz, R. (2026). *When momentum beats skill: Penalty shootouts in UEFA club competitions*. 
Data are read from CSV; results are saved as CSV and
PNG files. The analysis, tests and reference-generation utilities use R only.
No spreadsheet software is required.

## Data

`data/shootouts.csv` contains the 292 supplied observed matches, encoded as UTF-8
with comma separators and ISO dates. `data/dictionary.csv` describe the input. 

## Quick start

Requirements: R 4.2 or later. The only additional packages are `ggplot2` and
`sandwich`. From the project directory:

```sh
Rscript scripts/install.R
Rscript run.R
```

In RStudio, open `PenaltyShootouts.Rproj` and run:

```r
source("run.R")
results$tables$descriptive_statistics
results$tables$model_summary
subset(results$tables$coefficients, family == "home" & estimator == "ols")
```

The native R exact-binomial backend is the default. There is no external
interpreter, bridge package or environment selection to configure.

The reader detects comma or semicolon separators, prefers UTF-8 and can decode
Windows-1252 exports with a warning. It accepts ISO dates or unambiguous
year-first dotted dates with an optional time, without guessing day/month order.
Relative data and output paths are resolved from the project directory:

```sh
Rscript run.R --data data/shootouts.csv --output outputs
Rscript run.R --checks-only
Rscript run.R --no-figures
```

Other options are `--no-team-a`, `--no-write`, `--equivalence r` and `--help`.
The equivalence flag is retained for command-line compatibility; only `r` is
accepted. To exercise the artificial fixture explicitly:

```sh
Rscript run.R --data tests/fixtures/synthetic.csv --output outputs/demo
```

## Project contents

| Path | Purpose |
|---|---|
| `run.R` | Analysis entry point and command-line options |
| `codes/config.R` | Fixed settings and dependency checks |
| `codes/data.R` | CSV reader, source-header aliases and validation |
| `codes/variables.R` | Shared model variables and match-check selection |
| `codes/descriptives.R` | Descriptive statistics, season counts and histograms |
| `codes/binomial.R` | Exact binomial and equivalence tests in R |
| `codes/models.R` | Logit and OLS specifications, diagnostics and contrasts |
| `codes/figures.R` | Figures and plotting conventions |
| `codes/report.R` | Console summaries and CSV/PNG output |
| `codes/analysis.R` | Analysis orchestration |
| `data/` | Observed data, input template and dictionary |
| `reference/` | Supplied OLS coefficient reference |
| `tests/` | R checks and artificial numerical fixtures |
| `.github/workflows/checks.yml` | R-only automated checks |

## Analysis definitions

### Home-oriented models

The outcome is one if the listed home team wins the shootout and zero if the
listed away team wins. Nominal home/away labels are retained at neutral venues.
The strength definitions are:

1. `sd1`: home minus away UEFA club coefficient;
2. `sd2`: home UEFA coefficient divided by the sum of both coefficients;
3. `sd3`: natural log of home goalkeeper value minus natural log of away value;
4. `sd4`: home goalkeeper value divided by the sum of both values.

Goalkeeper strength measures require two positive values. Other predictors are
neutral venue (1 neutral, 0 non-neutral), home team kicks first (1/0), home minus
away goals, and signed last-goal identity (+1 home, -1 away, 0 goalless). The source
`extended_home` variable is 0 for neutral and 1 for non-neutral venues.

| Models | Additional signed timing term |
|---|---|
| M1–M4 | None |
| M5–M8 | Last goal in 86–90 **or** 116–120 |
| M9–M12 | Last goal in 75–90 **or** 106–120 |
| M13–M16 | Last goal from minute 46 through 120 |

Each block cycles through SD(1)–SD(4). Windows are inclusive, including minute 75.
A timing term is signed last-goal identity inside the window and zero outside
it or in goalless matches. General signed last-goal identity is retained in each
extension. Thus the specification includes `L` and the precomputed product
`L*W`, but **not** a separate `W` main effect. “From minute 46”
includes all extra time.

Identical complete-case rules and right-hand sides are used for 16 logit and
16 OLS linear probability models. Logit inference is model-based. OLS uses
HC1 heteroskedasticity-consistent covariance and normal/z inference. Use the exported `coefficients` table for robust inference:
`summary()` on a stored OLS fit shows conventional standard errors.
OLS coefficients are probability changes per unit.

### Team A momentum models

Allocation of listed home/away teams to Team A/B uses seed `20260802`, with
Mersenne-Twister, Inversion and Rejection RNG settings. CSV row order must stay
unchanged to reproduce this allocation.

C1–C3 use signed `sqrt(1/(130-t))`; C4–C6 use the period-specific denominator
`100-t` up to minute 90 and `130-t` for minutes 91–120. Within each block, strengths
are UEFA difference, UEFA share and goalkeeper value share. A1–A3 use the
full-timeline inverse without a square root, A4–A6 the period-specific inverse,
and A7–A9 signed last-goal identity. These 15 logit models use a Team A win outcome,
signed location (+1 home/-1 away/0 neutral), signed first mover and Team A goal
difference. Goalless momentum is zero.

### Binomial and equivalence tests

The fixed cumulative cutoffs are:

| Analysis | Thresholds | Success |
|---|---|---|
| UEFA coefficient difference | > 0, 5, 10, 15, 25 | Higher-coefficient team wins |
| UEFA coefficient ratio | > 1, 1.5, 2, 3, 4 | Higher-coefficient team wins |
| Goalkeeper value ratio | > 1, 1.5, 2, 3, 5 | More valuable goalkeeper's team wins |
| Last-goal timing | >= 1, 46, 75, 90, 106 | Last-goal scorer wins |
| Absolute GK log difference | > 0, 0.4, 0.8, 1.2, 1.7 | More valuable goalkeeper's team wins |

Strength ties are excluded by the strict zero/one cutoff. Timing tests exclude
goalless matches. 

Two-sided tests use `stats::binom.test` against probability 0.5. Exact equivalence
tests use two one-sided `stats::binom.test` calls:

```r
p_low <- stats::binom.test(count, nobs, p = low, alternative = "greater")$p.value
p_upp <- stats::binom.test(count, nobs, p = upp, alternative = "less")$p.value
pvalue <- max(p_low, p_upp)
```

Margins of 0.02 and 0.05 around 0.5 correspond to actual endpoints (0.48, 0.52)
and (0.45, 0.55), **not** (0.02, 0.02) or (0.05, 0.05). This is exact-binomial TOST,
not a t-based approximation. The same inclusive binomial tails and maximum rule
are retained. Outputs record engine `r` and the R version. Zero-observation tests
return missing p-values; all-win/all-loss samples remain valid exact tests.
Scenario-level tests are unadjusted and overlapping samples are not independent
replications.

Plotting bounds are 95% Clopper–Pearson intervals for a *balanced* reference
sample, using `n-1` if n is odd. Observed 95% intervals are exported separately.

### Fit comparisons and missing data

Each model uses finite observations for its own outcome and predictors. Missing
GK values do not cause blanket deletion in every model. `estimation-rows.csv`
records sample IDs. Descriptive summaries use available values per variable
among matches with a valid outcome and include valid/missing counts.

Timing comparisons refit the baseline on the extension's exact sample. Logit
comparisons include likelihood-ratio tests; OLS timing tests use HC1 inference.

## Outputs

`outputs/tables/` contains unrounded CSVs for descriptive summaries, selected
matches, binomial/equivalence tests, coefficients, model definitions, fit,
estimation rows, diagnostics, timing comparisons and momentum contrasts.
`outputs/figures/` contains PNGs. Console summaries and RStudio plots are included;
`results` retains all fitted objects. R/package versions are recorded in `session-info.txt`, while
`run-settings.csv` records the input MD5 and analysis settings. R package versions
are recorded, not locked in this distribution.

