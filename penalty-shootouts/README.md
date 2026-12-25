# Penalty shootouts in UEFA club competitions

R code for the study of team strength, scoring momentum and penalty-shootout
outcomes. Data are read from CSV; results are printed in R and saved as CSV
and PNG files. No spreadsheet software is required.

## Data availability

**The observed match dataset is not included in this distribution.** Put it at
`data/shootouts.csv` before running the empirical analysis. The header-only
`data/shootouts-template.csv` and `data/dictionary.csv` describe the input.
`tests/fixtures/synthetic.csv` is artificial test data, not the study sample.
The supplied OLS coefficient reference is not a replacement for match-level data.

## Quick start

Requirements: R 4.2 or later; Python 3.10 or later for the default equivalence
backend. From the project directory:

```sh
Rscript scripts/install.R
python -m pip install -r requirements.txt
Rscript run.R
```

Select the same Python interpreter for R/reticulate if multiple installations
are present. For example:

```sh
# macOS/Linux
RETICULATE_PYTHON="$(command -v python)" Rscript run.R
```

```powershell
# Windows PowerShell
$env:RETICULATE_PYTHON = (Get-Command python).Source
Rscript run.R
```

There are no machine-specific directories in the analysis code. Relative data
and output paths are resolved from the project directory. An explicit data file
and output directory can be supplied:

```sh
Rscript run.R --data data/shootouts.csv --output outputs
```

In RStudio, open the project directory and run:

```r
source("run.R")
results$tables$descriptive_statistics
subset(results$tables$coefficients, family == "home" & estimator == "ols")
summary(results$models[["home:logit:M1"]]$fit)
```

`summary()` on an OLS fit shows conventional standard errors; use the
`coefficients` result table for HC1 inference.

## Project contents

| Path | Purpose |
|---|---|
| `run.R` | Analysis entry point and command-line options |
| `codes/config.R` | Fixed analysis settings and dependency checks |
| `codes/data.R` | CSV schema, source-header aliases and validation |
| `codes/variables.R` | Shared model variables and match-check selection |
| `codes/descriptives.R` | Descriptive statistics, season counts and histograms |
| `codes/binomial.R` | Exact binomial and equivalence tests |
| `codes/models.R` | Logit and OLS specifications, diagnostics and contrasts |
| `codes/figures.R` | Figures and plotting conventions |
| `codes/report.R` | Console summaries and CSV/PNG output |
| `codes/analysis.R` | Analysis orchestration |
| `data/` | Input template, dictionary and data instructions |
| `reference/` | Supplied OLS coefficient reference |
| `tests/` | Numerical tests and artificial fixtures |
| `.github/workflows/checks.yml` | Automated checks on synthetic data |

## Analysis definitions

### Home-oriented models

The dependent variable is one if the listed home team wins the shootout and zero
if the listed away team wins. Nominal home/away labels are retained at neutral
venues. The strength definitions are:

1. `sd1`: home minus away UEFA club coefficient;
2. `sd2`: home UEFA coefficient divided by the sum of both coefficients;
3. `sd3`: natural log of home goalkeeper value minus natural log of away value;
4. `sd4`: home goalkeeper value divided by the sum of both values.

Goalkeeper strength measures require two positive values. The other predictors
are neutral venue (1 neutral, 0 non-neutral), home team kicks first (1/0), home
minus away match goals, and signed last-goal identity (+1 home, -1 away, 0
goalless). The location source variable `extended_home` is 0 for neutral and 1
for non-neutral venues.

| Models | Additional signed timing term |
|---|---|
| M1–M4 | None |
| M5–M8 | Last goal in 86–90 **or** 116–120 |
| M9–M12 | Last goal in 75–90 **or** 106–120 |
| M13–M16 | Last goal from minute 46 through 120 |

Each block cycles through SD(1)–SD(4). Intervals are inclusive and match the stated
specification, including minute 75. A timing term is last-goal identity inside
the specified window and zero outside it or in goalless matches.

Every timing model retains general signed last-goal identity. In notation, it
contains `L + L*W`, where the second term denotes the precomputed product, not R
formula shorthand. There is **no separate W main effect**: this is a restricted
interaction specification, not a full factorial dummy interaction model.
“From minute 46” includes all extra time; it is not a rolling final-45-minute
window.

The same complete-case selection and right-hand sides are used for 16 logit
and 16 OLS linear probability models. Logit inference is model-based. OLS uses
HC1 heteroskedasticity-consistent covariance and normal/z inference, equivalent
to statsmodels' `cov_type="HC1", use_t=False`; it is not cluster-robust.

OLS coefficients are probability changes per unit; multiply by 100 for
percentage points. Do not exponentiate OLS coefficients. A signed predictor
changes by two units between away (-1) and home (+1). The momentum-contrast table
reports `2*b_last`, `2*(b_last + b_timing)` and `2*b_timing` with covariance-aware
HC1 standard errors. They are conditional model associations, not automatic
causal effects. Fitted LPM probabilities outside [0,1] are reported, not clipped.

### Team A momentum models

A reproducible allocation of listed home/away teams to Team A/B uses seed
`20260802`. CSV row order must be kept unchanged to reproduce this allocation.
The allocation uses Mersenne-Twister, Inversion and Rejection RNG settings and
is included in the selected-match checks.

C1–C3 use signed `sqrt(1/(130-t))`; C4–C6 use a period-specific denominator
`100-t` for minutes up to 90 and `130-t` for minutes 91–120. In each block the
strengths are UEFA difference, UEFA share and goalkeeper value share. A1–A3
use the full-timeline inverse without a square root; A4–A6 the period-specific
inverse; A7–A9 signed last-goal identity. These 15 models use a Team A win outcome,
signed Team A location (+1 home/-1 away/0 neutral), signed first mover and Team A
goal difference. Goalless momentum is zero.

### Binomial and equivalence tests

Five analyses use these fixed cumulative thresholds:

| Analysis | Thresholds | Success |
|---|---|---|
| UEFA coefficient difference | > 0, 5, 10, 15, 25 | Higher-coefficient team wins |
| UEFA coefficient ratio | > 1, 1.5, 2, 3, 4 | Higher-coefficient team wins |
| Goalkeeper value ratio | > 1, 1.5, 2, 3, 5 | More valuable goalkeeper's team wins |
| Last-goal timing | >= 1, 46, 75, 90, 106 | Last-goal scorer wins |
| Absolute goalkeeper log difference | > 0, 0.4, 0.8, 1.2, 1.7 | More valuable goalkeeper's team wins |

Strength ties are excluded by the strict zero/one threshold. Scoring-time tests
exclude goalless matches. No threshold is optimized using sample size or p-values.

Two-sided binomial tests use the null probability 0.5. Exact equivalence tests
use symmetric margins 0.02 and 0.05: the actual endpoints are (0.48, 0.52) and
(0.45, 0.55), **not** (0.02, 0.02) or (0.05, 0.05). The default engine calls
`statsmodels.stats.proportion.binom_tost` through reticulate and checks both
one-sided p-values against R's exact binomial tests. The reported p-value is
the maximum of the two component p-values. No t-based equivalence test is used.
Tests with zero observations return missing p-values; all-win/all-loss samples
are valid exact tests. Scenario-level p-values are unadjusted and overlapping
threshold samples are not independent replications.

The same exact test is available without Python, selected explicitly:

```sh
Rscript run.R --equivalence r
```

The selected backend and software version are recorded with every result. There
is no silent backend fallback.

Plotting reference bounds are 95% Clopper–Pearson intervals for a *balanced*
reference sample, using `n-1` if n is odd. They are not observed-data confidence
intervals or equivalence bounds. Observed 95% intervals are separately exported.

### Fit comparisons and missing data

Each regression selects finite observations for its own outcome and predictors.
There is no cross-model blanket deletion for unavailable goalkeeper values.
`estimation-rows.csv` records exact match IDs for each fit. Descriptive statistics
use available values per variable among matches with a valid outcome and include
an observation count and missing count.

Timing comparisons refit the baseline on exactly the extension's sample. Logit
comparisons include likelihood-ratio tests; OLS timing inference uses its HC1
coefficient test. AIC/BIC must be compared on identical samples. OLS AIC/BIC use
a Gaussian working likelihood and are not heteroskedasticity-robust; do not compare
them directly with Bernoulli logit AIC/BIC. R counts the Gaussian residual variance
as a likelihood parameter, which can give different absolute OLS AIC values from
software using another convention.

## Outputs and checks

`outputs/tables/` contains unrounded CSVs for descriptive summaries, selected
match checks, binomial/equivalence tests, coefficients, model definitions,
fit summaries, estimation rows, diagnostics, timing comparisons and OLS momentum
contrasts. `outputs/figures/` contains PNG figures. The console prints the main
summaries; RStudio also displays plots. `results` retains all fitted objects.
No coefficients or study findings are hardcoded into the analysis.

`outputs/session-info.txt` records R/package versions. `run-settings.csv` records
the data path, input MD5, seed and settings. Python statsmodels is pinned in
`requirements.txt`; R package versions are recorded at execution, not locked in
this distribution. After a verified study-data run, an `renv` snapshot may be
added for archival reproduction.

To inspect variables without fitting models or starting Python:

```sh
Rscript run.R --checks-only
```

Other options are `--no-figures`, `--no-team-a`, `--no-write`, and `--help`.
For example, the explicitly artificial test data can exercise the project:

```sh
Rscript run.R --data tests/fixtures/synthetic.csv --output outputs/demo --equivalence r
```

Run numerical, coding and pipeline checks:

```sh
Rscript tests/run.R
```

To test the Python bridge too, set `STUDY_TEST_PYTHON=true` and select the Python
interpreter as above. GitHub Actions does this automatically. These checks do
not need the observed dataset. They cover window endpoints, signed orientation,
seed restoration, HC1 numerical references, exact equivalence references, sample
alignment, aliased regressors, malformed data and CSV/figure output.

After running the observed data, the supplied six-decimal OLS coefficient
reference can be checked with:

```sh
Rscript scripts/check-reference.R
```

This comparison has not been established merely by distributing the code; it
requires the same observed dataset and sample definitions.

## Preparing a public release

1. Add the observed `data/shootouts.csv`, retaining row order, and verify the data dictionary.
2. Run the tests and the complete observed-data analysis; review diagnostics and reference comparisons.
3. Select finalized CSV/figure outputs to archive, if desired; generated outputs are ignored by Git by default.
4. Confirm redistribution permissions and select explicit code and data licenses. This distribution does not presume a license for the supplied scripts or third-party match data.
5. Add the final manuscript citation/DOI and archive a tagged release.

The input dataset, authors' final licensing decisions and manuscript metadata
must be supplied before a complete public research release.

## Methods and software references

- Csató, L., and Rácz, R. (2026). *When momentum beats skill: Penalty shootouts in UEFA club competitions*. Manuscript.
- [statsmodels exact binomial TOST documentation](https://www.statsmodels.org/devel/generated/statsmodels.stats.proportion.binom_tost.html).
- [sandwich covariance estimators](https://cran.r-project.org/package=sandwich).
- [R likelihood and AIC conventions](https://stat.ethz.ch/R-manual/R-devel/library/stats/html/AIC.html).
