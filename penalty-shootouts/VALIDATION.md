# Validation status

## Completed for this distribution

- Reviewed the four supplied analysis scripts and consolidated their substantive
  specifications into shared data preparation and named model families.
- Checked the artificial CSV fixture and its schema.
- Generated independent numerical references with statsmodels 0.14.6 / SciPy
  for 216 home-model coefficient records, 25 binomial scenarios and 50 exact
  equivalence tests.
- Independently checked HC1 sandwich covariance arithmetic and 40 signed
  momentum contrasts on the artificial fixture.
- Checked R source delimiters/string literals, file references, workflow YAML,
  project paths, and the absence of spreadsheet imports/exports and personal
  machine paths.

## Must be executed before publication

An R runtime and the observed match-level dataset were not available when this
project was prepared. The R test suite, the full R/Python bridge and the GitHub
Actions workflow have therefore **not been executed in this environment**.
Static checks and Python numerical references do not substitute for those runs.

Run `Rscript tests/run.R` and the complete observed-data analysis before release.
The included GitHub workflow performs the synthetic checks with the actual
Python equivalence backend when the repository is uploaded. Inspect its result;
its presence alone does not establish that the checks pass.

The supplied empirical OLS reference has not been reproduced without the observed
CSV. It is included for comparison using `scripts/check-reference.R`, not as
proof of a completed replication.
