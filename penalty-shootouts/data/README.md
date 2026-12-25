# Input data

Place one observed match per row in `shootouts.csv`, UTF-8 encoded with a comma
separator, a header row, decimal points and ISO dates (`YYYY-MM-DD`). Missing
values are blank or `NA`; do not replace unavailable goalkeeper values with zero.

`shootouts-template.csv` contains column names only, not observations.
`dictionary.csv` lists canonical names and accepted source-header aliases.
The reader also accepts headers from the enriched dataset, such as `Home team`,
`Home team UEFA coefficient` and `home_tm_value_eur`; do not supply both an alias
and its canonical name.

Use numeric euro amounts for goalkeeper values. The parser additionally accepts
`€`, valid comma thousands separators, and `k`/`m` suffixes. Decimal commas are
not accepted. Shares/logarithms require positive values for both goalkeepers.
Zero coefficients are allowed if the UEFA share denominator is positive.

Keep the CSV row order unchanged when reproducing the seeded Team A models.
Use a stable unique `match_id` if available; otherwise IDs are assigned from row
positions. The source `orig_row_id` header maps to `match_id`.

Normalize stoppage time by period: `90+3` is minute 90, not 93; `120+2` is minute
120. Optional `last_goal_clock` text is checked against this normalized minute.
All last-goal variables are zero for a goalless match, even with a blank minute.
For a scoring match, an unavailable last scorer or time is missing, not zero.
By default, timing-based binomial analysis stops if a known last scorer has no
valid minute. This strictness can be changed explicitly in `codes/config.R`;
regression complete-case samples are always recorded.

Export the enriched dataset to CSV, then canonicalize it if desired:

```sh
Rscript scripts/import-data.R path/to/export.csv data/shootouts.csv
```

The observed data were not supplied with the source scripts in this distribution.
Do not copy the synthetic test data here and present them as the research sample.
