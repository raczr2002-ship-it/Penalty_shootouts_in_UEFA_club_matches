a <- commandArgs(trailingOnly = TRUE)
file <- grep("^--file=", commandArgs(FALSE), value = TRUE)
root <- dirname(dirname(normalizePath(sub("^--file=", "", file[1]))))
path <- if (length(a)) a[1] else file.path(root, "outputs/tables/coefficients.csv")
if (!file.exists(path)) stop("Run the observed-data analysis first: missing ", path)
actual <- subset(read.csv(path, stringsAsFactors = FALSE), family == "home" & estimator == "ols")
reference <- read.csv(file.path(root, "reference/ols-coefficients.csv"), stringsAsFactors = FALSE)
joined <- merge(actual, reference, by = c("model", "variable"), suffixes = c("_actual", "_reference"), all = TRUE)
if (nrow(joined) != 108L || anyNA(joined$model)) stop("Unexpected reference/model alignment.")
for (column in c("estimate", "std.error", "p.value")) {
  difference <- abs(joined[[paste0(column, "_actual")]] - joined[[paste0(column, "_reference")]])
  if (any(!is.finite(difference)) || any(difference > 1e-6)) {
    print(joined[!is.finite(difference) | difference > 1e-6,
      c("model", "variable", paste0(column, c("_actual", "_reference")))], row.names = FALSE)
    stop("Reference discrepancy in ", column, "; check dataset version, sample rows and coding.")
  }
}
cat("Home-oriented OLS coefficients, HC1 SEs and p-values match the supplied six-decimal reference.\n")
