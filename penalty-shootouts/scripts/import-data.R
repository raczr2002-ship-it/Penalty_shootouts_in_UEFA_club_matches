# Canonicalize a CSV exported from the enriched dataset; no spreadsheet library is needed.
a <- commandArgs(trailingOnly = TRUE)
if (length(a) != 2L) stop("Usage: Rscript scripts/import-data.R source.csv data/shootouts.csv")
file <- grep("^--file=", commandArgs(FALSE), value = TRUE)
root <- dirname(dirname(normalizePath(sub("^--file=", "", file[1]))))
source(file.path(root, "codes", "data.R"))
x <- read_shootouts(a[1])
x$source_row <- NULL
utils::write.csv(x, a[2], row.names = FALSE, na = "", fileEncoding = "UTF-8")
cat("Wrote", nrow(x), "matches to", a[2], "\n")
