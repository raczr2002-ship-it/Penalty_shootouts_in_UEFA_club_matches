# Run from a terminal with Rscript run.R, or source this file in RStudio.
args_all <- commandArgs(trailingOnly = FALSE)
file_arg <- grep("^--file=", args_all, value = TRUE)
source_file <- if (length(file_arg)) sub("^--file=", "", file_arg[1]) else {
  tryCatch(sys.frame(1)$ofile, error = function(e) NULL)
}
project_root <- if (length(source_file) && !is.null(source_file)) {
  dirname(normalizePath(source_file, mustWork = TRUE))
} else getwd()
for (name in c("config", "data", "variables", "descriptives", "binomial", "models", "figures", "report", "analysis")) {
  sys.source(file.path(project_root, "codes", paste0(name, ".R")), envir = environment())
}
config <- study_config()
args <- if (length(file_arg)) commandArgs(trailingOnly = TRUE) else character()
i <- 1L
while (i <= length(args)) {
  flag <- args[i]
  if (flag %in% c("--data", "--output", "--equivalence")) {
    if (i == length(args)) stop("Missing value for ", flag)
    value <- args[i + 1L]; i <- i + 1L
    key <- switch(flag, "--data" = "data", "--output" = "output", "--equivalence" = "equivalence_engine")
    config[[key]] <- value
  } else if (flag == "--no-figures") {
    config$figures <- FALSE
  } else if (flag == "--no-team-a") {
    config$include_team_a <- FALSE
  } else if (flag == "--checks-only") {
    config$checks_only <- TRUE
  } else if (flag == "--no-write") {
    config$write_outputs <- FALSE
  } else if (flag == "--help") {
    cat("Usage: Rscript run.R [--data CSV] [--output DIR] [--equivalence statsmodels|r]\n",
        "                     [--checks-only] [--no-figures] [--no-team-a] [--no-write]\n",
        "Relative paths are resolved from the project directory.\n", sep = "")
    quit(status = 0L)
  } else stop("Unknown argument: ", flag)
  i <- i + 1L
}
resolve <- function(path) {
  if (grepl("^(/|~|[A-Za-z]:)", path) || startsWith(path, "\\\\")) {
    path.expand(path)
  } else {
    file.path(project_root, path)
  }
}
config$data <- resolve(config$data); config$output <- resolve(config$output)
results <- run_study(config)
