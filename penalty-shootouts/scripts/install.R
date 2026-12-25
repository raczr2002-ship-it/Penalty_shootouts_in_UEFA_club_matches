options(repos = c(CRAN = "https://cloud.r-project.org"))
packages <- c("ggplot2", "sandwich", "reticulate")
missing <- packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) install.packages(missing)
cat("R dependencies available. For Python equivalence tests also run:\n",
    "python -m pip install -r requirements.txt\n", sep = "")
