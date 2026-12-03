# Run once:  Rscript install_packages.R
pkgs <- c("data.table", "zoo", "ggplot2", "gridExtra", "scales", "forecast", "prophet", "gbm", "jsonlite", "rmarkdown", "knitr")
miss <- pkgs[!pkgs %in% rownames(installed.packages())]
if (length(miss)) install.packages(miss, repos = "https://cloud.r-project.org")
cat("All packages available:", all(pkgs %in% rownames(installed.packages())), "\n")
# NOTE: 'prophet' needs a C++ toolchain (Windows: install Rtools from https://cran.r-project.org/bin/windows/Rtools/ first).
# R 4.1+ is required (the notebook uses the |> pipe).
