# Run once on a fresh Mac or Windows computer with internet access.
# Requires R >= 4.2, a working CRAN mirror, and installation permissions.
if (getRversion() < "4.2.0") stop("Please install R 4.2 or newer first.")
repos <- getOption("repos")
if (!length(repos) || identical(unname(repos[[1]]), "@CRAN@"))
  options(repos=c(CRAN="https://cloud.r-project.org"))
packages <- c("readxl", "dplyr", "tidyr", "lme4", "lmerTest", "emmeans", "ggplot2")
missing <- setdiff(packages, rownames(utils::installed.packages()))
if (length(missing)) {
  message("Installing packages: ", paste(missing,collapse=", "))
  utils::install.packages(missing, repos="https://cloud.r-project.org")
}
failed <- packages[!vapply(packages, requireNamespace, logical(1), quietly=TRUE)]
if (length(failed)) stop("Packages still unavailable: ", paste(failed,collapse=", "),
                          ". Ask the lab administrator about package installation permissions.")
message("Package check complete. Next run: source('run_all.R')")
