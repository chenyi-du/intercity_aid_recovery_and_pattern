# R dependencies for the replication package (R 4.3.3)
# Run from the repository root: Rscript requirements.R
source("shared_code/check_package_versions.R")

packages <- c(
  arrow = "19.0.1.1",
  data.table = "1.17.8",
  fixest = "0.13.2",
  ggplot2 = "4.0.2",
  glmnet = "4.1-10",
  knitr = "1.51",
  lme4 = "1.1-37",
  patchwork = "1.3.0",
  ragg = "1.5.0",
  rmarkdown = "2.30",
  scales = "1.4.0",
  sf = "1.0-20",
  systemfonts = "1.3.1",
  xgboost = "3.2.1.1"
)

check_package_versions(packages, install = TRUE)

matches <- vapply(names(packages), function(pkg) {
  nzchar(system.file(package = pkg)) &&
    utils::packageVersion(pkg) == package_version(packages[[pkg]])
}, logical(1))

if (any(!matches)) {
  stop("Required package versions not installed: ",
       paste(names(packages)[!matches], collapse = ", "))
}
message("All required R package versions are installed.")
