# Package versions
check_package_versions <- function(versions, install = FALSE) {
  matches <- function(pkg) {
    nzchar(system.file(package = pkg)) &&
      utils::packageVersion(pkg) == package_version(versions[[pkg]])
  }
  needed <- names(versions)[!vapply(names(versions), matches, logical(1))]
  if (length(needed) && !install) {
    message("Requested package versions: ", paste(paste0(needed, " ", versions[needed]), collapse = ", "))
  }
  if (length(needed) && install) {
    if (!requireNamespace("remotes", quietly = TRUE))
      install.packages("remotes", repos = "https://cloud.r-project.org")
    for (pkg in needed)
      remotes::install_version(pkg, version = versions[[pkg]], upgrade = "never",
                               repos = "https://cloud.r-project.org")
  }
  invisible(NULL)
}
