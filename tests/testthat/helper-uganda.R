# Uganda census tabulations and reference estimates (November 2026, for the
# December demo). They are not
# public, so they are not in the repository: to run these tests, set
# ODAP_UGANDA_DATA to the folder holding the unzipped CEBCS_2024_census/,
# CEBCS_IPUMS/, orphanhood/ and MLT/ folders, and intercensal/ with the
# intercensal file (UGA_IPUMS_Intercensal.csv, December 2026).
uganda_path <- function(...) {
  root <- Sys.getenv("ODAP_UGANDA_DATA")
  path <- file.path(root, ...)
  testthat::skip_if_not(nzchar(root) && file.exists(path),
                        "Uganda data not available (set ODAP_UGANDA_DATA)")
  path
}
