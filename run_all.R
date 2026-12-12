# Run from the project root
required <- c("readr", "readxl", "dplyr", "tidyr", "countrycode", "survival", "ggplot2", "knitr")
missing <- required[!vapply(required, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) stop("Install these R packages first: ", paste(missing, collapse = ", "))
source("replication.R")
source("simulation.R")
source("audit_identity.R")
if (nzchar(Sys.which("quarto"))) {
  status <- system2("quarto", c("render", "report.qmd", "--to", "html"))
  if (status != 0) stop("Analysis finished, but HTML rendering failed.")
} else {
  message("Analysis finished. Install Quarto to render report.qmd.")
}
