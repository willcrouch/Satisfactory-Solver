# api/run_local.R
# Serves the page and the R API on this PC only:
#   Rscript api/run_local.R      then open http://127.0.0.1:8000
# The page solves in the browser and does not call the API.
script <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
if (length(script) == 1) setwd(dirname(dirname(normalizePath(script))))  # by hand: from the repo folder

library(plumber)
pr("api/plumber.R") |>
  pr_static("/", normalizePath("docs")) |>
  pr_run(host = "127.0.0.1", port = as.integer(Sys.getenv("PORT", "8000")), docs = FALSE)
