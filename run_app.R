#--- run_app.R ---------------------------------------------------------------
#--- Convenience launcher. Open this file in RStudio and click "Source",
#--- or run:  Rscript run_app.R

pkgs <- c("shiny", "bslib", "ggplot2", "scales", "jsonlite")
miss <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(miss)) install.packages(miss)

app_dir <- tryCatch(dirname(normalizePath(sys.frame(1)$ofile)), error = function(e) getwd())
shiny::runApp(app_dir, launch.browser = TRUE)
