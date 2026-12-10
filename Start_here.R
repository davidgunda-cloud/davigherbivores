# =============================================================================
#  DaviGherbivores Analysis
#  Open this file in RStudio and click "Source" (top right of this window).
#  The first time, missing packages are installed (needs internet, a few minutes).
#  The analysis app then opens in your browser.
# =============================================================================

needed <- c("shiny", "ggplot2", "dplyr", "tidyr", "readr", "readxl", "lme4", "brglm2", "ggrepel", "officer", "terra", "maps", "patchwork")
missing <- needed[!vapply(needed, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) {
  message("Installing packages: ", paste(missing, collapse = ", "))
  install.packages(missing, repos = "https://cloud.r-project.org")
}

app_dir <- tryCatch(dirname(normalizePath(sys.frame(1)$ofile)), error = function(e) NULL)
if (is.null(app_dir) && requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()) {
  app_dir <- dirname(rstudioapi::getSourceEditorContext()$path)
}
if (is.null(app_dir) || !file.exists(file.path(app_dir, "app.R"))) app_dir <- getwd()
if (!file.exists(file.path(app_dir, "app.R"))) {
  stop("Can't find app.R. In RStudio use Session > Set Working Directory > To Source File Location, then Source again.")
}

shiny::runApp(app_dir, launch.browser = TRUE)
