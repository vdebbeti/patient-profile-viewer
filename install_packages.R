# Run this once to install all required packages

pkgs <- c(
  "shiny", "bslib", "dplyr", "tidyr", "ggplot2",
  "plotly", "haven", "readxl", "lubridate",
  "DT", "shinyWidgets", "stringr", "scales", "htmlwidgets"
)

to_install <- pkgs[!pkgs %in% rownames(installed.packages())]

if (length(to_install) > 0) {
  message("Installing: ", paste(to_install, collapse = ", "))
  install.packages(to_install, repos = "https://cloud.r-project.org")
} else {
  message("All packages already installed.")
}

message("Done. Run: shiny::runApp('app.R')")
