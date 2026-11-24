
required <- c(
  "shiny",
  "shinydashboard",
  "dplyr",
  "ggplot2",
  "plotly",
  "leaflet",
  "sf",
  "DT",
  "scales",
  "ggtext",
  "stringr",
  "glue",
  "patchwork"
)

missing <- required[!required %in% installed.packages()[, "Package"]]

if (length(missing) > 0) {
  install.packages(missing, dependencies = TRUE)
} else {
  message("All required packages already installed — launching app...")
}

shiny::runApp("oak-fsi-app")