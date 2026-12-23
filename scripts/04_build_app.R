# Export the Shiny app as a static, in-browser app into _site/app/.
# Quarto runs this after rendering the site (see _quarto.yml).

tables <- c("results", "people", "editions")
staging <- file.path(tempdir(), "kepler-app")
dir.create(staging, showWarnings = FALSE)
file.copy("app/app.R", staging, overwrite = TRUE)
for (t in tables) {
  data <- readr::read_csv(file.path("data", paste0(t, ".csv")), show_col_types = FALSE, guess_max = 20000)
  # Drop the reader's extra attributes so the app does not need readr.
  attr(data, "spec") <- NULL
  attr(data, "problems") <- NULL
  class(data) <- "data.frame"
  saveRDS(data, file.path(staging, paste0(t, ".rds")))
}
source("R/palette.R")
saveRDS(takahe, file.path(staging, "palette.rds"))
shinylive::export(staging, "_site/app", quiet = TRUE)
