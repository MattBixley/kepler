# Download the official results spreadsheets that the race publishes at
# https://keplerchallenge.co.nz/kepler-challenge-results/
# They cover 1988-2021 and include DNFs, bib numbers and home towns.
#
# Usage: Rscript scripts/02_download_official.R

sheets <- c(
  official_1988_2007 = "1MmgJf6c5QMABQZuFl30s_HJCcx6BmEr6",
  official_2008_2021 = "1eaIunX2k72QeEa8NVluS52wRJXnwZFn6",
  champions = "1tyl2TnDpsl4Pocl1bbHEA9F-VBdtt3rMRJgZSzz8-QQ"
)

raw_dir <- file.path("data-raw", "official")
dir.create(raw_dir, recursive = TRUE, showWarnings = FALSE)

for (nm in names(sheets)) {
  url <- paste0("https://docs.google.com/spreadsheets/d/", sheets[[nm]], "/export?format=xlsx")
  download.file(url, file.path(raw_dir, paste0(nm, ".xlsx")), mode = "wb", quiet = TRUE)
}
