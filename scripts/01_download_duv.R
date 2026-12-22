# Download every Kepler Challenge edition from the DUV ultramarathon database.
#
# Usage: Rscript scripts/01_download_duv.R [--refresh]
#
# Raw HTML is cached in data-raw/duv/ (git-ignored) and is only fetched once,
# unless --refresh is given. DUV's robots.txt asks for 20 seconds between
# requests, so a full download takes about 12 minutes.

suppressPackageStartupMessages(library(rvest))

base_url <- "https://statistik.d-u-v.org/"
crawl_delay <- 21
raw_dir <- file.path("data-raw", "duv")
refresh <- "--refresh" %in% commandArgs(trailingOnly = TRUE)
dir.create(raw_dir, recursive = TRUE, showWarnings = FALSE)

fetch_page <- function(path, dest) {
  if (file.exists(dest) && !refresh) return(invisible(dest))
  tmp <- paste0(dest, ".part")
  status <- download.file(paste0(base_url, path), tmp, quiet = TRUE, mode = "wb")
  if (status != 0) stop("Download failed: ", path)
  file.rename(tmp, dest)
  message(format(Sys.time(), "%H:%M:%S"), " fetched ", path)
  Sys.sleep(crawl_delay)
  invisible(dest)
}

# Any edition's detail page lists all the other editions.
index_file <- fetch_page(
  "eventdetail.php?event=119803&language=EN",
  file.path(raw_dir, "index.html")
)

event_ids <- read_html(index_file, encoding = "UTF-8") |>
  html_elements("#EvtRslt a[href^='getresultevent.php']") |>
  html_attr("href") |>
  sub(pattern = ".*event=([0-9]+).*", replacement = "\\1") |>
  unique()

message(length(event_ids), " editions listed")
for (id in event_ids) {
  fetch_page(
    paste0("getresultevent.php?event=", id, "&language=EN"),
    file.path(raw_dir, paste0("event_", id, ".html"))
  )
}
message("Done")
