# Readers that turn each raw source into one tidy row per runner per edition.

# The race is held in early December. The 2021 race was postponed to January
# 2022, so January and February dates belong to the previous season.
season_from_date <- function(date) if_else(month(date) <= 2, year(date) - 1, year(date))

#' "4:42:37 h", "04:42:37" or an Excel day fraction -> seconds.
parse_time <- function(x) {
  x <- str_squish(x)
  hms <- str_match(x, "(\\d+):(\\d{2}):(\\d{2})")
  from_text <- as.numeric(hms[, 2]) * 3600 + as.numeric(hms[, 3]) * 60 + as.numeric(hms[, 4])
  is_fraction <- str_detect(x, "^[0-9.]+(E-?[0-9]+)?$") & !is.na(x)
  out <- from_text
  out[is_fraction] <- round(as.numeric(x[is_fraction]) * 86400)
  out
}

cell_text <- function(x) x |> html_text() |> str_replace_all("\u00a0", " ") |> str_squish() |> na_if("")

read_duv_index <- function(path) {
  rows <- read_html(path, encoding = "UTF-8") |> html_elements("tbody#EvtRslt tr")
  links <- html_element(rows, "a[href^='getresultevent.php']")
  keep <- !is.na(html_attr(links, "href"))
  rows <- rows[keep]
  links <- links[keep]
  tibble(
    duv_event_id = str_extract(html_attr(links, "href"), "\\d+$"),
    date_duv = dmy(str_extract(html_text(rows), "\\d{2}\\.\\d{2}\\.\\d{4}")),
    distance_km_duv = parse_number(html_text(links)),
    duv_partial = str_detect(html_text(links), "Partial")
  ) |>
    mutate(season = season_from_date(date_duv))
}

read_duv_event <- function(path) {
  html <- read_html(path, encoding = "UTF-8")
  rows <- html_elements(html, "#Resultlist tbody tr")
  # Column positions are looked up from the header so extra columns do not matter.
  header <- html_elements(html, "#Resultlist thead th") |> cell_text()
  col <- function(pattern) {
    i <- which(str_detect(header, pattern))[1]
    if (is.na(i)) stop("Column not found: ", pattern, " in ", path)
    rows |> html_element(str_glue("td:nth-child({i})")) |> cell_text()
  }
  tibble(
    duv_event_id = str_extract(basename(path), "\\d+"),
    duv_runner_id = rows |>
      html_element("a[href^='getresultperson.php']") |>
      html_attr("href") |>
      str_extract("\\d+$"),
    # Original-script names appear in brackets; keep the Latin spelling only.
    name_raw = str_squish(str_remove_all(col("Surname, first name"), "\\([^)]*[^\\x00-\\u024F)][^)]*\\)")),
    time_raw = col("^Performance"),
    position = as.integer(col("^Rank$")),
    country = col("^Nat"),
    club = col("^Club"),
    yob = as.integer(str_extract(col("^YOB"), "\\d{4}")),
    sex = recode_values(col("^M/F$"), "M" ~ "M", "W" ~ "F", "F" ~ "F")
  ) |>
    mutate(
      last_name = str_squish(str_remove(name_raw, ",.*$")),
      first_name = if_else(str_detect(name_raw, ","), str_squish(str_remove(name_raw, "^[^,]*,")), NA),
      time_s = parse_time(time_raw)
    )
}

#' Some early entries are typed in capitals or lower case; leave mixed case alone.
tidy_case <- function(x) {
  plain <- !is.na(x) & (x == str_to_upper(x) | x == str_to_lower(x)) & str_length(x) > 2
  if_else(plain, str_to_title(x), x)
}

read_official <- function(path) {
  raw <- suppressMessages(read_excel(path, "Import", col_types = "text", .name_repair = "minimal"))
  raw <- raw[, names(raw) != ""]
  names(raw) <- str_remove(names(raw), "\\*$")
  if (!"BibNo" %in% names(raw)) raw$BibNo <- NA_character_
  names(raw)[names(raw) %in% c("Result Overall", "Overall")] <- "overall"
  raw |>
    mutate(source_row = row_number() + 1L) |>
    filter(!is.na(Date), !(is.na(FirstName) & is.na(LastName))) |>
    transmute(
      source_file = str_remove(basename(path), "\\.xlsx$"),
      source_row,
      date_official = as.Date(as.numeric(Date), origin = "1899-12-30"),
      season = season_from_date(date_official),
      first_name = tidy_case(str_squish(FirstName)),
      last_name = tidy_case(str_squish(LastName)),
      sex = str_to_upper(str_sub(Gender, 1, 1)),
      city = tidy_case(str_squish(City)),
      bib = str_remove(BibNo, "\\.0$"),
      time_raw = Time,
      time_s = parse_time(Time),
      status = case_when(
        str_detect(Time, "Pre-race") | overall %in% "DNS" | Time %in% "DNS" ~ "DNS",
        str_detect(Time, "Withdrawn") | overall %in% "DNF" | Time %in% "DNF" ~ "DNF",
        !is.na(time_s) ~ "finished"
      ),
      position = suppressWarnings(as.integer(as.numeric(overall)))
    ) |>
    # Nobody is out for more than a day; treat longer times as typing errors.
    mutate(time_suspect = !is.na(time_s) & time_s > 14 * 3600, time_s = if_else(time_suspect, NA, time_s))
}
