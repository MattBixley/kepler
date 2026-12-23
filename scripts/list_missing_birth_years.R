# List every runner without a birth year in missing_birth_years.md.
#
# Usage: Rscript scripts/list_missing_birth_years.R   (after 03_build_data.R)

suppressPackageStartupMessages(library(tidyverse))

read_table <- \(f) read_csv(file.path("data", f), show_col_types = FALSE, guess_max = 20000)
format_time <- \(s) sprintf("%d:%02d:%02d", as.integer(s) %/% 3600L, (as.integer(s) %% 3600L) %/% 60L, as.integer(s) %% 60L)

people <- read_table("people.csv") |> filter(is.na(yob))

details <- read_table("results.csv") |>
  semi_join(people, by = "person_id") |>
  arrange(season) |>
  summarise(
    years = str_flatten(unique(season), ", "),
    town = coalesce(last(city, na_rm = TRUE), ""),
    other_time_s = if (any(!is.na(time_s))) min(time_s, na.rm = TRUE) else NA,
    .by = person_id
  )

rows <- people |>
  left_join(details, by = "person_id") |>
  mutate(
    best = case_when(
      !is.na(best_time_s) ~ format_time(best_time_s),
      !is.na(other_time_s) ~ str_c(format_time(other_time_s), "*"),
      .default = ""
    ),
    section = case_when(
      id_status == "surname_only" ~ "First name unknown (1994)",
      finishes == 0 ~ "No finish recorded",
      sex == "F" ~ "Women",
      sex == "M" ~ "Men",
      .default = "Sex not recorded"
    )
  ) |>
  arrange(is.na(best_time_s), coalesce(best_time_s, other_time_s), name)

sections <- intersect(c("Women", "Men", "Sex not recorded", "No finish recorded", "First name unknown (1994)"), rows$section)
make_section <- function(s) {
  d <- filter(rows, section == s)
  c(
    str_glue("## {s} ({format(nrow(d), big.mark = ',')})"), "",
    "| Runner ID | Name | Sex | Best time | Finishes | Years entered | Town |", "|---|---|---|---|---:|---|---|",
    str_glue_data(d, "| {person_id} | {name} | {coalesce(sex, '')} | {best} | {finishes} | {years} | {town} |"), ""
  )
}

write_lines(c(
  "# Runners with no birth year", "",
  str_glue("{format(nrow(rows), big.mark = ',')} runners have no known or estimated birth year, so their age is unknown."), "",
  "Each list runs from fastest to slowest. Times are on the standard course; `*` marks runners whose only times are on an adjusted course. Those come last.", "",
  "To add a birth year, see \"Add a birth year\" in the README.", "",
  unlist(map(sections, make_section))
), "missing_birth_years.md")
