# Combine the raw sources into the tidy tables in data/.
#
# Usage: Rscript scripts/03_build_data.R
# Needs the raw files from scripts 01 and 02.

suppressPackageStartupMessages({
  library(tidyverse)
  library(rvest)
  library(readxl)
})
walk(c("R/names.R", "R/parse.R", "R/identity.R"), source)

# Years when the race used a different course, so times are not comparable.
# Source: the race's own list of champions ("Adjusted Course Run this event"),
# except 1997. Matt Bixley supplied the routes: 1997 went to Iris Burn and back. That
# fits the race's records, which leave out the faster 1997 women's time.
adjusted_seasons <- c(1997, 2004, 2019, 2020, 2026)
alternate_route <- "Luxmore and back, then Moturau and back"
# Conditions that make a year slower than others on the same course.
conditions <- c("2019" = "Course flooded")
course_notes <- c(
  "1997" = "Iris Burn and back", "2004" = alternate_route, "2019" = alternate_route,
  "2020" = alternate_route, "2026" = alternate_route
)

# First names in the race's 1994 sheet are wrong: about 5% are distinct (other
# years about 50%) and women have men's names. No second source covers 1994, so
# the first name is treated as unknown unless data/name_corrections.csv has it.
bad_first_name_seasons <- 1994

# ---- Read sources ----
duv_index <- read_duv_index("data-raw/duv/index.html")
duv <- list.files("data-raw/duv", "^event_\\d+\\.html$", full.names = TRUE) |>
  map(read_duv_event) |>
  list_rbind() |>
  left_join(select(duv_index, duv_event_id, season), by = "duv_event_id") |>
  mutate(row_id = row_number(), name_norm = normalise_name(str_c(coalesce(first_name, ""), " ", last_name)))

official <- list.files("data-raw/official", "^official_.*\\.xlsx$", full.names = TRUE) |>
  map(read_official) |>
  list_rbind() |>
  mutate(name_as_recorded = str_squish(str_c(coalesce(first_name, ""), " ", coalesce(last_name, "")))) |>
  left_join(
    read_csv("data/name_corrections.csv", col_types = "dcdcc") |> select(season, last_name, time_s, corrected = first_name),
    by = c("season", "last_name", "time_s")
  ) |>
  mutate(
    name_unreliable = season %in% bad_first_name_seasons & is.na(corrected),
    first_name = case_when(!is.na(corrected) ~ corrected, name_unreliable ~ NA, .default = first_name)
  ) |>
  mutate(
    row_id = row_number(),
    name_norm = normalise_name(str_c(coalesce(first_name, ""), " ", coalesce(last_name, "")))
  )

# ---- Match the two sources within each edition ----
source_pairs <- sort(union(duv$season, official$season)) |>
  map(\(s) match_sources(filter(duv, season == s), filter(official, season == s))) |>
  list_rbind()

records <- full_join(
  duv |> left_join(select(source_pairs, duv_row, off_row, source_match), by = c(row_id = "duv_row")) |>
    select(duv_runner_id, season, row_id, off_row, source_match, first_name, last_name, name_norm, sex,
      time_s, position, yob, country, club),
  official |> select(row_id, season, first_name, last_name, name_norm, sex, time_s, status, position, city, bib, time_suspect,
    name_as_recorded, name_unreliable),
  by = c(off_row = "row_id"), suffix = c("_duv", "_off")
) |>
  transmute(
    season = coalesce(season_duv, season_off),
    source = case_when(is.na(off_row) ~ "duv", is.na(row_id) ~ "official", .default = "both"),
    source_match,
    first_name = coalesce(first_name_duv, first_name_off),
    last_name = coalesce(last_name_duv, last_name_off),
    name = str_squish(str_c(coalesce(first_name, ""), " ", coalesce(last_name, ""))),
    name_official = name_as_recorded,
    name_unreliable = coalesce(name_unreliable, FALSE),
    # The race's 1990 sheet has many wrong first names, so its spelling only
    # counts as a variant when it could be the same person's name.
    name_conflict = !is.na(row_id) & !is.na(off_row) & !names_compatible(name_norm_duv, name_norm_off),
    name_variants_norm = map2(name_norm_duv, if_else(name_conflict, NA, name_norm_off), \(a, b) unique(na.omit(c(a, b)))),
    sex_conflict = coalesce(sex_duv != sex_off, FALSE),
    sex = coalesce(sex_duv, sex_off),
    status = if_else(is.na(row_id), status, "finished"),
    time_conflict = coalesce(abs(time_s_duv - time_s_off) > time_tolerance_s, FALSE) | coalesce(time_suspect, FALSE) |
      (!is.na(row_id) & coalesce(status != "finished", FALSE)),
    time_s = coalesce(time_s_duv, time_s_off),
    # A birth year that makes the runner a small child is a source error.
    yob = if_else(season - yob < 12, NA, yob),
    country, club, city, bib, duv_runner_id
  ) |>
  # Entrants who did not start are not recorded.
  filter(status != "DNS")

# ---- Identity ----
records <- records |>
  arrange(season, time_s, name) |>
  # Surname-only rows get a key without spaces, which keeps them out of name matching.
  mutate(
    name_key = map_chr(name_variants_norm, 1),
    name_key = if_else(name_unreliable, str_c(season, "_", str_replace_all(name_key, " ", "_")), name_key),
    name_variants_norm = if_else(name_unreliable, as.list(name_key), name_variants_norm)
  ) |>
  mutate(nth = row_number(), .by = c(season, sex, name_key)) |>
  mutate(identity_key = if_else(
    is.na(duv_runner_id),
    str_c("name:", name_key, "|", sex, if_else(nth > 1, str_c("|", nth), "")),
    str_c("duv:", duv_runner_id)
  ))

# Birth years found by hand replace whatever the source has. `source` is "supplied"
# (confirmed) or "athletics_nz" (matched on name, not confirmed).
birth_years <- read_csv("data/birth_years.csv", col_types = "ccilcc")
unknown <- setdiff(birth_years$identity_key, records$identity_key)
if (length(unknown)) stop("Unknown keys in data/birth_years.csv: ", str_flatten_comma(unknown))
records <- records |>
  left_join(select(birth_years, identity_key, yob_manual = yob, estimated, yob_origin = source), by = "identity_key") |>
  mutate(yob = coalesce(yob_manual, yob))

# Names to show for runners who changed name. `name_official` keeps the original.
display_names <- read_csv("data/display_names.csv", col_types = "ccc")
unknown <- setdiff(display_names$identity_key, records$identity_key)
if (length(unknown)) stop("Unknown keys in data/display_names.csv: ", str_flatten_comma(unknown))

manual <- read_csv("data/manual_links.csv", col_types = "cccc")
splits <- manual |> filter(action == "split") |> mutate(p = pair_key(key_a, key_b)) |> pull(p)
keys <- summarise_keys(records)
unknown <- setdiff(c(manual$key_a, manual$key_b), keys$identity_key)
if (length(unknown)) stop("Unknown keys in data/manual_links.csv: ", str_flatten_comma(unknown))

exact <- link_exact_names(keys, blocked = splits)
group <- apply_manual_merges(exact$group, manual)
unnamed <- link_by_surname_and_town(records, group, blocked = splits)
unnamed_merges <- filter(unnamed, decision == "merged")
group <- join_groups(group, unnamed_merges$key_b, unnamed_merges$key_a)
split_rows <- filter(manual, action == "split")
similar <- link_similar_names(records, group, split_rows$key_a, split_rows$key_b)
similar_merges <- filter(similar, decision == "merged")
group <- join_groups(group, similar_merges$key_a, similar_merges$key_b)

registry_file <- "data/person_registry.csv"
registry <- if (file.exists(registry_file)) read_csv(registry_file, col_types = "cc") else
  tibble(identity_key = character(), person_id = character())
ids <- assign_person_ids(group, registry)

links <- bind_rows(exact$links, similar, unnamed) |>
  mutate(pair = pair_key(key_a, key_b)) |>
  filter(!pair %in% splits) |>
  distinct(pair, .keep_all = TRUE) |>
  select(-pair)
describe <- keys |>
  left_join(ids, by = "identity_key") |>
  transmute(identity_key, person = person_id, name, yob = map_chr(yob, str_flatten, "/"),
    seasons = map_chr(seasons, str_flatten, " "), town = map_chr(cities, str_flatten, "/"))
links <- links |>
  left_join(rename_with(describe, \(x) str_c(x, "_a")), by = c(key_a = "identity_key_a")) |>
  left_join(rename_with(describe, \(x) str_c(x, "_b")), by = c(key_b = "identity_key_b")) |>
  filter(decision == "merged" | person_a != person_b) |>
  relocate(decision, reason, person_a, name_a, yob_a, seasons_a, town_a, person_b, name_b, yob_b, seasons_b, town_b) |>
  arrange(decision, desc(coalesce(same_yob, FALSE)), desc(coalesce(same_town, FALSE)), name_a)

# ---- Tidy tables ----
merged_ids <- links |> filter(decision == "merged") |> pull(person_a)
unnamed_ids <- records |> summarise(all_unnamed = all(name_unreliable), .by = identity_key) |> filter(all_unnamed) |>
  inner_join(ids, by = "identity_key") |> filter(!person_id %in% ids$person_id[duplicated(ids$person_id)]) |> pull(person_id)
manual_ids <- ids |> filter(identity_key %in% manual$key_a[manual$action == "merge"]) |> pull(person_id)
review_ids <- links |> filter(decision == "review") |> select(person_a, person_b) |> unlist() |> unique()

records <- records |>
  left_join(ids, by = "identity_key") |>
  left_join(select(display_names, identity_key, display_name = name), by = "identity_key") |>
  # A linked surname-only row takes the runner's name from their other results.
  arrange(season) |>
  mutate(
    name = if_else(name_unreliable & any(!name_unreliable), last(name[!name_unreliable]), name),
    name = coalesce(first(display_name, na_rm = TRUE), name),
    person_yob = coalesce(
      first(yob_manual, na_rm = TRUE), suppressWarnings(as.integer(names(which.max(table(yob))))[1])
    ),
    yob_source = case_when(
      is.na(person_yob) ~ NA, any(estimated, na.rm = TRUE) ~ "estimated", any(!is.na(yob_manual)) ~ first(yob_origin, na_rm = TRUE),
      .default = "duv"
    ),
    .by = person_id
  )

editions <- full_join(
  duv_index,
  official |> summarise(date_official = first(date_official), .by = season),
  by = "season"
) |>
  left_join(count(records, season, status) |> pivot_wider(names_from = status, values_from = n, values_fill = 0), by = "season") |>
  arrange(season) |>
  transmute(
    season, edition = season - 1987, race_date = coalesce(date_official, date_duv),
    date_conflict = coalesce(date_official != date_duv, FALSE),
    course = if_else(season %in% adjusted_seasons, "adjusted", "standard"),
    course_note = unname(course_notes[as.character(season)]),
    # DUV lists the alternate course as 54 or 60 km; Matt Bixley puts it at about
    # 58 km. The length of the 1997 course is not known.
    distance_km = case_when(course == "standard" ~ 60, course_note == alternate_route ~ 58),
    conditions = unname(conditions[as.character(season)]),
    starters = finished + DNF, finishers = finished, dnf = DNF, duv_event_id
  )

results <- records |>
  left_join(select(editions, season, race_date, course), by = "season") |>
  arrange(season, factor(status, c("finished", "DNF")), time_s, name) |>
  mutate(position = if_else(status == "finished" & !is.na(time_s), min_rank(time_s), NA), .by = c(season, status)) |>
  mutate(position_sex = if_else(status == "finished" & !is.na(time_s), min_rank(time_s), NA), .by = c(season, status, sex)) |>
  transmute(
    season, person_id, name, sex, status, position, position_sex, time_s, course,
    yob = person_yob, yob_source,
    # Only the year of birth is known. Races are in early December, so this is
    # right unless the birthday falls later that month. Using the season, not the
    # race date, also suits the 2021 race, which was run in January 2022.
    age = season - yob,
    city, country, club, bib, source, source_match, name_official = na_if(name_official, ""),
    time_conflict,
    # A corrected 1994 first name means the recorded one was wrong, so it is not a variant.
    name_conflict = name_conflict | (season %in% bad_first_name_seasons & !name_unreliable & !is.na(name_official) &
      !names_compatible(normalise_name(name), normalise_name(name_official))),
    name_unreliable, sex_conflict, identity_key
  )

people <- results |>
  arrange(desc(season)) |>
  summarise(
    name = first(name), sex = first(na.omit(sex)), yob = first(yob), yob_source = first(yob_source),
    name_variants = str_flatten(unique(na.omit(c(name, name_official[!name_conflict & !name_unreliable]))), "; "),
    # Starts include DNF. A finish needs a finish time.
    starts = sum(status %in% c("finished", "DNF")),
    finishes = sum(status == "finished" & !is.na(time_s)),
    first_season = if (finishes > 0) min(season[!is.na(time_s)]) else NA,
    last_season = if (finishes > 0) max(season[!is.na(time_s)]) else NA,
    best_time_s = if (any(course == "standard" & !is.na(time_s))) min(time_s[course == "standard"], na.rm = TRUE) else NA,
    best_position = if (any(!is.na(position))) min(position, na.rm = TRUE) else NA,
    .by = person_id
  ) |>
  mutate(id_status = case_when(
    person_id %in% unnamed_ids ~ "surname_only",
    person_id %in% review_ids ~ "needs_review",
    person_id %in% manual_ids ~ "manual_merge",
    person_id %in% merged_ids ~ "auto_merged",
    .default = "ok"
  )) |>
  arrange(person_id)

write_csv(editions, "data/editions.csv", na = "")
write_csv(results, "data/results.csv", na = "")
write_csv(people, "data/people.csv", na = "")
write_csv(filter(links, decision == "merged") |> select(-decision), "data/identity_merged.csv", na = "")
write_csv(filter(links, decision == "review") |> select(-decision), "data/identity_review.csv", na = "")
write_csv(bind_rows(ids, anti_join(registry, ids, by = "identity_key")) |> arrange(person_id, identity_key), registry_file)

message(nrow(results), " results, ", nrow(people), " people, ", nrow(editions), " editions")
