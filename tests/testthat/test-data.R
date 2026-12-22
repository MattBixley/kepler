# Automated checks on the published tables. These also run on GitHub.
read_table <- function(f) read_csv(file.path("../../data", f), show_col_types = FALSE, guess_max = 20000)
results <- read_table("results.csv")
people <- read_table("people.csv")
editions <- read_table("editions.csv")
registry <- read_table("person_registry.csv")

test_that("ids are unique and every result has a runner", {
  expect_equal(anyDuplicated(people$person_id), 0)
  expect_equal(anyDuplicated(registry$identity_key), 0)
  expect_setequal(unique(results$person_id), people$person_id)
  expect_setequal(unique(results$season), editions$season)
})

test_that("nobody has two results in one race", {
  expect_equal(nrow(filter(count(results, season, person_id), n > 1)), 0)
})

test_that("times and ages are plausible", {
  times <- na.omit(results$time_s)
  expect_true(all(times > 4 * 3600 & times < 14 * 3600))
  expect_true(all(between(na.omit(results$age), 12, 90)))
  expect_true(all(is.na(results$time_s[results$status != "finished"])))
})

test_that("each race has a full field and a winner of each sex", {
  expect_true(all(editions$finishers > 100))
  winners <- results |> filter(position_sex == 1) |> distinct(season, sex) |> filter(!is.na(sex))
  expect_equal(nrow(winners), 2 * nrow(editions))
})

test_that("known winning times are reproduced", {
  best <- function(s, x) min(results$time_s[results$season == s & results$sex == x], na.rm = TRUE)
  expect_equal(best(2013, "M"), 4 * 3600 + 33 * 60 + 37)
  expect_equal(best(2003, "F"), 5 * 3600 + 23 * 60 + 34)
})

test_that("first names are varied enough to be real", {
  # Scrambled sheets show up as a few first names repeated through the field.
  variety <- results |>
    filter(!name_unreliable, status == "finished") |>
    summarise(n = n(), distinct = n_distinct(word(name, 1)) / n(), .by = season) |>
    filter(n > 50)
  expect_true(all(variety$distinct > 0.25))
  expect_equal(unique(results$season[results$name_unreliable]), 1994)
})

test_that("manual merges are applied", {
  manual <- read_table("manual_links.csv") |> filter(action == "merge")
  id_of <- \(k) registry$person_id[match(k, registry$identity_key)]
  expect_false(anyNA(id_of(c(manual$key_a, manual$key_b))))
  expect_equal(id_of(manual$key_a), id_of(manual$key_b))
})

test_that("age is race year minus birth year, including the postponed 2021 race", {
  known <- filter(results, !is.na(yob))
  expect_equal(known$age, known$season - known$yob)
})
