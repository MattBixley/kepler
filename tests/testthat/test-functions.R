key <- function(id, name, seasons, yob = integer(), city = character(), sex = "M") {
  tibble(identity_key = id, name = name, names_norm = list(normalise_name(name)), sex = sex,
    yob = list(yob), seasons = list(seasons), cities = list(city))
}
runner <- function(name, time_s, id = seq_along(name)) {
  tibble(row_id = id, name_norm = normalise_name(name), time_s = time_s, status = "finished")
}

test_that("names are normalised", {
  expect_equal(normalise_name("  Seán  O'Brien-Smith "), "sean obrien smith")
  expect_equal(normalise_name("Neil (Sub) Sutherland"), "neil sutherland")
  expect_true(first_names_compatible("mike", "michael"))
  expect_true(first_names_compatible("m", "michael"))
  expect_false(first_names_compatible("mark", "michael"))
})

test_that("times and seasons are parsed", {
  expect_equal(parse_time(c("4:42:37 h", "04:42:37", "0.5", "DNF", NA)), c(16957, 16957, 43200, NA, NA))
  expect_equal(season_from_date(as.Date(c("2022-01-15", "2022-12-02"))), c(2021, 2022))
})

test_that("sources match on name and time, and survive swapped relatives", {
  m <- match_sources(runner(c("Ann Brown", "Bob Brown", "Michael Day"), c(100, 500, 900)),
    runner(c("Bob Brown", "Ann Brown", "Mike Day"), c(100, 500, 900)))
  expect_equal(arrange(m, duv_row)$off_row, c(2, 1, 3))
})

test_that("same name merges only without conflicting evidence", {
  merged <- link_exact_names(bind_rows(key("a", "Jo Day", 2001), key("b", "Jo Day", 2004)))
  expect_equal(merged$group[["a"]], merged$group[["b"]])
  # Different year of birth, then the same edition.
  for (other in list(key("b", "Jo Day", 2004, 1990), key("b", "Jo Day", 2001, 1970))) {
    res <- link_exact_names(bind_rows(key("a", "Jo Day", 2001, 1970), other))
    expect_false(res$group[["a"]] == res$group[["b"]])
    expect_equal(res$links$decision, "review")
  }
  far <- link_exact_names(bind_rows(key("a", "Jo Day", 1990), key("b", "Jo Day", 2015)))
  expect_equal(far$links$decision, "review")
  blocked <- link_exact_names(bind_rows(key("a", "Jo Day", 2001), key("b", "Jo Day", 2004)), blocked = "a|b")
  expect_false(blocked$group[["a"]] == blocked$group[["b"]])
})

test_that("short forms are suggested, never merged", {
  k <- bind_rows(key("a", "Mike Day", 2001), key("b", "Michael Day", 2004), key("c", "Mark Day", 2006))
  s <- suggest_similar_names(k, link_exact_names(k)$group)
  expect_equal(nrow(s), 1)
  expect_setequal(c(s$key_a, s$key_b), c("a", "b"))
})

test_that("person ids stay stable between builds", {
  reg <- tibble(identity_key = c("a", "b"), person_id = c("KC00001", "KC00002"))
  ids <- assign_person_ids(c(a = "a", b = "b", c = "b", d = "d"), reg)
  expect_equal(ids$person_id, c("KC00001", "KC00002", "KC00002", "KC00003"))
})

test_that("a wrong first name does not count as a spelling variant", {
  expect_equal(
    names_compatible(c("peter osullivan", "elizabeth keen", "bryan roper"), c("celia osullivan", "liz keen", "mcilraith roper")),
    c(FALSE, TRUE, FALSE)
  )
  m <- match_sources(runner("Clark Poilitt", 31635), runner("Tony Pollitt", 31635))
  expect_equal(m$source_match, "near_time_similar_surname")
  expect_equal(nrow(match_sources(runner("Charles Cooper", 28266), runner("Murray Coates", 28266))), 0)
})

test_that("surname-only rows merge only when the match is one-to-one with a similar time", {
  rec <- tribble(
    ~identity_key, ~season, ~name_unreliable, ~sex, ~time_s, ~last_name, ~city,
    "name:1994_day|M", 1994, TRUE, "M", 30000, "Day", "Gore",
    "a", 1995, FALSE, "M", 31000, "Day", "Gore",
    "name:1994_fox|M", 1994, TRUE, "M", 30000, "Fox", "Gore",
    "b", 1995, FALSE, "M", 30000, "Fox", "Gore",
    "c", 1996, FALSE, "M", 30000, "Fox", "Gore",
    "name:1994_hill|M", 1994, TRUE, "M", 20000, "Hill", "Gore",
    "d", 1995, FALSE, "M", 40000, "Hill", "Gore"
  )
  group <- set_names(rec$identity_key)
  links <- link_by_surname_and_town(rec, group)
  expect_equal(links$key_b[links$decision == "merged"], "a")
  expect_equal(sum(links$decision == "review"), 3)
  expect_equal(nrow(link_by_surname_and_town(rec[1:2, ], group, blocked = pair_key("a", "name:1994_day|M"))), 0)
})

test_that("a runner keeps their id when a surname-only result joins them", {
  reg <- tibble(identity_key = c("name:1994_day|M", "a"), person_id = c("KC00001", "KC00002"))
  ids <- assign_person_ids(c("name:1994_day|M" = "a", a = "a"), reg)
  expect_equal(ids$person_id, c("KC00002", "KC00002"))
})
