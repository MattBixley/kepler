# Runner identity.
#
# 1. match_sources(): within one edition, pair each official row with its DUV row.
# 2. build_people(): group rows across editions into people.
#
# Exact-name matches with no conflicting evidence are merged and flagged.
# Anything weaker is only written to a review list for a person to decide.

time_tolerance_s <- 2
max_merge_gap <- 10      # seasons between results before an exact name needs more evidence
min_age <- 16
max_age <- 90

#' Pair rows of two sources within one edition, one-to-one, strongest rule first.
match_sources <- function(duv, off) {
  empty <- tibble(duv_row = integer(), off_row = integer(), source_match = character())
  if (nrow(duv) == 0 || nrow(off) == 0) return(empty)
  last1 <- last_token(duv$name_norm)
  last2 <- last_token(off$name_norm)
  same_time <- abs(outer(duv$time_s, off$time_s, "-")) <= time_tolerance_s
  same_time[is.na(same_time)] <- FALSE
  same_name <- outer(duv$name_norm, off$name_norm, "==")
  same_last <- outer(last1, last2, "==")
  hit <- which(same_time | same_name | same_last, arr.ind = TRUE)
  pairs <- tibble(i = unname(hit[, 1]), j = unname(hit[, 2]), same_time = same_time[hit], same_last = same_last[hit]) |>
    mutate(
      n1 = duv$name_norm[i], n2 = off$name_norm[j],
      sim = 1 - stringdist::stringdist(n1, n2, method = "jw", p = 0.1),
      same_first = first_token(n1) == first_token(n2),
      swapped = map2_lgl(str_split(n1, " "), str_split(n2, " "), setequal),
      rule = case_when(
        n1 == n2 & same_time ~ "1_exact",
        same_time & (sim >= 0.85 | swapped) ~ "2_same_time_similar_name",
        # Before part names: relatives' times are sometimes swapped in one source.
        n1 == n2 ~ "3_same_name_time_differs",
        same_time & (same_last | same_first) ~ "4_same_time_part_name",
        sim >= 0.94 & off$status[j] %in% "finished" ~ "5_similar_name_time_differs"
      )
    ) |>
    filter(!is.na(rule)) |>
    arrange(rule, desc(sim))
  used_i <- used_j <- integer()
  take_best <- function(p) {
    keep <- logical(nrow(p))
    for (k in seq_len(nrow(p))) {
      if (p$i[k] %in% used_i || p$j[k] %in% used_j) next
      keep[k] <- TRUE
      used_i <<- c(used_i, p$i[k])
      used_j <<- c(used_j, p$j[k])
    }
    p[keep, ]
  }
  matched <- take_best(pairs)
  # Leftovers: nearly the same time and a similar surname.
  rest <- expand_grid(i = setdiff(seq_len(nrow(duv)), used_i), j = setdiff(seq_len(nrow(off)), used_j)) |>
    mutate(
      n1 = duv$name_norm[i], n2 = off$name_norm[j], gap = abs(duv$time_s[i] - off$time_s[j]),
      near = gap <= 10 | (gap <= 60 & first_token(n1) == first_token(n2))
    ) |>
    filter(near) |>
    mutate(sim = surname_similarity(n1, n2), rule = "6_near_time_similar_surname") |>
    filter(sim >= 0.8) |>
    arrange(gap, desc(sim))
  bind_rows(matched, take_best(rest)) |>
    transmute(duv_row = duv$row_id[i], off_row = off$row_id[j], source_match = str_sub(rule, 3))
}

#' Can two groups of results belong to one person?
clusters_compatible <- function(a, b) {
  yobs <- c(a$yob, b$yob)
  yobs <- yobs[!is.na(yobs)]
  no_shared_edition <- length(intersect(a$seasons, b$seasons)) == 0
  yob_ok <- length(yobs) == 0 || diff(range(yobs)) <= 1
  ages <- if (length(yobs)) outer(c(a$seasons, b$seasons), yobs, "-") else 30
  no_shared_edition && yob_ok && all(ages >= min_age & ages <= max_age)
}

season_gap <- function(a, b) max(0, min(b) - max(a), min(a) - max(b))

#' Summarise records into one row per identity key.
summarise_keys <- function(records) {
  records |>
    summarise(
      name = first(name[order(-season)]),
      names_norm = list(unique(unlist(name_variants_norm))),
      sex = first(na.omit(sex)),
      yob = list(unique(na.omit(yob))),
      seasons = list(sort(unique(season))),
      cities = list(unique(na.omit(str_to_lower(city)))),
      .by = identity_key
    )
}

merge_two <- function(a, b) {
  list(
    yob = union(a$yob, b$yob), seasons = union(a$seasons, b$seasons),
    cities = union(a$cities, b$cities)
  )
}

#' Exact-name merging. Returns key pairs with a decision and a reason.
link_exact_names <- function(keys, blocked = character()) {
  groups <- keys |>
    unnest_longer(names_norm, values_to = "name_norm") |>
    filter(str_detect(name_norm, " ")) |>
    distinct(name_norm, sex, identity_key) |>
    filter(n() > 1, .by = c(name_norm, sex)) |>
    summarise(members = list(identity_key), .by = c(name_norm, sex))
  info <- keys |> select(yob, seasons, cities) |> pmap(list) |> set_names(keys$identity_key)

  parent <- set_names(keys$identity_key, keys$identity_key)
  find <- function(k) { while (parent[[k]] != k) k <- parent[[k]]; k }
  out <- list()
  note <- function(a, b, decision, reason) {
    out[[length(out) + 1]] <<- tibble(key_a = a, key_b = b, decision = decision, reason = reason)
  }
  for (g in seq_len(nrow(groups))) {
    members <- groups$members[[g]]
    combos <- combn(members, 2, simplify = FALSE)
    conflict <- any(map_lgl(combos, \(p) !clusters_compatible(info[[p[1]]], info[[p[2]]])))
    if (conflict) {
      # At least two different people share this name, so no row is safe to merge.
      walk(combos, \(p) note(p[1], p[2], "review", if (clusters_compatible(info[[p[1]]], info[[p[2]]]))
        "same name, but the name belongs to more than one person" else "same name, conflicting year of birth or edition"))
      next
    }
    members <- members[order(map_dbl(members, \(k) min(info[[k]]$seasons)))]
    for (k in members[-1]) {
      a <- find(members[1]); b <- find(k)
      if (a == b) next
      gap <- season_gap(info[[a]]$seasons, info[[b]]$seasons)
      same_city <- length(intersect(info[[a]]$cities, info[[b]]$cities)) > 0
      same_yob <- length(info[[a]]$yob) > 0 && length(info[[b]]$yob) > 0
      if (pair_key(members[1], k) %in% blocked) next
      if (!clusters_compatible(info[[a]], info[[b]])) {
        note(members[1], k, "review", "same name, conflicts once other merges are applied")
      } else if (gap > max_merge_gap && !same_city && !same_yob) {
        note(members[1], k, "review", str_glue("same name, {gap} seasons apart"))
      } else {
        info[[a]] <- merge_two(info[[a]], info[[b]])
        parent[[b]] <- a
        note(members[1], k, "merged", str_c("same name", if (same_yob) ", same year of birth", if (same_city) ", same town"))
      }
    }
  }
  list(links = list_rbind(out), group = map_chr(set_names(names(parent)), find))
}

#' One row per person: what is known about them for comparing similar names.
#' `speed` is their average log time relative to the median for their race and
#' sex, so different years and courses can be compared.
summarise_groups <- function(records, group) {
  records |>
    filter(!name_unreliable) |>
    mutate(speed = log(time_s) - median(log(time_s), na.rm = TRUE), .by = c(season, sex)) |>
    mutate(group = unname(group[identity_key]), town = str_to_lower(city)) |>
    arrange(season) |>
    summarise(
      key = last(identity_key), name_norm = last(map_chr(name_variants_norm, 1)), sex = first(sex),
      yob = list(unique(na.omit(yob))), seasons = list(unique(season)), cities = list(unique(na.omit(town))),
      speed = mean(speed, na.rm = TRUE), .by = group
    ) |>
    filter(str_detect(name_norm, " ")) |>
    mutate(first = first_token(name_norm), last = last_token(name_norm), rest = str_remove(name_norm, "^\\S+ "))
}

#' Towns home to over 3% of runners. Sharing one of these says little.
find_big_towns <- function(people) {
  tibble(town = unlist(people$cities)) |> count(town) |> filter(n / sum(n) > 0.03) |> pull(town)
}

#' Evidence for and against rows i and j of `people` being one person.
#' `strong` = same birth year or same small town, results within ten years of
#' each other, and no conflict in birth year, edition or speed.
compare_people <- function(people, i, j, big_towns) {
  both <- \(col, f) map2_lgl(people[[col]][i], people[[col]][j], f)
  tibble(
    i, j,
    compatible = map2_lgl(i, j, \(a, b) clusters_compatible(
      list(yob = people$yob[[a]], seasons = people$seasons[[a]]), list(yob = people$yob[[b]], seasons = people$seasons[[b]])
    )),
    same_yob = both("yob", \(a, b) length(intersect(a, b)) > 0),
    same_town = both("cities", \(a, b) length(intersect(a, b)) > 0),
    same_small_town = both("cities", \(a, b) length(setdiff(intersect(a, b), big_towns)) > 0),
    gap = map2_dbl(people$seasons[i], people$seasons[j], season_gap),
    speed_ok = coalesce(abs(people$speed[i] - people$speed[j]) <= 0.2, TRUE),
    strong = compatible & (same_yob | same_small_town) & gap <= max_merge_gap & speed_ok
  )
}

#' One or two letters different, allowing two only in long names.
nearly_same <- function(a, b) {
  shortest <- pmin(str_length(a), str_length(b))
  edits <- stringdist::stringdist(a, b, method = "osa")
  (edits == 1 & shortest >= 4) | (edits == 2 & shortest >= 8)
}

#' Pairs of people whose names are short forms or likely misspellings.
find_similar_names <- function(people) {
  p <- people |> mutate(row = row_number()) |> select(row, sex, first, last, rest, name_norm)
  pairs <- \(by) inner_join(p, p, by = c("sex", by), suffix = c("_a", "_b"), relationship = "many-to-many") |>
    filter(row_a < row_b, name_norm_a != name_norm_b)
  bind_rows(
    pairs("last") |> transmute(i = row_a, j = row_b, reason = case_when(
      first_a == first_b ~ "same first name and surname, extra name in one",
      first_names_compatible(first_a, first_b) ~ "same surname, short form of first name",
      nearly_same(first_a, first_b) ~ "same surname, similar first name"
    )),
    pairs("first") |> transmute(i = row_a, j = row_b, reason = if_else(nearly_same(rest_a, rest_b), "same first name, similar surname", NA))
  ) |>
    filter(!is.na(reason)) |>
    distinct(i, j, .keep_all = TRUE)
}

#' Merge similar names with strong, one-to-one evidence; suggest the rest.
link_similar_names <- function(records, group, blocked_a = character(), blocked_b = character()) {
  people <- summarise_groups(records, group)
  blocked <- pair_key(unname(group[blocked_a]), unname(group[blocked_b]))
  pairs <- find_similar_names(people)
  pairs |>
    left_join(compare_people(people, pairs$i, pairs$j, find_big_towns(people)), by = c("i", "j")) |>
    filter(compatible, !pair_key(people$group[i], people$group[j]) %in% blocked) |>
    mutate(uses_i = map_int(i, \(x) sum((i == x | j == x) & strong)), uses_j = map_int(j, \(x) sum((i == x | j == x) & strong))) |>
    mutate(merge = strong & uses_i == 1 & uses_j == 1) |>
    transmute(
      key_a = people$key[i], key_b = people$key[j], same_yob, same_town,
      decision = if_else(merge, "merged", "review"),
      reason = str_c(reason, if_else(merge & same_yob, ", same year of birth", ""), if_else(merge & same_town, ", same town", ""))
    )
}

#' Link rows with an unreliable first name to a runner with the same surname,
#' sex and town who raced within five years.
#'
#' Merged when the match is one-to-one and the finish times are within 20%.
#' Hiding the first names in 1993 and 1995-1998 showed this picks the right
#' runner 99.7% of the time (925 of 928). With several candidates the closest time
#' was right under 90% of the time, so those are only suggested.
link_by_surname_and_town <- function(records, group, blocked = character()) {
  rows <- records |>
    transmute(identity_key, group = unname(group[identity_key]), season, name_unreliable, sex, time_s,
      surname = normalise_name(last_name), town = str_to_lower(city)) |>
    filter(!is.na(town))
  inner_join(filter(rows, name_unreliable), filter(rows, !name_unreliable),
    by = c("sex", "surname", "town"), suffix = c("_a", "_b"), relationship = "many-to-many") |>
    filter(abs(season_a - season_b) <= 5) |>
    filter(!pair_key(identity_key_a, identity_key_b) %in% blocked) |>
    anti_join(distinct(rows, season_a = season, group_b = group), by = c("season_a", "group_b")) |>
    summarise(
      key_b = first(identity_key_b), log_ratio = abs(mean(log(time_s_a / time_s_b), na.rm = TRUE)),
      .by = c(identity_key_a, group_b)
    ) |>
    mutate(candidates = n(), .by = identity_key_a) |>
    mutate(claims = n(), .by = group_b) |>
    mutate(safe = candidates == 1 & claims == 1 & coalesce(log_ratio <= 0.2, FALSE)) |>
    transmute(key_a = identity_key_a, key_b, same_town = TRUE, decision = if_else(safe, "merged", "review"),
      reason = if_else(safe, "first name unknown, same surname and town, similar time",
        "first name unknown, same surname and town"))
}

pair_key <- function(a, b) if_else(a < b, str_c(a, "|", b), str_c(b, "|", a))

#' Apply data/manual_links.csv: "merge" joins two keys, "split" keeps them apart.
apply_manual_merges <- function(group, manual) {
  merges <- filter(manual, action == "merge")
  join_groups(group, merges$key_a, merges$key_b)
}

join_groups <- function(group, key_a, key_b) {
  for (r in seq_along(key_a)) group[group == group[[key_b[r]]]] <- group[[key_a[r]]]
  group
}

#' Give each group a person_id, reusing ids already issued to any of its keys.
assign_person_ids <- function(group, registry) {
  g <- tibble(identity_key = names(group), group = unname(group)) |>
    left_join(registry, by = "identity_key") |>
    # Surname-only keys look like "name:1994_smith|M"; prefer an id from a full name.
    arrange(str_detect(identity_key, "^name:\\d{4}_"), person_id) |>
    mutate(person_id = first(person_id, na_rm = TRUE), .by = group) |>
    arrange(match(identity_key, names(!!group)))
  # If a group was split, the first group keeps the old id and the rest get new ones.
  owners <- g |> filter(!is.na(person_id)) |> distinct(group, person_id) |> mutate(dup = duplicated(person_id))
  g <- g |> mutate(person_id = if_else(group %in% owners$group[owners$dup], NA, person_id))
  issued <- parse_number(c(registry$person_id, g$person_id[!is.na(g$person_id)], "KC00000"))
  new_groups <- unique(g$group[is.na(g$person_id)])
  new_ids <- sprintf("KC%05d", max(issued) + seq_along(new_groups))
  g |>
    mutate(person_id = coalesce(person_id, new_ids[match(group, new_groups)])) |>
    select(identity_key, person_id)
}
