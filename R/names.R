# Name cleaning helpers.

#' Normalise a name for matching: ASCII, lower case, no brackets or punctuation.
normalise_name <- function(x) {
  x |>
    stringi::stri_trans_general("Latin-ASCII") |>
    str_to_lower() |>
    str_remove_all("\\([^)]*\\)") |>
    str_remove_all("['`,.]") |>
    str_replace_all("[^a-z]+", " ") |>
    str_squish()
}

# Common English short forms. Only used to suggest matches, never to merge.
nickname_groups <- list(
  c("michael", "mike", "mick", "micheal"), c("christopher", "chris"),
  c("christine", "chris", "chrissy", "christina"), c("andrew", "andy", "drew"),
  c("robert", "rob", "bob", "robbie", "bert"), c("william", "will", "bill", "billy"),
  c("richard", "rick", "dick", "rich"), c("daniel", "dan", "danny"),
  c("matthew", "matt", "mathew"), c("david", "dave"), c("stephen", "steve", "steven"),
  c("anthony", "tony"), c("james", "jim", "jimmy", "jamie"),
  c("john", "jack", "jon", "johnny"), c("jonathan", "jon", "jonny", "johnathan"),
  c("thomas", "tom"), c("timothy", "tim"), c("gregory", "greg"),
  c("geoffrey", "geoff", "jeff", "jeffrey"), c("peter", "pete"),
  c("nicholas", "nick", "nicolas"), c("nicola", "nicky", "nikki", "nic"),
  c("benjamin", "ben"), c("samuel", "sam"), c("samantha", "sam"),
  c("alexander", "alex", "alec"), c("alexandra", "alex"), c("philip", "phil", "phillip"),
  c("kenneth", "ken"), c("ronald", "ron"), c("donald", "don"), c("edward", "ed", "ted"),
  c("joseph", "joe"), c("joanne", "jo", "joanna"), c("patrick", "pat", "paddy"),
  c("patricia", "pat", "trish"), c("katherine", "kate", "kathy", "katie", "catherine", "kath", "cathy"),
  c("elizabeth", "liz", "beth", "lizzie", "libby"), c("susan", "sue"), c("deborah", "deb", "debbie", "debra"),
  c("jennifer", "jen", "jenny", "jenni"), c("rebecca", "bec", "becky"),
  c("margaret", "maggie", "marg"), c("victoria", "vicky", "vicki", "tori"),
  c("beverley", "beverly", "bev"), c("simon", "si"), c("graham", "graeme"), c("russell", "russ"), c("douglas", "doug"),
  c("lawrence", "laurie", "larry"), c("bradley", "brad"), c("gerald", "gerry", "gerard"),
  c("raymond", "ray"), c("leonard", "len"), c("stuart", "stu", "stewart"), c("mark", "marc")
)

#' TRUE where two first names are the same, a known short form, or an initial.
first_names_compatible <- function(a, b) {
  is_nick <- reduce(nickname_groups, \(hit, g) hit | (a %in% g & b %in% g), .init = FALSE)
  is_initial <- (str_length(a) == 1 | str_length(b) == 1) & str_sub(a, 1, 1) == str_sub(b, 1, 1)
  a == b | is_nick | is_initial
}

#' Could two recorded names be spellings of one person's name? Used to stop a
#' wrongly typed first name in one source from linking two different people.
names_compatible <- function(a, b) {
  a1 <- first_token(a)
  b1 <- first_token(b)
  swapped <- map2_lgl(str_split(a, " "), str_split(b, " "), setequal)
  coalesce(first_names_compatible(a1, b1) | swapped | stringdist::stringsim(a1, b1, method = "jw") >= 0.85, FALSE)
}

#' Best similarity between any two surname words (four letters or more).
surname_similarity <- function(a, b) {
  words <- \(x) str_subset(str_split_1(x, " ")[-1], "^.{4,}")
  map2_dbl(a, b, \(x, y) {
    p <- expand_grid(x = words(x), y = words(y))
    if (nrow(p) == 0) 0 else max(stringdist::stringsim(p$x, p$y, method = "jw", p = 0.1))
  })
}

first_token <- function(x) str_extract(x, "^\\S+")
last_token <- function(x) str_extract(x, "\\S+$")
