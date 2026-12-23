# Kepler Challenge results

An unofficial archive of results from the [Kepler Challenge](https://keplerchallenge.co.nz/), a 60 km mountain run in Fiordland, New Zealand.

**Site: <https://mattbixley.github.io/kepler/>**

The site is built with Quarto. The results explorer is a Shiny app that runs in the browser through [shinylive](https://posit-dev.github.io/r-shinylive/), so it needs no server.

## Work with the data

Open `kepler.Rproj` in RStudio, then:

```r
library(tidyverse)
results <- read_csv("data/results.csv", guess_max = 20000)
```

The columns, sources and known gaps are described on the [Data and methods](https://mattbixley.github.io/kepler/data.html) page.

## Rebuild

Install the packages listed in `DESCRIPTION` with `pak::local_install_deps()`, then run from the project root:

| Step | Command |
|---|---|
| Download DUV results (about 12 minutes; the site asks for 20 seconds between requests) | `Rscript scripts/01_download_duv.R` |
| Download the race's spreadsheets | `Rscript scripts/02_download_official.R` |
| Build the tables in `data/` | `Rscript scripts/03_build_data.R` |
| List runners with no birth year (a local file, not published) | `Rscript scripts/list_missing_birth_years.R` |
| Run the tests and data checks | `Rscript tests/testthat.R` |
| Preview the site | `quarto render`, then `Rscript -e 'servr::httw("_site")'` |

Pushing to `main` runs the tests and publishes the site.

## Fix a runner's identity

`data/identity_review.csv` lists possible duplicates. To settle one, add a row to `data/manual_links.csv` using its `key_a` and `key_b`:

```csv
action,key_a,key_b,note
merge,duv:111,duv:222,Same runner
split,duv:333,name:jane doe|F,Different people
```

Then run `scripts/03_build_data.R`. Keep `data/person_registry.csv` in git: it is what keeps each `person_id` stable.

## Change the name shown for a runner

Add a row to `data/display_names.csv` with one of the runner's `identity_key` values. It applies to all of their results; `name_official` keeps the original. Then run `scripts/03_build_data.R`.

## Add a birth year

Add a row to `data/birth_years.csv` with the runner's `identity_key` from `data/results.csv`. Use the year only, never a full date of birth, and set `estimated` to `TRUE` if it is worked out from a reported age. Set `source` to `supplied`, or to `athletics_nz` for an unconfirmed match by name with the Athletics NZ rankings. Then run `scripts/03_build_data.R`.

## Credit

Results come from the Kepler Challenge Organising Committee and [DUV Ultra Marathon Statistics](https://statistik.d-u-v.org/), and belong to them. Some birth years come from the [Athletics New Zealand rankings](https://www.anzrankings.org.nz/).

Colours are the Takahē palette from the [Manu](https://g-thomson.github.io/Manu/) package by Geoffrey Thomson.
