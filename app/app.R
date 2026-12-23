# Kepler Challenge results explorer. Runs in the browser through shinylive, so
# it reads tables placed beside this file by scripts/04_build_app.R. Keep the
# package list short: every package adds to the time a visitor waits.

library(shiny)
library(bslib)
library(dplyr)
library(ggplot2)
library(DT)

results <- readRDS("results.rds")
people <- readRDS("people.rds")
editions <- readRDS("editions.rds")

alternate_route <- "Luxmore and back, then Moturau and back"
# The Takahē palette from the Manu package, saved by scripts/04_build_app.R.
takahe <- readRDS("palette.rds")
sex_colours <- c(F = takahe[["red"]], M = takahe[["blue"]])

format_time <- function(s) {
  if_else(is.na(s), "", sprintf("%d:%02d:%02d", s %/% 3600, (s %% 3600) %/% 60, s %% 60))
}

# Sort on seconds but show h:mm:ss.
time_column <- function(target) {
  list(targets = target, className = "dt-right", render = JS(
    "function(d, type) {
       if (d === null || d === '') return type === 'display' ? '' : 1e9;
       if (type !== 'display') return d;
       const p = n => String(n).padStart(2, '0');
       return Math.floor(d / 3600) + ':' + p(Math.floor(d % 3600 / 60)) + ':' + p(d % 60);
     }"
  ))
}

show_table <- function(data, time_col = NULL, order = list(), page = 25) {
  target <- which(names(data) %in% time_col) - 1
  datatable(data,
    rownames = FALSE, selection = "single", filter = "none", escape = TRUE,
    options = list(
      pageLength = page, order = order, scrollX = TRUE,
      columnDefs = if (length(target)) list(time_column(as.list(target)))
    )
  )
}

# Plain-English meaning of people$id_status.
status_labels <- c(
  ok = "No known duplicate", auto_merged = "Merged automatically",
  manual_merge = "Merged by hand", surname_only = "First name unknown (1994)", needs_review = "May have a duplicate: under review"
)

season_choices <- sort(editions$season, decreasing = TRUE)

ui <- page_navbar(
  title = "Kepler Challenge results",
  id = "tab",
  fillable = FALSE,
  theme = bs_theme(version = 5, primary = takahe[["blue"]], "headings-color" = takahe[["navy"]], "table-striped-bg" = paste0(takahe[["sand"]], "40")),
  nav_panel(
    "By year",
    layout_columns(
      col_widths = c(3, 3, 6),
      selectInput("season", "Race year", season_choices),
      selectInput("sex", "Field", c("Everyone" = "all", "Women" = "F", "Men" = "M")),
      uiOutput("edition_note")
    ),
    DTOutput("year_table")
  ),
  nav_panel(
    "Runners",
    p("Select a runner to see every result."),
    DTOutput("people_table"),
    uiOutput("runner_header"),
    plotOutput("runner_plot", height = 320, hover = hoverOpts("plot_hover", delay = 100)),
    textOutput("runner_hover"),
    DTOutput("runner_table")
  ),
  nav_panel(
    "All-time fastest",
    layout_columns(
      col_widths = c(3, 4, 5),
      selectInput("fast_sex", "Field", c("Everyone" = "all", "Women" = "F", "Men" = "M")),
      selectInput("fast_course", "Course", c(
        "Standard" = "standard", "Alternate: Luxmore, then Moturau" = alternate_route
      )),
      checkboxInput("best_only", "One result per runner", TRUE)
    ),
    p("The alternate course goes to Luxmore and back, then Moturau and back, about 58 km. It was used in 2004, 2019, 2020 and 2026, but the 2026 results are not included yet. The 2026 winners, Naomi Lang (4:40:32) and Timothy Jorgensen (4:03:43), were the fastest woman and man on this course. The course was flooded in 2019, so times that year were slower. The 1997 race went to Iris Burn and back, so it is in neither list."),
    DTOutput("fast_table")
  )
)

server <- function(input, output, session) {
  output$edition_note <- renderUI({
    e <- filter(editions, season == input$season)
    p(
      class = "mt-4",
      sprintf("%s: %d finishers%s.", format(e$race_date, "%d %B %Y"), e$finishers,
        if (e$dnf > 0) sprintf(" from %d known starters", e$starters) else ""),
      if (!is.na(e$conditions)) strong(paste0(e$conditions, ".")),
      if (e$course == "adjusted") strong(sprintf(
        "Adjusted course%s: compare times only with years on the same course.",
        if (is.na(e$course_note)) "" else paste0(" (", e$course_note, ")")
      ))
    )
  })

  by_sex <- function(data, sex_choice) if (sex_choice == "all") data else filter(data, sex == sex_choice)

  output$year_table <- renderDT({
    results |>
      filter(season == input$season) |>
      by_sex(input$sex) |>
      transmute(
        Place = position, `Place in sex` = position_sex, Name = name, Time = time_s,
        Sex = sex, `Age (approx.)` = age, Town = city, Country = country,
        Status = if_else(status == "finished", "Finished", status), `Runner ID` = person_id
      ) |>
      show_table("Time")
  })

  people_view <- people |>
    arrange(desc(finishes), name) |>
    transmute(
      `Runner ID` = person_id, Name = name, Sex = sex, Born = yob, Starts = starts, Finishes = finishes,
      First = first_season, Last = last_season, `Best time` = best_time_s,
      `Best place` = best_position, `Identity check` = unname(status_labels[id_status])
    )
  output$people_table <- renderDT(show_table(people_view, "Best time", page = 10))

  chosen <- reactive({
    req(input$people_table_rows_selected)
    people_view$`Runner ID`[input$people_table_rows_selected]
  })
  history <- reactive(results |> filter(person_id == chosen()) |> arrange(season))

  output$runner_header <- renderUI({
    who <- filter(people, person_id == chosen())
    tagList(
      h3(who$name),
      if (grepl(";", who$name_variants)) p("Also recorded as: ", who$name_variants)
    )
  })
  runner_points <- reactive({
    history() |>
      filter(!is.na(time_s)) |>
      mutate(hours = time_s / 3600, Course = if_else(course == "adjusted", "Adjusted", "Standard"))
  })
  output$runner_plot <- renderPlot({
    d <- runner_points()
    req(nrow(d) > 0)
    ggplot(d, aes(season, hours, shape = Course)) +
      geom_point(size = 3.5, stroke = 1.2, colour = sex_colours[[d$sex[1]]]) +
      scale_shape_manual(values = c(Standard = 16, Adjusted = 1), drop = FALSE) +
      scale_x_continuous(breaks = \(x) unique(round(pretty(x)))) +
      labs(x = "Race year", y = "Finish time (hours)") +
      theme_minimal(base_size = 14) +
      theme(
        panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(), legend.position = "top",
        panel.grid.major.y = element_line(colour = takahe[["sand"]]), axis.title = element_text(colour = takahe[["navy"]])
      )
  }, res = 96)
  output$runner_hover <- renderText({
    p <- nearPoints(runner_points(), input$plot_hover, xvar = "season", yvar = "hours", maxpoints = 1, threshold = 20)
    if (nrow(p) == 0) return("Point at a result to see its time and place.")
    sprintf("%d: %s, place %d", p$season, format_time(p$time_s), p$position)
  })
  output$runner_table <- renderDT({
    history() |>
      transmute(
        Year = season, Name = if_else(name_conflict | name_unreliable, name, coalesce(name_official, name)), Time = time_s, Place = position,
        `Place in sex` = position_sex, `Age (approx.)` = age, Town = city, Course = if_else(course == "adjusted", "Adjusted", "Standard"),
        Status = if_else(status == "finished", "Finished", status)
      ) |>
      show_table("Time")
  })

  output$fast_table <- renderDT({
    d <- results |>
      left_join(select(editions, season, course_note), by = "season") |>
      filter(!is.na(time_s), course == input$fast_course | coalesce(course_note, "") == input$fast_course) |>
      by_sex(input$fast_sex) |>
      arrange(time_s)
    if (input$best_only) d <- distinct(d, person_id, .keep_all = TRUE)
    d |>
      mutate(rank = min_rank(time_s)) |>
      transmute(Rank = rank, Name = name, Time = time_s, Year = season, Sex = sex,
        `Age (approx.)` = age, `Runner ID` = person_id) |>
      head(1000) |>
      show_table("Time")
  })
}

shinyApp(ui, server)
