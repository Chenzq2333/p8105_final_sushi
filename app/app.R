library(shiny)
library(tidyverse)

# Add the live planner to the site navigation when Shiny serves the pages.
site_available = file.exists("../docs/index.html")
site_theme = NULL
if (site_available) {
  site_dir = tempfile("sushi-website-")
  dir.create(site_dir)
  assets = list.files("../docs", full.names = TRUE)
  stopifnot(all(file.copy(assets, site_dir, recursive = TRUE)))

  for (page in list.files(site_dir, pattern = "[.]html$", full.names = TRUE)) {
    html = read_file(page)
    html = sub('(<a href="report[.]html">Report</a>\\s*</li>)',
               '\\1\n<li><a href="../">Live planner</a></li>', html, perl = TRUE)
    html = sub('(?s)<p id="catalog-live-entry">.*?</p>',
               '<p><a href="../">Open the live planner to try consecutive swaps.</a></p>',
               html, perl = TRUE)
    write_file(html, page)
  }
  addResourcePath("project", site_dir)
  theme_file = list.files(site_dir, pattern = "^cerulean[.]min[.]css$", recursive = TRUE)
  if (length(theme_file) == 1) site_theme = file.path("project", theme_file)
  onStop(function() {
    removeResourcePath("project")
    unlink(site_dir, recursive = TRUE)
  })
}

read_table_file = function(name) {
  read_csv(file.path("../results/tables", paste0(name, ".csv")), show_col_types = FALSE)
}
count_label = scales::label_comma(accuracy = 1)
percent_label = scales::label_percent(accuracy = 0.01)

# Shared rankings: every possible menu has a row in menus and one row per dish in menu_items.
shared_strategies = c("Coverage menu" = "coverage", "Popularity menu" = "popularity")
shared_menus = read_table_file("menus")
shared_comparison = read_table_file("menu_comparison")
shared_dishes = read_table_file("item_popularity") |> arrange(sushi)
shared_items = read_table_file("menu_items") |>
  left_join(select(shared_dishes, item_id, sushi), by = "item_id")
shared_curve = shared_comparison |>
  select(size, `Coverage menu` = optimized_coverage, `Popularity menu` = popular_coverage) |>
  pivot_longer(-size, names_to = "menu", values_to = "coverage")

# Catalog: observed and liked both index diners by row and dish IDs by column name.
catalog_strategies = c("Coverage menu" = "Joint coverage", "Popularity menu" = "Popularity")
catalog_menus = read_table_file("catalog_menus") |>
  mutate(Menu = names(catalog_strategies)[match(strategy, catalog_strategies)])
catalog_turnover = read_table_file("catalog_turnover")
catalog_dishes = read_table_file("catalog_items") |> arrange(sushi)
catalog_names = setNames(catalog_dishes$sushi, catalog_dishes$item_id)
likes_file = "../clean_data/catalog_likes.rds"
catalog_likes = if (file.exists(likes_file)) readRDS(likes_file)

catalog_reach = function(ids) {
  list(
    recorded = rowSums(catalog_likes$observed[, ids, drop = FALSE]) > 0,
    reached = rowSums(catalog_likes$liked[, ids, drop = FALSE]) > 0
  )
}

reach_counts = function(reach) {
  tibble(Recorded = count_label(sum(reach$recorded)),
         `Predicted only` = count_label(sum(reach$reached & !reach$recorded)),
         `Estimated reach` = count_label(sum(reach$reached)))
}

reach_change = function(before, after) {
  gained = sum(after$reached & !before$reached)
  lost = sum(before$reached & !after$reached)
  net = gained - lost
  tibble(Gained = count_label(gained), Lost = count_label(lost),
         `Net change` = paste0(if (net > 0) "+" else "", count_label(net)))
}

# Show the two starting menus side by side, with a row for each measure.
compare_columns = function(menus) {
  menus |>
    pivot_longer(-Menu, names_to = "Measure", values_to = "value") |>
    pivot_wider(names_from = Menu, values_from = value)
}

catalog_planner = tagList(
  p("Each of the 5,000 survey diners rated ten of the 100 dishes.
    A rating of 3 or 4 out of 4 counts as a like."),
  sidebarLayout(
    sidebarPanel(
      h3("Choose a starting menu"),
      sliderInput("catalog_size", "Number of dishes", min = 1, max = 10, value = 3, step = 1),
      radioButtons("catalog_strategy", "Start with", choices = catalog_strategies),
      h3("Swap a dish"),
      selectInput("catalog_out", "Take out", choices = NULL),
      selectInput("catalog_in", "Put in (type to search)", choices = NULL),
      actionButton("catalog_apply", "Apply swap", class = "btn-primary"),
      actionButton("catalog_undo", "Undo last swap", disabled = TRUE),
      actionButton("catalog_reset", "Restore starting menu", disabled = TRUE)
    ),
    mainPanel(
      h3("Two starting menus"),
      p("The popularity menu takes the dishes with the most estimated likes.
        The coverage menu looks for a combination that reaches as many different diners as possible."),
      div(class = "table-responsive", tableOutput("catalog_baselines")),
      p("Recorded counts diners who gave at least one dish on the menu a 3 or 4.
        Predicted only counts additional diners whose predicted rating for an unrated dish on the menu
        is at least 3. Estimated reach is the sum of the two groups."),
      h3("Your current order"),
      div(class = "table-responsive", tableOutput("catalog_current")),
      div(class = "table-responsive", tableOutput("catalog_changes")),
      h3("If you apply this swap"),
      textOutput("catalog_preview"),
      h3("Estimated reach by menu size"),
      plotOutput("catalog_curve", height = "280px")
    )
  )
)

shared_planner = tagList(
  p("All 5,000 survey diners ranked the same ten dishes.
    A menu reaches a diner if it includes at least one of their top three."),
  sidebarLayout(
    sidebarPanel(
      h3("Choose a starting menu"),
      sliderInput("size", "Number of dishes", min = 1, max = 10, value = 3, step = 1),
      radioButtons("shared_strategy", "Start with", choices = shared_strategies),
      h3("Edit your order"),
      p("Add or remove dishes below. Changing the starting size or strategy loads a new order."),
      selectInput("custom", "Dishes on your menu", choices = shared_dishes$sushi,
                  selected = character(), multiple = TRUE),
      actionButton("shared_reset", "Restore starting menu")
    ),
    mainPanel(
      h3("Two starting menus"),
      p("The coverage menu reaches the most diners at this size. When several menus tie, the table shows one.
        The popularity menu takes the dishes that appear most often in diners’ top three."),
      div(class = "table-responsive", tableOutput("comparison")),
      h3("Diners reached by your menu"),
      textOutput("custom_coverage"),
      h3("Diners reached by menu size"),
      plotOutput("coverage", height = "320px")
    )
  )
)

ui = fluidPage(
  theme = site_theme,
  if (site_available) tags$nav(
    `aria-label` = "Project website",
    tags$ul(class = "nav nav-pills",
      tags$li(a("Findings", href = "project/index.html")),
      tags$li(a("Ten-dish menu", href = "project/planner.html")),
      tags$li(a("100-dish menu", href = "project/catalog.html")),
      tags$li(a("Report", href = "project/report.html")),
      tags$li(class = "active", a("Live planner", href = "./", `aria-current` = "page"))
    )
  ),
  titlePanel("Sushi menu planner", windowTitle = "Live planner · What Should We Order?"),
  tabsetPanel(
    tabPanel("100-dish catalog", if (is.null(catalog_likes)) {
      tagList(
        h3("Build the catalog planner"),
        p("Run ", code('source("rebuild.R")'), " in RStudio from the project folder,
          then reopen the app to try consecutive swaps."),
        p("To try a single swap now, open ",
          if (site_available) a("the 100-dish menu", href = "project/catalog.html") else code("docs/catalog.html"), ".")
      )
    } else catalog_planner),
    tabPanel("Ten shared dishes", shared_planner)
  )
)

server = function(input, output, session) {
  # Catalog swaps: changing the starting menu clears the history for this order.
  catalog_baselines = reactive({
    req(input$catalog_size)
    catalog_menus |>
      filter(size == input$catalog_size) |>
      arrange(match(strategy, catalog_strategies))
  })
  starting_ids = reactive({
    req(input$catalog_strategy)
    baseline = filter(catalog_baselines(), strategy == input$catalog_strategy)
    str_split_1(baseline$item_ids, " ")
  })
  history = reactiveVal(list())
  observeEvent(starting_ids(), history(list(starting_ids())))
  current_ids = reactive({
    orders = history()
    req(length(orders) > 0)
    orders[[length(orders)]]
  })
  current_reach = reactive(catalog_reach(current_ids()))

  observeEvent(current_ids(), {
    ids = current_ids()
    available = setdiff(names(catalog_names), ids)
    updateSelectInput(session, "catalog_out", choices = setNames(ids, catalog_names[ids]), selected = ids[1])
    updateSelectInput(session, "catalog_in", choices = setNames(available, catalog_names[available]),
                      selected = available[1])
    updateActionButton(session, "catalog_undo", disabled = length(history()) == 1)
    updateActionButton(session, "catalog_reset", disabled = identical(ids, starting_ids()))
  })
  proposed_ids = reactive({
    remove = req(input$catalog_out)
    add = req(input$catalog_in)
    ids = current_ids()
    req(remove %in% ids, add %in% names(catalog_names), !add %in% ids)
    replace(ids, ids == remove, add)
  })
  observeEvent(input$catalog_apply, history(append(history(), list(proposed_ids()))))
  observeEvent(input$catalog_undo, {
    if (length(history()) > 1) history(head(history(), -1))
  })
  observeEvent(input$catalog_reset, history(list(starting_ids())))

  output$catalog_baselines = renderTable({
    turnover = filter(catalog_turnover, size == input$catalog_size)
    catalog_baselines() |>
      transmute(Menu, Dishes = str_replace_all(dishes, fixed(" | "), ", "),
                Recorded = count_label(observed), `Predicted only` = count_label(predicted_only),
                `Estimated reach` = count_label(covered),
                `Reached only by this menu` = count_label(
                  if_else(strategy == "Joint coverage", turnover$joint_only, turnover$popular_only)
                )) |>
      compare_columns()
  }, striped = TRUE)
  output$catalog_current = renderTable({
    tibble(Dishes = str_c(catalog_names[current_ids()], collapse = ", ")) |>
      bind_cols(reach_counts(current_reach()))
  })
  output$catalog_changes = renderTable({
    baselines = catalog_baselines()
    changes = str_split(baselines$item_ids, " ") |>
      map(function(ids) reach_change(catalog_reach(ids), current_reach())) |>
      list_rbind()
    tibble(`Compared with` = baselines$Menu) |> bind_cols(changes)
  }, striped = TRUE)
  output$catalog_preview = renderText({
    after = catalog_reach(proposed_ids())
    change = reach_change(current_reach(), after)
    counts = reach_counts(after)
    paste0("Replacing ", catalog_names[input$catalog_out], " with ", catalog_names[input$catalog_in],
           " would give ", change$Gained, if (change$Gained == "1") " diner" else " diners",
           " at least one dish they like. ", change$Lost, " would lose their last liked dish. ",
           "The net change is ", change$`Net change`, ". The revised menu would reach an estimated ",
           counts$`Estimated reach`, " of ", count_label(length(after$reached)), " diners (",
           counts$Recorded, " recorded, ", counts$`Predicted only`, " predicted only).")
  })
  output$catalog_curve = renderPlot({
    ggplot(catalog_menus, aes(size, covered, color = Menu, linetype = Menu)) +
      geom_line(linewidth = 1) +
      geom_point(data = catalog_baselines(), size = 3) +
      scale_x_continuous(breaks = 1:10) +
      scale_y_continuous(labels = count_label) +
      scale_color_viridis_d(end = 0.65) +
      labs(x = "Number of dishes", y = "Estimated diners reached (of 5,000)", color = NULL, linetype = NULL) +
      theme_minimal(base_size = 13) +
      theme(legend.position = "bottom")
  }, alt = "Estimated reach of the coverage and popularity menus at each size.")

  # Shared rankings: an edited order can be any subset of the ten dishes.
  shared_baselines = reactive({
    req(input$size)
    pair = filter(shared_comparison, size == input$size)
    tibble(Menu = names(shared_strategies), menu_id = c(pair$optimized_menu_id, pair$popular_menu_id)) |>
      left_join(shared_menus, by = "menu_id")
  })
  shared_start = reactive({
    strategy = req(input$shared_strategy)
    id = shared_baselines()$menu_id[match(strategy, shared_strategies)]
    shared_items |> filter(menu_id == id) |> pull(sushi)
  })
  observeEvent(list(shared_start(), input$shared_reset), {
    updateSelectInput(session, "custom", selected = shared_start())
  })
  output$comparison = renderTable({
    shared_baselines() |>
      transmute(Menu, Dishes = dishes,
                `Diners reached` = paste0(count_label(covered), " (", percent_label(coverage), ")")) |>
      compare_columns()
  })
  output$custom_coverage = renderText({
    dishes = input$custom
    order_size = length(dishes)
    if (order_size == 0) return("Choose at least one dish to see how many diners your menu reaches.")

    # A menu of this size that matches every selected dish is the exact order.
    matches = shared_items |>
      filter(sushi %in% dishes) |>
      count(menu_id) |>
      filter(n == order_size)
    order = shared_menus |> filter(size == order_size, menu_id %in% matches$menu_id)
    best = shared_comparison |> filter(size == order_size)
    gap = best$optimized_covered - order$covered
    difference = if (gap == 0) {
      "Your order matches the best coverage at this size."
    } else {
      paste0("Your order reaches ", count_label(gap), if (gap == 1) " fewer diner" else " fewer diners",
             " than the coverage menu (", scales::number(100 * gap / order$total, accuracy = 0.01),
             " percentage points).")
    }
    paste0("Your menu (", order$dishes, ") reaches ", count_label(order$covered), " of ",
           count_label(order$total), " diners (", percent_label(order$coverage), "). At this size, ",
           "the coverage menu reaches ", count_label(best$optimized_covered),
           " diners and the popularity menu reaches ", count_label(best$popular_covered), ". ", difference)
  })
  output$coverage = renderPlot({
    ggplot(shared_curve, aes(size, coverage, color = menu, linetype = menu)) +
      geom_line(linewidth = 1) +
      geom_point(data = filter(shared_curve, size == input$size), size = 3) +
      scale_x_continuous(breaks = 1:10) +
      scale_y_continuous(limits = c(0.5, 1), labels = scales::percent) +
      scale_color_viridis_d(end = 0.65) +
      labs(x = "Number of dishes", y = "Diners reached", color = NULL, linetype = NULL) +
      theme_minimal(base_size = 14) +
      theme(legend.position = "bottom")
  }, alt = "Share of diners reached by each starting menu at sizes one through ten.")
}

shinyApp(ui = ui, server = server)
