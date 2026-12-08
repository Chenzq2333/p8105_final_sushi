library(shiny)
library(tidyverse)

bundled = dir.exists("data")
if (!bundled) addResourcePath("project", "../docs")
site_nav = yaml::read_yaml(if (bundled) "data/site.yml" else "../web/_site.yml")$navbar
site_href = function(path) {
  if (grepl("^https?://", path)) return(path)
  base = if (bundled) "https://chenzq2333.github.io/p8105_final_sushi/" else "project/"
  paste0(base, path)
}
data_dir = if (bundled) "data" else "../clean_data"
table_dir = if (bundled) "data/tables" else "../results/tables"
planner = readRDS(file.path(data_dir, "planner_filters.rds"))
prices = setNames(planner$ingredients$price, planner$ingredients$item_id)
price_label = function(ids) sprintf("%.2f", sum(prices[as.character(ids)]))
pool_key = function(flags) {
  if (length(flags)) paste(sort(flags), collapse = "+") else "all"
}

read_table_file = function(name) {
  read_csv(file.path(table_dir, paste0(name, ".csv")), show_col_types = FALSE)
}
count_label = scales::label_comma(accuracy = 1)
percent_label = scales::label_percent(accuracy = 0.01)
menu_colours = c("Coverage menu" = "#23596b", "Popularity menu" = "#d97742")

# Shared rankings: every possible menu has a row in menus and one row per dish in menu_items.
shared_strategies = c("Coverage menu" = "coverage", "Popularity menu" = "popularity")
shared_menus = read_table_file("menus")
shared_dishes = read_table_file("item_popularity") |> arrange(sushi)
shared_items = read_table_file("menu_items") |>
  left_join(select(shared_dishes, item_id, sushi), by = "item_id")

# Every allowed ten-dish order already has an observed coverage in menus.csv.
shared_menu_choices = function(pool) {
  forbidden = shared_items$menu_id[!shared_items$item_id %in% pool]
  ranks = shared_dishes |> filter(item_id %in% pool) |> arrange(desc(top_three), item_id) |>
    transmute(item_id, popularity_rank = row_number())
  eligible = shared_items |> filter(!menu_id %in% forbidden) |>
    left_join(ranks, by = "item_id") |>
    group_by(menu_id) |>
    summarize(last_rank = max(popularity_rank), price = sum(prices[as.character(item_id)]),
              .groups = "drop") |>
    left_join(shared_menus, by = "menu_id")
  optimized = eligible |> arrange(desc(covered), menu_id) |>
    group_by(size) |> slice_head(n = 1) |> ungroup()
  popular = filter(eligible, last_rank == size)
  bind_rows("Coverage menu" = optimized, "Popularity menu" = popular, .id = "Menu")
}

# Catalog: observed and liked both index diners by row and dish IDs by column name.
catalog_strategies = c("Coverage menu" = "Joint coverage", "Popularity menu" = "Popularity")
catalog_menus = planner$menus |>
  mutate(Menu = names(catalog_strategies)[match(strategy, catalog_strategies)])
catalog_dishes = read_table_file("catalog_items") |> arrange(sushi)
catalog_names = setNames(catalog_dishes$sushi, catalog_dishes$item_id)
likes_file = file.path(data_dir, "catalog_likes.rds")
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
      checkboxGroupInput("catalog_exclude", "Exclude ingredient groups", choices = planner$choices),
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
      textOutput("catalog_method"),
      p("The price index adds the survey’s relative price for each dish. Ingredient filters use the survey’s classifications."),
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
      checkboxGroupInput("shared_exclude", "Exclude ingredient groups",
                         choices = planner$choices[planner$choices != "raw_meat"]),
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
      p("The price index adds the survey’s relative price for each dish."),
      h3("Diners reached by your menu"),
      textOutput("custom_coverage"),
      h3("Diners reached by menu size"),
      plotOutput("coverage", height = "320px")
    )
  )
)

live_planner = tags$main(id = "sushi-live-planner", class = "container",
  h1("Sushi menu planner"),
  tabsetPanel(
    tabPanel("100-dish catalog", if (is.null(catalog_likes)) {
      tagList(
        h3("Build the catalog planner"),
        p("Run ", code('source("rebuild.R")'), " in RStudio from the project folder,
          then reopen the app to try consecutive swaps."),
        p("For a single swap, open the ", a("100-dish menu", href = site_href("catalog.html"), target = "_top"), ".")
      )
    } else catalog_planner),
    tabPanel("Ten shared dishes", shared_planner)
  )
)

# Use the website's menu labels and order, linking back to the mounted pages.
site_links = function(links) {
  lapply(links, function(link) {
    if (link$href == "live.html") {
      return(tags$li(class = "active", a(link$text, href = "./", `aria-current` = "page")))
    }
    tags$li(a(link$text, href = site_href(link$href), target = "_top"))
  })
}

ui = bootstrapPage(
  title = paste("Live planner ·", site_nav$title),
  lang = "en",
  theme = bslib::bs_theme(version = 3, bootswatch = "cerulean"),
  tags$nav(class = "navbar navbar-default navbar-static-top", `aria-label` = "Project website",
    div(class = "container",
      div(class = "navbar-header",
        tags$button(type = "button", class = "navbar-toggle collapsed",
          `data-toggle` = "collapse", `data-target` = "#project-nav",
          `aria-controls` = "project-nav", `aria-expanded` = "false",
          span(class = "sr-only", "Toggle navigation"),
          span(class = "icon-bar"), span(class = "icon-bar"), span(class = "icon-bar")
        ),
        a(site_nav$title, href = site_href("index.html"), target = "_top", class = "navbar-brand")
      ),
      div(id = "project-nav", class = "navbar-collapse collapse",
        tags$ul(class = "nav navbar-nav", site_links(site_nav$left)),
        tags$ul(class = "nav navbar-nav navbar-right", site_links(site_nav$right))
      )
    )
  ),
  live_planner
)

server = function(input, output, session) {
  # Catalog swaps: changing the starting menu clears the history for this order.
  catalog_pool = reactive(pool_key(input$catalog_exclude))
  catalog_curve = reactive(filter(catalog_menus, pool == catalog_pool()))
  catalog_baselines = reactive({
    req(input$catalog_size)
    catalog_curve() |>
      filter(size == input$catalog_size) |>
      arrange(match(strategy, catalog_strategies))
  })
  starting_ids = reactive({
    req(input$catalog_strategy)
    baseline = filter(catalog_baselines(), strategy == input$catalog_strategy)
    str_split_1(baseline$item_ids, " ")
  })
  history = reactiveVal(list())
  observeEvent(list(catalog_pool(), input$catalog_size, input$catalog_strategy), {
    history(list(starting_ids()))
  }, priority = 10)
  current_ids = reactive({
    orders = history()
    req(length(orders) > 0)
    orders[[length(orders)]]
  })
  current_reach = reactive(catalog_reach(current_ids()))

  observeEvent(current_ids(), {
    ids = current_ids()
    allowed = as.character(planner$eligible[[catalog_pool()]])
    available = setdiff(intersect(names(catalog_names), allowed), ids)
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
    req(remove %in% ids, add %in% as.character(planner$eligible[[catalog_pool()]]), !add %in% ids)
    replace(ids, ids == remove, add)
  })
  observeEvent(input$catalog_apply, history(append(history(), list(proposed_ids()))))
  observeEvent(input$catalog_undo, {
    if (length(history()) > 1) history(head(history(), -1))
  })
  observeEvent(input$catalog_reset, history(list(starting_ids())))

  output$catalog_baselines = renderTable({
    pair = catalog_baselines()
    ids = str_split(pair$item_ids, " ")
    reach = map(ids, catalog_reach)
    exclusive = c(sum(reach[[1]]$reached & !reach[[2]]$reached),
                  sum(reach[[2]]$reached & !reach[[1]]$reached))
    tibble(Menu = pair$Menu,
           Dishes = map_chr(ids, function(x) str_c(catalog_names[x], collapse = ", ")),
           `Total price index` = map_chr(ids, price_label)) |>
      bind_cols(map_dfr(reach, reach_counts)) |>
      mutate(`Reached only by this menu` = count_label(exclusive)) |> compare_columns()
  }, striped = TRUE)
  output$catalog_method = renderText({
    joint = filter(catalog_baselines(), strategy == "Joint coverage")
    pool_n = length(planner$eligible[[catalog_pool()]])
    result = if (joint$method == "Exhaustive search") {
      "The search compared every menu of this size."
    } else if (joint$exact) {
      "The search verified that this menu reaches the maximum possible number of diners."
    } else {
      "This is the best coverage menu found by adding dishes and checking single-dish swaps."
    }
    paste(pool_n, "dishes meet the ingredient filters.", result)
  })
  output$catalog_current = renderTable({
    tibble(Dishes = str_c(catalog_names[current_ids()], collapse = ", "),
           `Total price index` = price_label(current_ids())) |>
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
    ggplot(catalog_curve(), aes(size, covered, color = Menu, linetype = Menu)) +
      geom_line(linewidth = 1) +
      geom_point(data = catalog_baselines(), size = 3) +
      scale_x_continuous(breaks = 1:10) +
      scale_y_continuous(labels = count_label) +
      scale_color_manual(values = menu_colours) +
      labs(x = "Number of dishes", y = "Estimated diners reached", color = NULL, linetype = NULL) +
      theme_minimal(base_size = 13) +
      theme(legend.position = "bottom")
  }, alt = "Estimated reach of the coverage and popularity menus at each size.")

  # Shared rankings: an edited order can be any subset of the ten dishes.
  shared_pool = reactive(intersect(shared_dishes$item_id, planner$eligible[[pool_key(input$shared_exclude)]]))
  shared_curve = reactive(shared_menu_choices(shared_pool()))
  selected_size = reactive(min(req(input$size), length(shared_pool())))
  observeEvent(shared_pool(), {
    updateSliderInput(session, "size", max = length(shared_pool()),
                      value = min(isolate(input$size) %||% 3, length(shared_pool())))
  })
  shared_baselines = reactive({
    filter(shared_curve(), size == selected_size())
  })
  shared_start = reactive({
    strategy = req(input$shared_strategy)
    id = shared_baselines()$menu_id[match(strategy, shared_strategies)]
    shared_items |> filter(menu_id == id) |> pull(sushi)
  })
  observeEvent(list(shared_pool(), shared_start(), input$shared_reset), {
    options = filter(shared_dishes, item_id %in% shared_pool())
    updateSelectInput(session, "custom", choices = options$sushi, selected = shared_start())
  })
  output$comparison = renderTable({
    shared_baselines() |>
      transmute(Menu, Dishes = dishes, `Total price index` = sprintf("%.2f", price),
                `Diners reached` = paste0(count_label(covered), " (", percent_label(coverage), ")")) |>
      compare_columns()
  })
  output$custom_coverage = renderText({
    dishes = intersect(input$custom, shared_dishes$sushi[shared_dishes$item_id %in% shared_pool()])
    order_size = length(dishes)
    if (order_size == 0) return("Choose at least one dish to see how many diners your menu reaches.")

    # A menu of this size that matches every selected dish is the exact order.
    matches = shared_items |>
      filter(sushi %in% dishes) |>
      count(menu_id) |>
      filter(n == order_size)
    order = shared_menus |> filter(size == order_size, menu_id %in% matches$menu_id)
    best = shared_curve() |> filter(size == order_size)
    best_count = best$covered[best$Menu == "Coverage menu"]
    popular_count = best$covered[best$Menu == "Popularity menu"]
    gap = best_count - order$covered
    difference = if (gap == 0) {
      "Your order matches the best coverage at this size."
    } else {
      paste0("Your order reaches ", count_label(gap), if (gap == 1) " fewer diner" else " fewer diners",
             " than the coverage menu (", scales::number(100 * gap / order$total, accuracy = 0.01),
             " percentage points).")
    }
    order_price = price_label(shared_dishes$item_id[shared_dishes$sushi %in% dishes])
    paste0("Your menu (", order$dishes, ") has a total price index of ", order_price,
           " and reaches ", count_label(order$covered), " of ",
           count_label(order$total), " diners (", percent_label(order$coverage), "). At this size, ",
           "the coverage menu reaches ", count_label(best_count),
           " diners and the popularity menu reaches ", count_label(popular_count), ". ", difference)
  })
  output$coverage = renderPlot({
    ggplot(shared_curve(), aes(size, coverage, color = Menu, linetype = Menu)) +
      geom_line(linewidth = 1) +
      geom_point(data = shared_baselines(), size = 3) +
      scale_x_continuous(breaks = seq_along(shared_pool())) +
      scale_y_continuous(labels = scales::percent) +
      scale_color_manual(values = menu_colours) +
      labs(x = "Number of dishes", y = "Diners reached (%)", color = NULL, linetype = NULL) +
      theme_minimal(base_size = 14) +
      theme(legend.position = "bottom")
  }, alt = "Share of diners reached by each starting menu at sizes one through ten.")
}

shinyApp(ui = ui, server = server)
