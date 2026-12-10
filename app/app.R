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
expected_label = scales::label_comma(accuracy = 0.1)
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

# The static page and the live planner use the same catalog probabilities and menus.
source(if (bundled) "data/catalog_search.R" else "../analysis/catalog_search.R", local = TRUE)
catalog_strategies = c("Coverage menu" = "Joint coverage", "Popularity menu" = "Popularity")
catalog_menus = planner$menus |>
  mutate(Menu = names(catalog_strategies)[match(strategy, catalog_strategies)])
catalog_dishes = read_table_file("catalog_items") |> arrange(sushi)
catalog_names = setNames(catalog_dishes$sushi, catalog_dishes$item_id)
likes_file = file.path(data_dir, "catalog_likes.rds")
catalog_likes = if (file.exists(likes_file)) readRDS(likes_file)
catalog_ready = identical(planner$coverage, "expected") &&
  all(c("probability", "observed", "rated") %in% names(catalog_likes))

catalog_reach = function(ids) {
  recorded = rowSums(catalog_likes$observed[, ids, drop = FALSE]) > 0
  list(
    recorded = sum(recorded),
    upper = sum(recorded | rowSums(catalog_likes$rated[, ids, drop = FALSE]) < length(ids)),
    reached = sum(catalog_reached(catalog_likes$probability, ids))
  )
}

reach_counts = function(reach) {
  tibble(Recorded = count_label(reach$recorded),
         `Expected additional` = expected_label(reach$reached - reach$recorded),
         `Expected reach` = expected_label(reach$reached),
         `Range allowed by ratings` = paste(count_label(reach$recorded), "to", count_label(reach$upper)))
}

reach_change = function(before, after) {
  change = catalog_change(catalog_likes$probability, before, after)
  net = round(unname(change["gained"] - change["lost"]), 1)
  tibble(`Expected gains` = expected_label(change["gained"]),
         `Expected losses` = expected_label(change["lost"]),
         `Net change` = paste0(if (net > 0) "+" else "", expected_label(net)))
}

# Show the two starting menus side by side, with a row for each measure.
compare_columns = function(menus) {
  menus |>
    pivot_longer(-Menu, names_to = "Measure", values_to = "value") |>
    pivot_wider(names_from = Menu, values_from = value)
}

menu_reach_plot = function(curves, order, sizes, y_title, y_labels, y_max) {
  ggplot(curves, aes(size, reach)) +
    geom_line(aes(color = Menu, linetype = Menu), linewidth = 1) +
    geom_point(aes(color = Menu), size = 1.4, show.legend = FALSE) +
    geom_point(data = order, aes(shape = "Your order"), size = 4, stroke = 1.3,
               colour = "#242d34", fill = "white") +
    scale_x_continuous(breaks = sizes) +
    scale_y_continuous(labels = y_labels, limits = c(0, y_max)) +
    scale_color_manual(values = menu_colours) +
    scale_shape_manual(limits = "Your order", values = c("Your order" = 23)) +
    labs(x = "Number of dishes", y = y_title, color = NULL, linetype = NULL, shape = NULL) +
    theme_minimal(base_size = 13) +
    theme(legend.position = "bottom", legend.box = "vertical",
          legend.spacing.y = grid::unit(0, "pt"), legend.margin = margin(0, 0, 0, 0))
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
      checkboxInput("catalog_rank", "Rank replacements by expected reach", value = FALSE),
      selectInput("catalog_in", "Put in (type to search)", choices = NULL),
      div(class = "swap-preview", role = "status", `aria-atomic` = "true",
          uiOutput("catalog_preview")),
      div(class = "catalog-actions",
          actionButton("catalog_apply", "Apply swap", class = "btn-primary", disabled = TRUE),
          actionButton("catalog_undo", "Undo last swap", disabled = TRUE),
          actionButton("catalog_reset", "Restore starting menu", disabled = TRUE))
    ),
    mainPanel(
      h3("Your current order"),
      uiOutput("catalog_current"),
      p("Recorded counts diners who gave at least one dish a 3 or 4. For everyone else,
        we add the estimated probability of liking at least one dish to get the expected additional count.
        The calculation treats likes for different dishes as independent given what the model knows about each diner."),
      tags$details(class = "menu-comparison",
        tags$summary("Compare the two starting menus"),
        p("Both menus and every swap use the same fitted probabilities for unrated dishes.
          The popularity menu takes the dishes with the most expected likes.
          The coverage menu looks for the combination with the highest expected number of diners who like at least one dish."),
        div(class = "table-responsive", tableOutput("catalog_baselines")),
        textOutput("catalog_method"),
        p("The price index adds the survey’s relative price for each dish. Ingredient filters use the survey’s classifications."),
        h4("Your current order compared with each starting menu"),
        div(class = "table-responsive", tableOutput("catalog_changes"))
      ),
      h3("Expected reach by menu size"),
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
      sliderInput("size", "Starting number of dishes", min = 1, max = 10, value = 3, step = 1),
      radioButtons("shared_strategy", "Start with", choices = shared_strategies),
      h3("Edit your order"),
      p("Add or remove dishes below. Changing the starting size or strategy loads a new order."),
      selectInput("custom", "Dishes on your menu", choices = shared_dishes$sushi,
                  selected = character(), multiple = TRUE),
      actionButton("shared_reset", "Restore starting menu")
    ),
    mainPanel(
      h3("Your current order"),
      div(`aria-live` = "polite", `aria-atomic` = "true", uiOutput("custom_coverage")),
      h3("Diners reached by menu size"),
      plotOutput("coverage", height = "320px"),
      h3("Two starting menus"),
      p("The coverage menu reaches the most diners at this size. When several menus tie, the table shows one.
        The popularity menu takes the dishes that appear most often in diners’ top three."),
      div(class = "table-responsive", tableOutput("comparison")),
      p("The price index adds the survey’s relative price for each dish.")
    )
  )
)

live_planner = tags$main(id = "sushi-live-planner", class = "container",
  h1("Sushi menu planner"),
  tabsetPanel(
    tabPanel("100-dish catalog", if (!catalog_ready) {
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
  tags$head(tags$link(rel = "stylesheet", href = "live-planner.css")),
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
    updateSelectInput(session, "catalog_out", choices = setNames(ids, catalog_names[ids]), selected = ids[1])
    updateActionButton(session, "catalog_undo", disabled = length(history()) == 1)
    updateActionButton(session, "catalog_reset", disabled = identical(ids, starting_ids()))
  })
  replacement_options = reactive({
    ids = current_ids()
    allowed = as.character(planner$eligible[[catalog_pool()]])
    available = setdiff(intersect(names(catalog_names), allowed), ids)
    if (!isTRUE(input$catalog_rank) || !length(available)) {
      return(setNames(available, catalog_names[available]))
    }
    remove = input$catalog_out
    if (!isTruthy(remove) || !remove %in% ids) return(character())

    # Each candidate can add a diner only when all retained dishes miss that diner.
    retained = setdiff(ids, remove)
    retained_reach = catalog_reached(catalog_likes$probability, retained)
    added = drop(crossprod(1 - retained_reach, catalog_likes$probability[, available, drop = FALSE]))
    delta = sum(retained_reach) + added - current_reach()$reached
    ranked = order(-added, catalog_names[available], method = "radix")
    labels = sprintf("%s (%+.1f expected diners)", catalog_names[available], round(delta, 1))
    setNames(available[ranked], labels[ranked])
  })
  observeEvent(replacement_options(), {
    choices = replacement_options()
    updateSelectInput(session, "catalog_in", choices = choices, selected = unname(head(choices, 1)))
  }, ignoreNULL = FALSE)
  proposed_ids = reactive({
    remove = input$catalog_out
    add = input$catalog_in
    ids = current_ids()
    if (!isTruthy(remove) || !isTruthy(add) || !remove %in% ids ||
        !add %in% planner$eligible[[catalog_pool()]] || add %in% ids) return(NULL)
    replace(ids, ids == remove, add)
  })
  observe({
    updateActionButton(session, "catalog_apply", disabled = is.null(proposed_ids()))
  })
  observeEvent(input$catalog_apply, {
    revised = req(proposed_ids())
    history(append(history(), list(revised)))
  })
  observeEvent(input$catalog_undo, {
    if (length(history()) > 1) history(head(history(), -1))
  })
  observeEvent(input$catalog_reset, history(list(starting_ids())))

  output$catalog_baselines = renderTable({
    pair = catalog_baselines()
    ids = str_split(pair$item_ids, " ")
    reach = map(ids, catalog_reach)
    exclusives = catalog_change(catalog_likes$probability, ids[[1]], ids[[2]])
    tibble(Menu = pair$Menu,
           Dishes = map_chr(ids, function(x) str_c(catalog_names[x], collapse = ", ")),
           `Total price index` = map_chr(ids, price_label)) |>
      bind_cols(map_dfr(reach, reach_counts)) |>
      mutate(`Expected to like this menu only` = expected_label(exclusives[c("lost", "gained")])) |>
      compare_columns()
  }, striped = TRUE)
  output$catalog_method = renderText({
    joint = filter(catalog_baselines(), strategy == "Joint coverage")
    pool_n = length(planner$eligible[[catalog_pool()]])
    result = if (joint$method == "Exhaustive search") {
      "The search compared every menu of this size."
    } else if (joint$exact) {
      "The search verified the maximum expected reach under the fitted model."
    } else {
      "No single-dish swap improves this menu's expected reach. A different combination could reach more diners."
    }
    paste(pool_n, "dishes meet the ingredient filters.", result)
  })
  output$catalog_current = renderUI({
    reach = current_reach()
    total = nrow(catalog_likes$probability)
    counts = c(reach$recorded, reach$reached - reach$recorded, total - reach$reached)
    segment_classes = c("reach-recorded", "reach-predicted", "reach-outside")
    labels = c("Recorded", "Expected additional", "Expected outside reach")
    values = c(count_label(counts[1]), expected_label(counts[2:3]))
    tagList(
      p(str_c(catalog_names[current_ids()], collapse = ", ")),
      p(class = "reach-total", strong(expected_label(reach$reached)), " of ",
        count_label(total), " diners expected to like at least one dish"),
      div(class = "reach-bar", `aria-hidden` = "true",
        map2(segment_classes, counts, function(style_class, n) {
          span(class = style_class, style = sprintf("width: %.4f%%", 100 * n / total))
        })),
      div(class = "reach-key", map(seq_along(counts), function(i) {
        span(tags$i(class = segment_classes[i], `aria-hidden` = "true"),
             labels[i], strong(values[i]))
      })),
      p("Given the recorded ratings, ", strong(reach_counts(reach)$`Range allowed by ratings`),
        " diners could like at least one menu dish."),
      p("Total price index ", strong(price_label(current_ids())))
    )
  })
  output$catalog_changes = renderTable({
    baselines = catalog_baselines()
    changes = str_split(baselines$item_ids, " ") |>
      map(function(ids) reach_change(ids, current_ids())) |>
      list_rbind()
    tibble(`Compared with` = baselines$Menu) |> bind_cols(changes)
  }, striped = TRUE)
  output$catalog_preview = renderUI({
    revised = proposed_ids()
    if (is.null(revised)) return(p("Choose a dish to take out and a replacement to see the estimated change."))
    before = current_reach()
    after = catalog_reach(revised)
    change = reach_change(current_ids(), revised)
    counts = reach_counts(after)
    tagList(
      p(strong("Swap preview")),
      p("Expected reach ", expected_label(before$reached), " → ", strong(counts$`Expected reach`)),
      p("Expected gains ", change$`Expected gains`, " · losses ", change$`Expected losses`,
        " · net ", strong(change$`Net change`)),
      tags$small(counts$Recorded, " recorded · ", counts$`Expected additional`, " expected additional")
    )
  })
  output$catalog_curve = renderPlot({
    reach = current_reach()$reached
    menu_reach_plot(rename(catalog_curve(), reach = covered),
                    tibble(size = length(current_ids()), reach = reach), 1:10,
                    "Expected diners reached", count_label, nrow(catalog_likes$probability))
  }, alt = "The curves show expected reach by menu size. The diamond marks your current order.")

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
  shared_order = reactive({
    chosen = filter(shared_dishes, item_id %in% shared_pool(), sushi %in% input$custom)
    order_size = nrow(chosen)

    # All selected dishes must belong to the same menu of exactly this size.
    matches = shared_items |>
      filter(item_id %in% chosen$item_id) |>
      count(menu_id) |>
      filter(n == order_size)
    shared_menus |>
      filter(size == order_size, menu_id %in% matches$menu_id) |>
      mutate(price = sum(prices[as.character(chosen$item_id)]))
  })
  output$custom_coverage = renderUI({
    order = shared_order()
    if (!nrow(order)) return(p("Choose at least one dish to see your order on the chart."))

    benchmarks = filter(shared_curve(), size == order$size)
    gap = benchmarks$covered[benchmarks$Menu == "Coverage menu"] - order$covered
    popular = benchmarks$covered[benchmarks$Menu == "Popularity menu"]
    difference = if (gap == 0) {
      "Your order matches the best coverage at this size."
    } else {
      paste0("The best menu of this size reaches ", count_label(gap),
             if (gap == 1) " more diner." else " more diners.")
    }
    tagList(
      p(class = "lead", strong(paste0(count_label(order$covered), " of ", count_label(order$total))),
        paste0("diners reached (", percent_label(order$coverage), ")")),
      p(paste0(order$size, if (order$size == 1) " dish" else " dishes", " · ", order$dishes,
               " · Price index ", sprintf("%.2f", order$price))),
      p(difference, paste0("The popularity menu of this size reaches ", count_label(popular), " diners."))
    )
  })
  output$coverage = renderPlot({
    menu_reach_plot(rename(shared_curve(), reach = coverage), rename(shared_order(), reach = coverage),
                    seq_along(shared_pool()), "Diners reached (%)", scales::percent, 1)
  }, alt = "Lines show the coverage and popularity menus. A diamond marks your order at its actual size.")
}

shinyApp(ui = ui, server = server)
