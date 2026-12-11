required_site = file.path("docs", c(
  "index.html", "planner.html", "catalog.html", "live.html", "report.html",
  "planner.css", "ranked-planner.js", "catalog-planner.js"
))
required_tables = file.path("results/tables", c(
  "menus.csv", "menu_items.csv", "menu_comparison.csv", "item_popularity.csv",
  "catalog_items.csv", "catalog_menus.csv", "catalog_turnover.csv"
))
required_cache = file.path("clean_data", c("catalog_likes.rds", "planner_filters.rds"))
if (!all(file.exists(c(required_site, required_tables, required_cache))) ||
    !identical(readRDS(required_cache[2])$coverage, "expected") ||
    !"probability" %in% names(readRDS(required_cache[1]))) {
  source("rebuild.R")
}

shiny::runApp("app", host = "127.0.0.1", launch.browser = function(url) {
  utils::browseURL(paste0(sub("/$", "", url), "/project/index.html"))
})
