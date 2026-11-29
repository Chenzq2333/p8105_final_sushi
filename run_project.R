required_pages = file.path("docs", c("index.html", "planner.html", "catalog.html", "report.html"))
required_tables = file.path("results/tables", c(
  "menus.csv", "menu_items.csv", "menu_comparison.csv", "item_popularity.csv",
  "catalog_items.csv", "catalog_menus.csv", "catalog_turnover.csv"
))
if (!all(file.exists(c(required_pages, required_tables, "clean_data/catalog_likes.rds")))) {
  source("rebuild.R")
}

shiny::runApp("app", host = "127.0.0.1", launch.browser = function(url) {
  utils::browseURL(paste0(sub("/$", "", url), "/project/index.html"))
})
