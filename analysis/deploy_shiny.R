# Source this file from the project root to prepare or publish the live planner.
prepare_sushi_bundle = function() {
  tables = c("menus.csv", "menu_items.csv", "item_popularity.csv", "catalog_items.csv")
  required = c("app/app.R", "app/www/live-planner.css", "web/_site.yml", "clean_data/planner_filters.rds",
               "clean_data/catalog_likes.rds", file.path("results/tables", tables))
  if (!all(file.exists(required))) {
    stop("Open the project and run source(\"rebuild.R\") before preparing the planner.")
  }
  bundle = tempfile("sushi-planner-")
  data_dir = file.path(bundle, "data")
  dir.create(file.path(data_dir, "tables"), recursive = TRUE)
  dir.create(file.path(bundle, "www"))
  stopifnot(file.copy("app/app.R", bundle),
            file.copy("app/www/live-planner.css", file.path(bundle, "www")),
            file.copy("web/_site.yml", file.path(data_dir, "site.yml")),
            file.copy("clean_data/planner_filters.rds", data_dir),
            all(file.copy(file.path("results/tables", tables), file.path(data_dir, "tables"))))

  # Only row alignment and dish IDs are needed to count the union of likes.
  likes = readRDS("clean_data/catalog_likes.rds")
  stopifnot(identical(dimnames(likes$liked), dimnames(likes$observed)))
  rownames(likes$liked) = NULL
  rownames(likes$observed) = NULL
  saveRDS(likes[c("liked", "observed")], file.path(data_dir, "catalog_likes.rds"))
  bundle
}

deploy_sushi = function(account, app_name = "sushi-menu-planner") {
  if (!requireNamespace("rsconnect", quietly = TRUE)) {
    stop("Install the rsconnect package to publish the planner.")
  }
  bundle = prepare_sushi_bundle()
  on.exit(unlink(bundle, recursive = TRUE), add = TRUE)
  rsconnect::deployApp(appDir = bundle, appName = app_name, account = account,
                       server = "shinyapps.io", launch.browser = FALSE)
}
