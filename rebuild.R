import_env = new.env()
rmarkdown::render("import_clean.Rmd", envir = import_env, output_dir = tempdir(), quiet = TRUE)
source("analysis/import_preferences.R", local = import_env)

analysis_scripts = c(
  "ranked_menus.R",
  "subgroup_menus.R",
  "ratings_by_rank.R",
  "catalog_menus.R",
  "eda_survey.R",
  "planner_filters.R",
  "catalog_menu_validation.R",
  # catalog_mf.R checks its estimates against catalog_baskets.csv from this step.
  "catalog_rating_validation.R",
  "catalog_mf.R"
)
for (script in analysis_scripts) {
  source(file.path("analysis", script), local = new.env())
}

rmarkdown::render_site("web", quiet = TRUE)
