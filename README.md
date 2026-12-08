# What Should We Order?

If a table can share three dishes, how many diners get one of their favorites? We compared a menu chosen for joint coverage with a menu chosen by individual dish popularity. Among 1,000 held-out diners, shrimp, sea eel and fatty tuna gave 937 people a top-three choice. The three most popular dishes reached 874.

[Project home](https://chenzq2333.github.io/p8105_final_sushi/) · [Full report](https://chenzq2333.github.io/p8105_final_sushi/report.html) · [Ten-dish planner](https://chenzq2333.github.io/p8105_final_sushi/planner.html) · [100-dish planner](https://chenzq2333.github.io/p8105_final_sushi/catalog.html) · [Live planner](https://chenzq2333.github.io/p8105_final_sushi/live.html) · [Proposal](proposal.md)

## Explore the menus

Open `docs/index.html` in a browser, keeping the rest of the `docs/` directory alongside it. The ten-dish planner uses complete rankings. The 100-dish planner shows how many diners rated a menu dish highly and how many additional diners the model predicts will like an unrated dish. The live planner supports consecutive swaps, ingredient exclusions and a menu price index.

## Reproduce the report and website

Open `p8105_final_sushi.Rproj` in RStudio. Run the following commands from the project root. The build uses R, Pandoc (included with RStudio) and the corrected 2016 SUSHI survey archive. The first run downloads the archive from the data author.

```r
install.packages(c("tidyverse", "modelr", "scales", "here", "shiny", "bslib",
                   "knitr", "rmarkdown", "jsonlite", "htmltools", "yaml"))
source("rebuild.R")
```

The full build runs the following steps.

| Step | Code | Output |
|---|---|---|
| Import and clean | `import_clean.Rmd`, `analysis/import_preferences.R` | Respondents, dishes, rankings and ratings in `clean_data/` |
| Analyze the ten ranked dishes | `ranked_menus.R`, `subgroup_menus.R` | Menu coverage, held-out comparisons, subgroup tests, and menus under price and ingredient restrictions |
| Analyze the 100-dish catalog | `ratings_by_rank.R`, `catalog_menus.R`, `eda_survey.R`, `planner_filters.R` | Descriptive tables, model estimates and the live planner's filtered menu choices |
| Validate predictions and coverage | `catalog_menu_validation.R`, `catalog_rating_validation.R`, `catalog_mf.R` | Held-out comparisons, matrix factorization, paired intervals and probability estimates for menu coverage |
| Render the website | `rmarkdown::render_site("web")` | Five pages in `docs/`, including the full report with its figures and foldable R code |

Analysis scripts live in `analysis/`. The report reads aggregate results from `results/tables/`. When editing only the report or the site, run `rmarkdown::render_site("web")` after building the results once.

## Run the live planner

```r
source("run_project.R")
```

The launcher opens the project home in a browser. Choose **Live planner** and keep R running while using the app. The launcher builds any missing planner inputs on the first run.

### Preview the hosted version locally

After the build, run the app from its deployment bundle to test the version that shinyapps.io will receive.

```r
source("analysis/deploy_shiny.R")
shiny::runApp(prepare_sushi_bundle())
```

To publish from a configured shinyapps.io account, install `rsconnect` and call `deploy_sushi(account = "your-account")`. After opening the deployed app, enter its HTTPS address in the `app_url` parameter of `web/live.Rmd` and render the site. The live page then embeds the app and offers a full-screen link.

## Update the site

Edit pages in `web/` and the report chapters in `web/_sections/`. The report uses `00_intro.Rmd` and `04_discussion.Rmd` when those chapters are present. The homepage reads its video embed URL from the `screencast_url` parameter in `web/index.Rmd`. Render the site after changing either. To publish a release, GitHub Pages can serve the rendered `/docs` directory on `main`.

## Data

Toshihiro Kamishima’s SUSHI Preference Data Set contains rankings and scores from 5,000 respondents in Japan. The original archive and individual-level working files are generated locally in `raw/` and `clean_data/`. The repository contains analysis code, aggregate results and the rendered website. [Dataset, terms and codebook](https://www.kamishima.net/sushi/) · [Kamishima (2003)](https://www.kamishima.net/archive/2003-p-kdd.pdf)
