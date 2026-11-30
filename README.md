# What Should We Order? Optimizing a Sushi Menu for Group Preferences

Which sushi should a group order so that as many diners as possible get a dish they like? Compare two menus of the same size using rankings and ratings from 5,000 diners.

[Website](docs/index.html) · [Ten-dish planner](docs/planner.html) · [100-dish planner](docs/catalog.html) · [Report](docs/report.html) · [Proposal](proposal.md)

## Open the planners

Open `docs/index.html` in a browser. Pick any combination of the ten ranked dishes, or choose a menu from the 100-dish catalog and preview a replacement. Keep the contents of `docs/` together when sharing the site offline.

For the live planner, open `p8105_final_sushi.Rproj` in RStudio. Install the packages once, then run the launcher and select **Live planner** to make consecutive swaps.

```r
install.packages(c("tidyverse", "modelr", "scales", "shiny", "bslib",
                   "knitr", "rmarkdown", "jsonlite", "htmltools", "yaml"))
source("run_project.R")
```

## Rebuild the site

Run `source("rebuild.R")` to download the survey, recreate the tables in `results/tables/`, and render the pages in `docs/`. The build starts with the [data import](import_clean.Rmd) and runs the scripts in [analysis](analysis/).

To embed the team's screencast, set `screencast_url` in [web/index.Rmd](web/index.Rmd) to the video's embed URL and render the site.

Data from Toshihiro Kamishima, “Nantonac Collaborative Filtering: Recommendation Based on Order Responses” (KDD, 2003). [SUSHI Preference Data Set](https://www.kamishima.net/sushi/)
