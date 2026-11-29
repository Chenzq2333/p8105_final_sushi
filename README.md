# What Should We Order? Optimizing a Sushi Menu for Group Preferences

Which sushi should a group order so that as many diners as possible get a dish they like? Compare two menus of the same size using rankings and ratings from 5,000 diners.

[Website](docs/index.html) · [Ten-dish planner](docs/planner.html) · [100-dish planner](docs/catalog.html) · [Report](docs/report.html) · [Proposal](proposal.md)

## Open the planners

Open `docs/index.html` in a browser to compare menus and preview swaps offline. Keep the contents of `docs/` together when sharing the site.

For the live planner, open `p8105_final_sushi.Rproj` in RStudio. Install the packages once, then run the launcher and select **Live planner** to make consecutive swaps.

```r
install.packages(c("tidyverse", "modelr", "scales", "shiny", "knitr", "rmarkdown"))
source("run_project.R")
```

## Rebuild the site

Run `source("rebuild.R")` to download the survey, recreate the tables in `results/tables/`, and render the pages in `docs/`. The build starts with the [data import](import_clean.Rmd) and runs the scripts in [analysis](analysis/).

Data from Toshihiro Kamishima, “Nantonac Collaborative Filtering: Recommendation Based on Order Responses” (KDD, 2003). [SUSHI Preference Data Set](https://www.kamishima.net/sushi/)
