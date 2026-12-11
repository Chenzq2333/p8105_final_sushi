library(tidyverse)
library(scales)

# A full report renders in web/ and an individual chapter in web/_sections/.
table_dirs = c("../results/tables", "../../results/tables", "results/tables")
table_dir = normalizePath(table_dirs[dir.exists(table_dirs)][1], mustWork = TRUE)
read_result = function(file) {
  read_csv(file.path(table_dir, file), show_col_types = FALSE)
}
number = scales::label_comma(accuracy = 1)
pct = scales::label_percent(accuracy = .1)
rating_points = scales::label_number(accuracy = .001)

theme_set(theme_minimal(base_size = 12) +
  theme(panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(),
        axis.text = element_text(size = 12, colour = "#33434a"),
        axis.title = element_text(size = 13)))
