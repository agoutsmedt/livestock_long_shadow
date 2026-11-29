data_path <- "~/Nextcloud/Research/data/lls_data"
library(pacman)
p_load(
  tidyverse,
  purrr,
  data.table,
  igraph,
  tidygraph,
  tidytext,
  glue,
  scico,
  see,
  ggrepel
)

if ("networkflow" %in% rownames(installed.packages()) == FALSE) {
  remotes::install_github("agoutsmedt/networkflow@v0.0.9") # former API (overlapping_window...), not the CRAN version
}
if ("vite" %in% rownames(installed.packages()) == FALSE) {
  devtools::install_github("ParkerICI/vite")
}
library(networkflow)
#

# Number of threads used with data.table in percentage of total CPU
setDTthreads(percent = 70)

figures_path <- here::here("pictures")
