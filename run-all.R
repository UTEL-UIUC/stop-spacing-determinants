## =============================================================================
## run-all.R: reproduces every code-generated table and figure in the paper
## =============================================================================
## Run from the repository root:  Rscript run-all.R
## Outputs go to output/tables/ and output/figures/.

source(here::here("tables.R"))
source(here::here("figures.R"))

writeLines(capture.output(sessionInfo()), here::here("output", "sessionInfo.txt"))
message("Done. See output/tables/ and output/figures/.")
