# Reproduce the manuscript from the three Demographic and Health Surveys.
#
# From this folder:
#   Rscript run_all.R
#
# Survey files go in data/raw, or set DHS_RAW_DIR to the folder that
# already holds them. See README.md.

args <- commandArgs(trailingOnly = FALSE)
file_arg <- grep("^--file=", args, value = TRUE)
if (length(file_arg) == 1L) {
  script <- normalizePath(sub("^--file=", "", file_arg[[1]]), winslash = "/")
  setwd(dirname(script))
}

steps <- c(
  "R/02_link_surveys.R",
  "R/03_analytic_sample.R",
  "R/04_participant_flow.R",
  "R/05_table1.R",
  "R/06_prevalence.R",
  "R/07_regions.R",
  "R/08_association.R",
  "R/09_effect_modification.R",
  "R/10_figure1_flowchart.R",
  "R/11_figure2_prevalence.R",
  "R/12_figure3_maps.R",
  "R/13_figure4_forest.R"
)

for (step in steps) {
  message("\n======== ", step, " ========")
  source(step, echo = FALSE, local = new.env())
}

message(
  "\nFinished. Tables are in outputs/tables ",
  "and figures are in outputs/figures."
)
