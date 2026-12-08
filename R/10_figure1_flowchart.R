# 10. Appendix flowcharts. One figure per country.
#
# The drawing is python/make_country_flowcharts.py, the same layout as
# the thesis appendix: white boxes, thin black rules, Arial, ages 30-49
# for both HIV groups. Counts come from R/04_participant_flow.R.
# Congo is not included.

source(file.path("R", "01_setup.R"))

counts <- file.path(tab_dir, "country_flow_counts.csv")
if (!file.exists(counts)) {
  stop("Missing ", counts, ". Run R/04_participant_flow.R first.", call. = FALSE)
}

script <- file.path(root, "python", "make_country_flowcharts.py")
py <- Sys.which("python")
if (!nzchar(py)) py <- Sys.which("python3")
if (!nzchar(py)) {
  stop("Python is required for the appendix flowcharts.", call. = FALSE)
}

status <- system2(py, c("-X", "utf8", shQuote(script), shQuote(root)))
if (!identical(status, 0L)) {
  stop("The appendix flowchart script failed.", call. = FALSE)
}
