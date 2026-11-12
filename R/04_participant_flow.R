# 04. Counts behind Figure 1 and the opening of Results.
#
# Interviewed women, women with a negative or positive laboratory result,
# women inside the WHO age window, and the analytic sample.
# Women outside that window are counted as excluded. Insurance is then
# checked and, in these surveys, drops nobody.

source(file.path("R", "01_setup.R"))

d <- read_derived("linked_interviews.rds", "R/02_link_surveys.R")

flow_row <- function(step, mask, country, countries) {
  counts <- vapply(
    countries,
    function(cty) sum(mask & country == cty),
    integer(1)
  )
  out <- data.frame(step = step, total = sum(mask), stringsAsFactors = FALSE)
  for (cty in countries) out[[cty]] <- unname(counts[[cty]])
  out
}

hiv_known <- d$hiv_code %in% c(0, 1)
matched <- !is.na(d$hiv_code)
age_ok <- in_who_window(d$age, d$hiv_code)
aged <- hiv_known & age_ok
insured_known <- d$insured_code %in% c(0, 1)
analytic <- aged & insured_known

steps <- list(
  "Interviewed" = rep(TRUE, nrow(d)),
  "No HIV test record" = !matched,
  "Indeterminate or missing HIV result" = matched & !hiv_known,
  "Negative or positive laboratory HIV result" = hiv_known,
  "Outside the WHO 2021 age window" = hiv_known & !age_ok,
  "Inside the WHO 2021 age window" = aged,
  "Missing health insurance" = aged & !insured_known,
  "Analytic sample" = analytic
)

an <- d[analytic, , drop = FALSE]
hiv_pos <- an$hiv_code == 1
insured <- an$insured_code == 1
splits <- list(
  "HIV-negative" = !hiv_pos,
  "HIV-positive" = hiv_pos,
  "HIV-negative, uninsured" = !hiv_pos & !insured,
  "HIV-negative, insured" = !hiv_pos & insured,
  "HIV-positive, uninsured" = hiv_pos & !insured,
  "HIV-positive, insured" = hiv_pos & insured,
  "Answered don't know on screening" = an$screen_code == 8
)

flow <- rbind(
  do.call(rbind, lapply(names(steps), function(s) {
    flow_row(s, steps[[s]], d$country, country_order)
  })),
  do.call(rbind, lapply(names(splits), function(s) {
    flow_row(s, splits[[s]], an$country, country_order)
  }))
)
rownames(flow) <- NULL

out <- file.path(tab_dir, "participant_flow.csv")
utils::write.csv(flow, out, row.names = FALSE)
message("Wrote ", out)
print(flow, row.names = FALSE)
