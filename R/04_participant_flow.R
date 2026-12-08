# 04. Counts behind Figure 1 and the opening of Results.
#
# Interviewed women, women with a negative or positive laboratory result,
# women aged 30-49 years, and the analytic sample.
# Insurance is then checked and, in these surveys, drops nobody.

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
age_ok <- ages_30_49(d$age, d$hiv_code)
aged <- hiv_known & age_ok
insured_known <- d$insured_code %in% c(0, 1)
analytic <- aged & insured_known

steps <- list(
  "Interviewed" = rep(TRUE, nrow(d)),
  "No HIV test record" = !matched,
  "Indeterminate or missing HIV result" = matched & !hiv_known,
  "Negative or positive laboratory HIV result" = hiv_known,
  "Age outside 30-49 years" = hiv_known & !age_ok,
  "Ages 30-49 years" = aged,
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

n_of <- function(step, column) {
  hit <- flow[flow$step == step, column]
  if (length(hit) != 1L) stop("Missing flow step: ", step, call. = FALSE)
  as.integer(hit)
}
counts <- data.frame(
  country = country_order,
  year = surveys$survey_year[match(country_order, surveys$country)],
  n_ir = vapply(country_order, function(cty) n_of("Interviewed", cty), integer(1)),
  n_tested = vapply(country_order, function(cty) {
    n_of("Negative or positive laboratory HIV result", cty)
  }, integer(1)),
  n_hiv_missing = vapply(country_order, function(cty) {
    n_of("No HIV test record", cty) +
      n_of("Indeterminate or missing HIV result", cty)
  }, integer(1)),
  n_age_out = vapply(country_order, function(cty) n_of("Age outside 30-49 years", cty), integer(1)),
  n_aged = vapply(country_order, function(cty) n_of("Ages 30-49 years", cty), integer(1)),
  n_analytic = vapply(country_order, function(cty) n_of("Analytic sample", cty), integer(1)),
  n_neg = vapply(country_order, function(cty) n_of("HIV-negative", cty), integer(1)),
  n_pos = vapply(country_order, function(cty) n_of("HIV-positive", cty), integer(1)),
  stringsAsFactors = FALSE
)
expected <- data.frame(
  country = c("Ethiopia", "Zambia", "Rwanda"),
  n_ir = c(21395L, 13951L, 14283L),
  n_tested = c(13760L, 13443L, 7125L),
  n_hiv_missing = c(7635L, 508L, 7158L),
  n_age_out = c(8113L, 7842L, 3707L),
  n_aged = c(5647L, 5601L, 3418L),
  n_analytic = c(5647L, 5601L, 3418L),
  n_neg = c(5504L, 4538L, 3258L),
  n_pos = c(143L, 1063L, 160L),
  stringsAsFactors = FALSE
)
for (cty in expected$country) {
  got <- counts[counts$country == cty, names(expected)]
  want <- expected[expected$country == cty, ]
  if (!isTRUE(all.equal(got, want, check.attributes = FALSE))) {
    stop("Participant-flow counts for ", cty, " do not match the thesis.", call. = FALSE)
  }
}
counts_out <- file.path(tab_dir, "country_flow_counts.csv")
utils::write.csv(counts, counts_out, row.names = FALSE)
message("Wrote ", counts_out)
print(flow, row.names = FALSE)
