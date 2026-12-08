# 08. Insurance and screening among all women.
#
# Model 1 is insurance alone. Model 2 adds the covariates.
# Prevalence ratios use a modified Poisson model. Prevalence
# differences, in percentage points, use a linear model.
# The full Table 4, including HIV strata, is written by R/09.

source(file.path("R", "01_setup.R"))
require_packages("survey")

d <- read_analytic()
rows <- vector("list", length(country_order))
for (i in seq_along(country_order)) {
  cty <- country_order[[i]]
  dat <- d[d$country == cty, , drop = FALSE]
  pr1 <- fit_term(dat, FALSE, stats::quasipoisson(link = "log"), "ins")
  pr2 <- fit_term(dat, TRUE, stats::quasipoisson(link = "log"), "ins")
  pd1 <- fit_term(dat, FALSE, stats::gaussian(), "ins")
  pd2 <- fit_term(dat, TRUE, stats::gaussian(), "ins")
  rows[[i]] <- data.frame(
    country = cty,
    n = nrow(dat),
    pr_model1 = fmt_ratio(pr1$b, pr1$se),
    pr_model2 = fmt_ratio(pr2$b, pr2$se),
    pd_model1 = fmt_pd(pd1$b, pd1$se),
    pd_model2 = fmt_pd(pd2$b, pd2$se),
    stringsAsFactors = FALSE
  )
}

association <- do.call(rbind, rows)
out <- file.path(tab_dir, "insurance_association.csv")
utils::write.csv(association, out, row.names = FALSE)
message("Wrote ", out)
print(association, row.names = FALSE)
