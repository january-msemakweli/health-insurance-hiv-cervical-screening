# 08. Insurance and screening. Crude and adjusted prevalence ratios.
#
# Manuscript section 2.4 and Results 3.4. Modified Poisson regression,
# fit separately in each country. The crude model contains insurance
# alone. The adjusted model adds the covariates from section 2.3.
# HIV status is not a covariate in this model.
# Confidence intervals are exp(estimate plus or minus 1.96 design-based
# standard errors) on the log scale. The p-value uses the survey t
# statistic from the model summary.

source(file.path("R", "01_setup.R"))
require_packages("survey")

d <- read_analytic()
covariates <- c(
  "age_group", "education", "wealth", "residence",
  "marital", "parity", "media", "distance"
)
# The reference age band is 30-34. The insurance coefficient does not
# depend on which band is the reference.
d$age_group <- stats::relevel(d$age_group, ref = "30-34")

crude_f <- screened ~ insured
adj_f <- stats::reformulate(c("insured", covariates), response = "screened")

pr_of <- function(fit) {
  term <- "insuredInsured"
  b <- unname(stats::coef(fit)[[term]])
  se <- sqrt(stats::vcov(fit)[term, term])
  c(
    estimate = exp(b),
    ci_low = exp(b - 1.96 * se),
    ci_high = exp(b + 1.96 * se),
    p_value = summary(fit)$coefficients[term, "Pr(>|t|)"]
  )
}

fit_pr <- function(formula, design) {
  fit <- survey::svyglm(
    formula,
    design = design,
    family = stats::quasipoisson(link = "log")
  )
  if (!fit$converged || any(!is.finite(stats::coef(fit)))) {
    stop("A model did not converge.", call. = FALSE)
  }
  pr_of(fit)
}

rows <- vector("list", length(country_order))
for (i in seq_along(country_order)) {
  cty <- country_order[[i]]
  dat <- droplevels(d[d$country == cty, , drop = FALSE])
  des <- design_of(dat)
  cr <- fit_pr(crude_f, des)
  ad <- fit_pr(adj_f, des)
  rows[[i]] <- data.frame(
    country = cty,
    n = nrow(dat),
    n_insured = sum(dat$insured == "Insured"),
    cpr = cr[["estimate"]],
    cpr_low = cr[["ci_low"]],
    cpr_high = cr[["ci_high"]],
    cpr_p = cr[["p_value"]],
    apr = ad[["estimate"]],
    apr_low = ad[["ci_low"]],
    apr_high = ad[["ci_high"]],
    apr_p = ad[["p_value"]],
    stringsAsFactors = FALSE
  )
}

association <- do.call(rbind, rows)
out <- file.path(tab_dir, "insurance_association.csv")
utils::write.csv(association, out, row.names = FALSE)
message("Wrote ", out)
print(association, row.names = FALSE)
