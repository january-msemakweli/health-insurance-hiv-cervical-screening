# 06. Survey-weighted prevalence of lifetime screening.
#
# Results section 3.2 and Figure 1. Each country is its own survey design.
# Confidence intervals are on the logit scale.

source(file.path("R", "01_setup.R"))
require_packages("survey")

d <- read_analytic()

one_cell <- function(dat, country, hiv, insurance) {
  des <- design_of(droplevels(dat))
  est <- survey::svyciprop(
    ~I(screened == 1),
    des,
    method = "logit",
    level = 0.95
  )
  ci <- stats::confint(est)
  data.frame(
    country = country,
    hiv = hiv,
    insurance = insurance,
    n = nrow(dat),
    n_screened = sum(dat$screened == 1L),
    prevalence = 100 * as.numeric(est),
    ci_low = 100 * ci[1],
    ci_high = 100 * ci[2],
    stringsAsFactors = FALSE
  )
}

rows <- list()
k <- 1L
for (cty in country_order) {
  base <- d[d$country == cty, , drop = FALSE]
  slices <- list(
    list(hiv = "All", insurance = "All", dat = base),
    list(hiv = "HIV-negative", insurance = "All", dat = base[base$hiv == "HIV-negative", , drop = FALSE]),
    list(hiv = "HIV-positive", insurance = "All", dat = base[base$hiv == "HIV-positive", , drop = FALSE]),
    list(hiv = "All", insurance = "Uninsured", dat = base[base$insured == "Uninsured", , drop = FALSE]),
    list(hiv = "All", insurance = "Insured", dat = base[base$insured == "Insured", , drop = FALSE])
  )
  for (hiv_lab in c("HIV-negative", "HIV-positive")) {
    for (ins_lab in c("Uninsured", "Insured")) {
      slices[[length(slices) + 1L]] <- list(
        hiv = hiv_lab,
        insurance = ins_lab,
        dat = base[base$hiv == hiv_lab & base$insured == ins_lab, , drop = FALSE]
      )
    }
  }
  for (sl in slices) {
    rows[[k]] <- one_cell(sl$dat, cty, sl$hiv, sl$insurance)
    k <- k + 1L
  }
}

prevalence <- do.call(rbind, rows)
rownames(prevalence) <- NULL
out <- file.path(tab_dir, "screening_prevalence.csv")
utils::write.csv(prevalence, out, row.names = FALSE)
message("Wrote ", out)

totals <- prevalence[prevalence$hiv == "All" & prevalence$insurance == "All", ]
labels <- sprintf(
  "%.1f (%.1f-%.1f)",
  totals$prevalence, totals$ci_low, totals$ci_high
)
expected <- c(
  Ethiopia = "8.6 (7.3-10.1)",
  Zambia = "42.0 (40.3-43.7)",
  Rwanda = "31.3 (29.5-33.1)"
)
got <- stats::setNames(labels, totals$country)
if (!identical(got[names(expected)], expected)) {
  stop("Country screening prevalence does not match Figure 1.", call. = FALSE)
}
print(totals, row.names = FALSE)
