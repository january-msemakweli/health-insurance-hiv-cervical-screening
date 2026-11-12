# 06. Survey-weighted prevalence of lifetime screening.
#
# Manuscript section 2.4 and Results 3.2. Each country on its own.
# Confidence intervals are on the logit scale.

source(file.path("R", "01_setup.R"))
require_packages("survey")

d <- read_analytic()
des <- design_of(d)

one_cell <- function(des_sub, country, hiv, insurance) {
  est <- survey::svyciprop(
    ~I(screened == 1),
    des_sub,
    method = "logit",
    level = 0.95
  )
  ci <- attr(est, "ci")
  data.frame(
    country = country,
    hiv = hiv,
    insurance = insurance,
    n = nrow(des_sub$variables),
    n_screened = sum(des_sub$variables$screened == 1L),
    prevalence = 100 * as.numeric(est),
    ci_low = 100 * ci[[1]],
    ci_high = 100 * ci[[2]],
    stringsAsFactors = FALSE
  )
}

# Country total, by HIV status, by insurance, then HIV by insurance.
cells <- rbind(
  expand.grid(
    hiv = "All", insurance = "All", country = country_order,
    stringsAsFactors = FALSE
  ),
  expand.grid(
    hiv = levels(d$hiv), insurance = "All", country = country_order,
    stringsAsFactors = FALSE
  ),
  expand.grid(
    hiv = "All", insurance = levels(d$insured), country = country_order,
    stringsAsFactors = FALSE
  ),
  expand.grid(
    insurance = levels(d$insured), hiv = levels(d$hiv),
    country = country_order,
    stringsAsFactors = FALSE
  )[, c("hiv", "insurance", "country")]
)

rows <- vector("list", nrow(cells))
for (i in seq_len(nrow(cells))) {
  cty <- cells$country[i]
  hv <- cells$hiv[i]
  ins <- cells$insurance[i]
  keep <- d$country == cty &
    (hv == "All" | d$hiv == hv) &
    (ins == "All" | d$insured == ins)
  rows[[i]] <- one_cell(des[keep, ], cty, hv, ins)
}

prevalence <- do.call(rbind, rows)
rownames(prevalence) <- NULL
out <- file.path(tab_dir, "screening_prevalence.csv")
utils::write.csv(prevalence, out, row.names = FALSE)
message("Wrote ", out)
totals <- prevalence$hiv == "All" & prevalence$insurance == "All"
print(prevalence[totals, ], row.names = FALSE)
