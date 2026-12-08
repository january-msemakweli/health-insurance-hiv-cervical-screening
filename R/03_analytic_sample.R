# 03. Analytic sample and the variables named in the methods.
#
# Manuscript sections 2.2 and 2.3.
# Laboratory HIV result, negative or positive.
# Ages 30-49 years for women living with HIV and women without HIV.
# Screening: yes stays yes. No and don't know are not screened.
# Insurance is coverage at the interview.
# Covariates are the block in section 2.3. The manuscript says they
# were fully observed, so this step stops if any of them is missing.

source(file.path("R", "01_setup.R"))

d <- read_derived("linked_interviews.rds", "R/02_link_surveys.R")

hiv_known <- d$hiv_code %in% c(0, 1)
age_ok <- ages_30_49(d$age, d$hiv_code)
eligible <- hiv_known & age_ok

if (any(eligible & !(d$insured_code %in% c(0, 1)))) {
  stop(
    "An eligible woman is missing health insurance. ",
    "The manuscript says no eligible woman was missing insurance.",
    call. = FALSE
  )
}

# Map DHS codes to labels. Codes not listed become missing.
recode <- function(x, codes, labels, levels = unique(labels)) {
  factor(labels[match(x, codes)], levels = levels)
}

a <- d[eligible, , drop = FALSE]
a$hiv <- recode(a$hiv_code, c(0, 1), c("HIV-negative", "HIV-positive"))
a$insured <- recode(a$insured_code, c(0, 1), c("Uninsured", "Insured"))
if (any(!a$screen_code %in% c(0, 1, 8))) {
  stop("Screening has a code other than yes, no, or don't know.", call. = FALSE)
}
a$screened <- as.integer(a$screen_code == 1)
a$dont_know <- as.integer(a$screen_code == 8)

a$age_group <- cut(
  a$age,
  breaks = c(29, 34, 39, 44, 49),
  labels = c("30-34", "35-39", "40-44", "45-49"),
  right = TRUE
)
a$residence <- recode(
  a$residence_code, c(1, 2), c("Urban", "Rural"),
  levels = c("Rural", "Urban")
)
a$education <- recode(
  a$education_code, 0:3, c("None", "Primary", "Secondary", "Higher")
)
a$wealth <- recode(
  a$wealth_code, 1:5, c("Poorest", "Poorer", "Middle", "Richer", "Richest")
)
a$marital <- recode(
  a$marital_code,
  c(1, 2, 0, 3, 4, 5),
  c(rep("Married or in union", 2), rep("Not married or in union", 4)),
  levels = c("Not married or in union", "Married or in union")
)
a$parity <- cut(
  a$births,
  breaks = c(-Inf, 0, 2, 4, Inf),
  labels = c("0", "1-2", "3-4", "5+"),
  right = TRUE
)
# At least weekly: DHS codes 2 (at least once a week) and 3 (almost every
# day). Less than weekly (code 1) is not weekly contact. A missing item is
# not counted as weekly contact.
weekly <- a$news_code %in% c(2, 3) |
  a$radio_code %in% c(2, 3) |
  a$tv_code %in% c(2, 3)
a$media <- factor(
  ifelse(weekly, "Any weekly newspaper, radio, or television", "No weekly media"),
  levels = c("No weekly media", "Any weekly newspaper, radio, or television")
)
a$distance <- recode(
  a$distance_code, c(1, 2), c("Big problem", "Not a big problem"),
  levels = c("Not a big problem", "Big problem")
)

covariates <- c(
  "age_group", "education", "wealth", "residence",
  "marital", "parity", "media", "distance"
)
if (!all(stats::complete.cases(a[, covariates, drop = FALSE]))) {
  stop(
    "A covariate is missing in the analytic sample. ",
    "The manuscript says these covariates were fully observed.",
    call. = FALSE
  )
}
if (any(is.na(a$hiv_weight) | a$hiv_weight <= 0)) {
  stop("The HIV sampling weight is missing or not positive.", call. = FALSE)
}

# DHS stores the HIV weight as an integer with six implied decimals.
a$weight <- a$hiv_weight / 1e6
a$ins <- as.integer(a$insured == "Insured")
a$hiv_pos <- as.integer(a$hiv == "HIV-positive")
a$psu <- paste(a$country_code, a$cluster, sep = "_")
a$stratum_id <- paste(a$country_code, a$stratum, sep = "_")
a$country <- factor(a$country, levels = country_order)

keep <- c(
  "country", "country_code", "survey_year", "age", "age_group",
  "hiv", "insured", "screened", "dont_know",
  "residence", "education", "wealth", "marital", "parity", "media",
  "distance", "cluster", "stratum", "weight", "ins", "hiv_pos",
  "psu", "stratum_id"
)
a <- a[, keep, drop = FALSE]
rownames(a) <- NULL

if (nrow(a) != 14666L) {
  stop("Analytic sample is ", nrow(a), ", not 14,666.", call. = FALSE)
}
if (any(a$age < 30 | a$age > 49)) {
  stop("A woman outside ages 30-49 remained in the sample.", call. = FALSE)
}

out <- file.path(derived_dir, "analytic_sample.rds")
saveRDS(a, out)
message("Wrote ", out, " (N = ", format(nrow(a), big.mark = ","), ")")
for (cty in country_order) {
  n <- sum(a$country == cty)
  n_pos <- sum(a$country == cty & a$hiv == "HIV-positive")
  message(
    "  ", cty, ": ", format(n, big.mark = ","), " women, ",
    n_pos, " living with HIV"
  )
}
