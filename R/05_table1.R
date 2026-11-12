# 05. Table 1. Insured and uninsured women, within each country.
#
# Unweighted counts, survey-weighted percentages, and a signed
# standardized mean difference (insured minus uninsured). Age is the
# survey-weighted mean and the survey standard deviation.
# A positive difference means the level, or the mean, is higher
# among insured women.

source(file.path("R", "01_setup.R"))
require_packages("survey")

d <- read_analytic()

wmean <- function(x, w) sum(w * x) / sum(w)
wvar <- function(x, w) {
  m <- wmean(x, w)
  sum(w * (x - m)^2) / sum(w)
}
signed_smd <- function(x, insured, w) {
  ok <- !is.na(x) & is.finite(w) & w > 0
  x <- x[ok]
  insured <- insured[ok]
  w <- w[ok]
  m1 <- wmean(x[insured], w[insured])
  m0 <- wmean(x[!insured], w[!insured])
  v1 <- wvar(x[insured], w[insured])
  v0 <- wvar(x[!insured], w[!insured])
  den <- sqrt((v1 + v0) / 2)
  if (!is.finite(den) || den < 1e-12) {
    if (is.finite(m1) && is.finite(m0) && abs(m1 - m0) < 1e-8) return(0)
    return(NA_real_)
  }
  (m1 - m0) / den
}

table_row <- function(country, characteristic, level, ins, un, smd) {
  data.frame(
    country = country,
    characteristic = characteristic,
    level = level,
    n_insured = ins[["n"]],
    stat_insured = ins[["stat"]],
    sd_insured = ins[["sd"]],
    n_uninsured = un[["n"]],
    stat_uninsured = un[["stat"]],
    sd_uninsured = un[["sd"]],
    smd = smd,
    stringsAsFactors = FALSE
  )
}

characteristics <- c(
  hiv = "HIV status",
  age_group = "Age group, years",
  residence = "Residence",
  education = "Education",
  wealth = "Wealth quintile",
  marital = "Marital status",
  parity = "Children ever born",
  media = "Weekly media exposure",
  distance = "Distance to a health facility",
  screened_lab = "Cervical cancer screening"
)
d$screened_lab <- factor(
  ifelse(d$screened == 1, "Screened", "Not screened"),
  levels = c("Not screened", "Screened")
)

rows <- list()
for (cty in table1_order) {
  sub <- d[d$country == cty, , drop = FALSE]
  insured <- sub$insured == "Insured"
  w_ins <- sub$weight[insured]
  w_un <- sub$weight[!insured]

  rows[[length(rows) + 1L]] <- table_row(
    cty, "N", "Unweighted",
    c(n = sum(insured), stat = NA, sd = NA),
    c(n = sum(!insured), stat = NA, sd = NA),
    NA
  )

  des_ins <- design_of(sub[insured, , drop = FALSE])
  des_un <- design_of(sub[!insured, , drop = FALSE])
  rows[[length(rows) + 1L]] <- table_row(
    cty, "Age, years", "Mean (SD)",
    c(
      n = sum(insured),
      stat = as.numeric(survey::svymean(~age, des_ins)),
      sd = sqrt(as.numeric(survey::svyvar(~age, des_ins)))
    ),
    c(
      n = sum(!insured),
      stat = as.numeric(survey::svymean(~age, des_un)),
      sd = sqrt(as.numeric(survey::svyvar(~age, des_un)))
    ),
    signed_smd(sub$age, insured, sub$weight)
  )

  for (var in names(characteristics)) {
    x <- sub[[var]]
    for (lv in levels(x)) {
      ind <- as.numeric(x == lv)
      rows[[length(rows) + 1L]] <- table_row(
        cty, characteristics[[var]], lv,
        c(
          n = sum(x == lv & insured),
          stat = 100 * sum(w_ins * ind[insured]) / sum(w_ins),
          sd = NA
        ),
        c(
          n = sum(x == lv & !insured),
          stat = 100 * sum(w_un * ind[!insured]) / sum(w_un),
          sd = NA
        ),
        signed_smd(ind, insured, sub$weight)
      )
    }
  }
}

table1 <- do.call(rbind, rows)
rownames(table1) <- NULL
out <- file.path(tab_dir, "table1_by_insurance.csv")
utils::write.csv(table1, out, row.names = FALSE)
message("Wrote ", out)
shown <- c("Age, years", "Residence", "HIV status")
print(table1[table1$characteristic %in% shown, ], row.names = FALSE)
