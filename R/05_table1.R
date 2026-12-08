# 05. Tables 1 to 3. Characteristics, one table per country.
#
# Columns are Overall, women living with HIV, and women without HIV.
# Each of those is split into insured and uninsured.
# Counts are unweighted. Percentages and the age mean are survey-weighted.
# There is no standardized mean difference.

source(file.path("R", "01_setup.R"))
require_packages("survey")

d <- read_analytic()

fmt_n_pct <- function(n, pct) {
  paste0(fmt_int(n), " (", sprintf("%.1f", pct), ")")
}
fmt_mean_sd <- function(m, s) {
  paste0(sprintf("%.2f", m), " (", sprintf("%.2f", s), ")")
}

wt_pct <- function(design, varname, levs) {
  x <- design$variables[[varname]]
  ok <- !is.na(x)
  if (any(!ok)) design <- subset(design, ok)
  tab <- survey::svytable(stats::as.formula(paste0("~", varname)), design)
  pct <- 100 * prop.table(tab)
  out <- stats::setNames(rep(NA_real_, length(levs)), levs)
  hit <- intersect(levs, names(pct))
  out[hit] <- as.numeric(pct[hit])
  out
}

wt_mean_sd <- function(design) {
  m <- as.numeric(survey::svymean(~age, design, na.rm = TRUE))
  v <- as.numeric(survey::svyvar(~age, design, na.rm = TRUE))
  c(mean = m, sd = sqrt(v))
}

arm_specs <- c(
  overall_insured = "Overall | Insured",
  overall_uninsured = "Overall | Uninsured",
  wlhiv_insured = "WLHIV | Insured",
  wlhiv_uninsured = "WLHIV | Uninsured",
  wwhiv_insured = "WWHIV | Insured",
  wwhiv_uninsured = "WWHIV | Uninsured"
)

one_table <- function(dat, country_name) {
  des <- design_of(droplevels(dat))
  arms <- list(
    overall_insured = subset(des, insured == "Insured"),
    overall_uninsured = subset(des, insured == "Uninsured"),
    wlhiv_insured = subset(des, hiv == "HIV-positive" & insured == "Insured"),
    wlhiv_uninsured = subset(des, hiv == "HIV-positive" & insured == "Uninsured"),
    wwhiv_insured = subset(des, hiv == "HIV-negative" & insured == "Insured"),
    wwhiv_uninsured = subset(des, hiv == "HIV-negative" & insured == "Uninsured")
  )
  blocks <- list(
    list("Age group, years", "age_group", levels(dat$age_group)),
    list("Residence", "residence", levels(dat$residence)),
    list("Education", "education", levels(dat$education)),
    list("Wealth quintile", "wealth", levels(dat$wealth)),
    list("Marital status", "marital", levels(dat$marital)),
    list("Children ever born", "parity", levels(dat$parity)),
    list("Weekly media exposure", "media", levels(dat$media)),
    list("Distance to a health facility", "distance", levels(dat$distance))
  )
  rows <- list()
  n_disp <- vapply(arms, function(a) fmt_int(nrow(a$variables)), character(1))
  rows[[1]] <- data.frame(
    country = country_name,
    characteristic = "N (unweighted)",
    level = "",
    t(n_disp),
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
  names(rows[[1]]) <- c("country", "characteristic", "level", unname(arm_specs))

  age_disp <- vapply(arms, function(a) {
    ms <- wt_mean_sd(a)
    fmt_mean_sd(ms["mean"], ms["sd"])
  }, character(1))
  rows[[2]] <- data.frame(
    country = country_name,
    characteristic = "Age, years, mean (SD)",
    level = "Mean (SD)",
    t(age_disp),
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
  names(rows[[2]]) <- names(rows[[1]])

  for (block in blocks) {
    pcts <- lapply(arms, function(a) wt_pct(a, block[[2]], block[[3]]))
    for (lv in block[[3]]) {
      disp <- vapply(names(arms), function(nm) {
        n_lv <- sum(arms[[nm]]$variables[[block[[2]]]] == lv, na.rm = TRUE)
        fmt_n_pct(n_lv, pcts[[nm]][[lv]])
      }, character(1))
      rows[[length(rows) + 1L]] <- data.frame(
        country = country_name,
        characteristic = block[[1]],
        level = lv,
        t(disp),
        stringsAsFactors = FALSE,
        check.names = FALSE
      )
      names(rows[[length(rows)]]) <- names(rows[[1]])
    }
  }
  do.call(rbind, rows)
}

expected_n <- list(
  Ethiopia = c(
    "Overall | Insured" = "2,240",
    "Overall | Uninsured" = "3,407",
    "WLHIV | Insured" = "59",
    "WLHIV | Uninsured" = "84",
    "WWHIV | Insured" = "2,181",
    "WWHIV | Uninsured" = "3,323"
  ),
  Zambia = c(
    "Overall | Insured" = "660",
    "Overall | Uninsured" = "4,941",
    "WLHIV | Insured" = "117",
    "WLHIV | Uninsured" = "946",
    "WWHIV | Insured" = "543",
    "WWHIV | Uninsured" = "3,995"
  ),
  Rwanda = c(
    "Overall | Insured" = "2,986",
    "Overall | Uninsured" = "432",
    "WLHIV | Insured" = "134",
    "WLHIV | Uninsured" = "26",
    "WWHIV | Insured" = "2,852",
    "WWHIV | Uninsured" = "406"
  )
)

file_of <- c(
  Ethiopia = "table1_ethiopia.csv",
  Zambia = "table2_zambia.csv",
  Rwanda = "table3_rwanda.csv"
)

pieces <- vector("list", length(country_order))
for (i in seq_along(country_order)) {
  cty <- country_order[[i]]
  message("Characteristics: ", cty)
  tab <- one_table(d[d$country == cty, , drop = FALSE], cty)
  n_row <- tab[tab$characteristic == "N (unweighted)", unname(arm_specs)]
  want <- expected_n[[cty]]
  got <- unlist(n_row[1, names(want)])
  if (!identical(unname(got), unname(want))) {
    stop("Table N for ", cty, " does not match the thesis.", call. = FALSE)
  }
  path <- file.path(tab_dir, file_of[[cty]])
  utils::write.csv(tab, path, row.names = FALSE, na = "")
  message("Wrote ", path)
  pieces[[i]] <- tab
}

combined <- do.call(rbind, pieces)
rownames(combined) <- NULL
combined_path <- file.path(tab_dir, "characteristics_by_country.csv")
utils::write.csv(combined, combined_path, row.names = FALSE, na = "")
message("Wrote ", combined_path)
