# 09. Table 4. Prevalence ratios, prevalence differences,
# the ratio of prevalence ratios, and the difference of prevalence
# differences. There is no relative excess risk due to interaction.
#
# Model 1 is insurance alone. Model 2 lets the covariate associations
# differ by HIV status. Each country is its own survey design.

source(file.path("R", "01_setup.R"))
require_packages("survey")

d <- read_analytic()

screened_cell <- function(dat, insured_value) {
  sub <- dat[dat$insured == insured_value, , drop = FALSE]
  n_screened <- sum(sub$screened == 1L)
  des <- design_of(droplevels(sub))
  pct <- 100 * as.numeric(survey::svymean(~screened, des, na.rm = TRUE))
  paste0(fmt_int(n_screened), " (", sprintf("%.1f", pct), ")")
}

one_country <- function(dat, country_name) {
  slices <- list(
    "All women" = dat,
    "WLHIV" = dat[dat$hiv == "HIV-positive", , drop = FALSE],
    "WWHIV" = dat[dat$hiv == "HIV-negative", , drop = FALSE]
  )
  rows <- lapply(names(slices), function(nm) {
    sl <- slices[[nm]]
    pr1 <- fit_term(sl, FALSE, stats::quasipoisson(link = "log"), "ins")
    pr2 <- fit_term(sl, TRUE, stats::quasipoisson(link = "log"), "ins")
    pd1 <- fit_term(sl, FALSE, stats::gaussian(), "ins")
    pd2 <- fit_term(sl, TRUE, stats::gaussian(), "ins")
    data.frame(
      country = country_name,
      row = nm,
      insured = screened_cell(sl, "Insured"),
      uninsured = screened_cell(sl, "Uninsured"),
      pr_model1 = fmt_ratio(pr1$b, pr1$se),
      pr_model2 = fmt_ratio(pr2$b, pr2$se),
      pd_model1 = fmt_pd(pd1$b, pd1$se),
      pd_model2 = fmt_pd(pd2$b, pd2$se),
      stringsAsFactors = FALSE
    )
  })
  rpr1 <- fit_term(dat, FALSE, stats::quasipoisson(link = "log"), "ins:hiv_pos")
  rpr2 <- fit_term(dat, TRUE, stats::quasipoisson(link = "log"), "ins:hiv_pos")
  dpd1 <- fit_term(dat, FALSE, stats::gaussian(), "ins:hiv_pos")
  dpd2 <- fit_term(dat, TRUE, stats::gaussian(), "ins:hiv_pos")
  extra <- rbind(
    data.frame(
      country = country_name,
      row = "Ratio of prevalence ratios (95% CI)",
      insured = "",
      uninsured = "",
      pr_model1 = fmt_ratio(rpr1$b, rpr1$se),
      pr_model2 = fmt_ratio(rpr2$b, rpr2$se),
      pd_model1 = "",
      pd_model2 = "",
      stringsAsFactors = FALSE
    ),
    data.frame(
      country = country_name,
      row = "Difference of prevalence differences (95% CI)",
      insured = "",
      uninsured = "",
      pr_model1 = "",
      pr_model2 = "",
      pd_model1 = fmt_pd(dpd1$b, dpd1$se),
      pd_model2 = fmt_pd(dpd2$b, dpd2$se),
      stringsAsFactors = FALSE
    )
  )
  rbind(do.call(rbind, rows), extra)
}

results <- do.call(rbind, lapply(country_order, function(cty) {
  message("Table 4: ", cty)
  one_country(d[d$country == cty, , drop = FALSE], cty)
}))
rownames(results) <- NULL

out <- file.path(tab_dir, "table4_pr_pd_emm.csv")
utils::write.csv(results, out, row.names = FALSE, na = "")
message("Wrote ", out)

# These strings are the cells printed in the thesis Table 4.
thesis <- utils::read.csv(
  text = paste(
    "country,row,insured,uninsured,pr_model1,pr_model2,pd_model1,pd_model2",
    "Zambia,All women,386 (58.1),\"1,883 (39.5)\",1.47 (1.35-1.60),1.17 (1.05-1.31),18.5 (14.0 to 23.0),8.6 (2.5 to 14.6)",
    "Zambia,WLHIV,91 (76.0),713 (75.5),1.01 (0.90-1.13),1.02 (0.90-1.15),0.5 (-8.1 to 9.2),1.4 (-8.4 to 11.2)",
    "Zambia,WWHIV,295 (54.2),\"1,170 (30.4)\",1.78 (1.60-1.98),1.31 (1.14-1.51),23.8 (18.7 to 28.9),12.7 (6.0 to 19.4)",
    "Zambia,Ratio of prevalence ratios (95% CI),,,0.56 (0.48-0.66),0.78 (0.64-0.94),,",
    "Zambia,Difference of prevalence differences (95% CI),,,,,-23.3 (-33.4 to -13.1),-11.3 (-22.9 to 0.4)",
    "Ethiopia,All women,246 (8.6),333 (8.5),1.00 (0.75-1.33),1.34 (1.03-1.75),0.0 (-2.4 to 2.5),2.4 (0.2 to 4.7)",
    "Ethiopia,WLHIV,26 (47.2),48 (70.1),0.67 (0.47-0.97),0.70 (0.51-0.97),-22.9 (-42.6 to -3.2),-14.8 (-30.2 to 0.5)",
    "Ethiopia,WWHIV,220 (8.0),285 (7.6),1.06 (0.77-1.44),1.39 (1.04-1.86),0.4 (-2.0 to 2.9),2.5 (0.2 to 4.7)",
    "Ethiopia,Ratio of prevalence ratios (95% CI),,,0.64 (0.36-1.12),0.51 (0.32-0.80),,",
    "Ethiopia,Difference of prevalence differences (95% CI),,,,,-23.3 (-46.5 to -0.1),-17.3 (-33.2 to -1.4)",
    "Rwanda,All women,939 (32.4),100 (23.6),1.37 (1.12-1.69),1.29 (1.05-1.58),8.8 (3.9 to 13.8),6.9 (1.8 to 12.0)",
    "Rwanda,WLHIV,67 (51.3),10 (37.1),1.38 (0.75-2.54),1.44 (0.82-2.54),14.2 (-9.2 to 37.7),15.4 (-6.8 to 37.5)",
    "Rwanda,WWHIV,872 (31.5),90 (22.8),1.38 (1.12-1.71),1.27 (1.03-1.58),8.8 (3.7 to 13.8),6.3 (1.2 to 11.5)",
    "Rwanda,Ratio of prevalence ratios (95% CI),,,1.00 (0.53-1.88),1.13 (0.62-2.06),,",
    "Rwanda,Difference of prevalence differences (95% CI),,,,,5.5 (-18.3 to 29.3),9.1 (-13.3 to 31.4)",
    sep = "\n"
  ),
  stringsAsFactors = FALSE,
  check.names = FALSE,
  na.strings = NULL
)
thesis[is.na(thesis)] <- ""
cols <- c("insured", "uninsured", "pr_model1", "pr_model2", "pd_model1", "pd_model2")
for (i in seq_len(nrow(thesis))) {
  hit <- results$country == thesis$country[i] & results$row == thesis$row[i]
  if (sum(hit) != 1L) {
    stop("Missing Table 4 row: ", thesis$country[i], " ", thesis$row[i], call. = FALSE)
  }
  for (col in cols) {
    if (!identical(results[[col]][hit], thesis[[col]][i])) {
      stop(
        "Table 4 mismatch for ", thesis$country[i], " / ", thesis$row[i],
        " / ", col, ": got ", results[[col]][hit],
        call. = FALSE
      )
    }
  }
}
print(results, row.names = FALSE, right = FALSE)
