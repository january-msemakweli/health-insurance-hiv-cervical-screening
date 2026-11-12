# 09. Effect modification by HIV status. Table 2 of the manuscript.
#
# One adjusted model in each country. Insurance and HIV status are
# combined into four categories. Uninsured women without HIV are the
# reference. The ratio of the two insurance prevalence ratios is the
# multiplicative measure. The relative excess risk due to interaction
# is the additive measure, with a delta-method standard error.
# p-values in this table use a normal reference distribution.

source(file.path("R", "01_setup.R"))
require_packages("survey")

d <- read_analytic()
covariates <- c(
  "age_group", "education", "wealth", "residence",
  "marital", "parity", "media", "distance"
)
d$age_group <- stats::relevel(d$age_group, ref = "30-34")

cell_grid <- data.frame(
  hiv = c("HIV-negative", "HIV-negative", "HIV-positive", "HIV-positive"),
  insurance = c("Uninsured", "Insured", "Uninsured", "Insured"),
  stringsAsFactors = FALSE
)
cell_grid$cell <- paste(cell_grid$insurance, cell_grid$hiv, sep = ", ")
d$cell <- factor(
  paste(d$insured, d$hiv, sep = ", "),
  levels = cell_grid$cell
)
cell_terms <- paste0("cell", cell_grid$cell[-1])
model_f <- stats::reformulate(c("cell", covariates), response = "screened")

wald <- function(est, se) {
  c(
    estimate = exp(est),
    ci_low = exp(est - 1.96 * se),
    ci_high = exp(est + 1.96 * se),
    p_value = 2 * stats::pnorm(-abs(est / se))
  )
}
lin_se <- function(weights, vcov_mat) {
  sqrt(as.numeric(t(weights) %*% vcov_mat %*% weights))
}

cells <- vector("list", length(country_order))
measures <- vector("list", length(country_order))
for (i in seq_along(country_order)) {
  cty <- country_order[[i]]
  dat <- droplevels(d[d$country == cty, , drop = FALSE])
  fit <- survey::svyglm(
    model_f,
    design = design_of(dat),
    family = stats::quasipoisson(link = "log")
  )
  if (!fit$converged || !all(cell_terms %in% names(stats::coef(fit)))) {
    stop("The modification model failed in ", cty, ".", call. = FALSE)
  }
  b <- unname(stats::coef(fit)[cell_terms])
  v <- as.matrix(stats::vcov(fit)[cell_terms, cell_terms])
  # b[1] insurance among women without HIV
  # b[2] HIV among uninsured women
  # b[3] insured and living with HIV, versus uninsured without HIV
  pr_neg <- wald(b[1], sqrt(v[1, 1]))
  pr_hiv <- wald(b[2], sqrt(v[2, 2]))
  pr_both <- wald(b[3], sqrt(v[3, 3]))
  pr_pos <- wald(b[3] - b[2], lin_se(c(0, -1, 1), v))
  ratio <- wald(b[3] - b[1] - b[2], lin_se(c(-1, -1, 1), v))
  reri <- exp(b[3]) - exp(b[1]) - exp(b[2]) + 1
  se_reri <- lin_se(c(-exp(b[1]), -exp(b[2]), exp(b[3])), v)

  vs_reference <- rbind(c(1, NA, NA, NA), pr_neg, pr_hiv, pr_both)
  within <- rbind(NA, pr_neg, NA, pr_pos)
  in_cell <- match(dat$cell, cell_grid$cell)
  cells[[i]] <- data.frame(
    country = cty,
    hiv = cell_grid$hiv,
    insurance = cell_grid$insurance,
    n_screened = tabulate(in_cell[dat$screened == 1L], nbins = 4),
    n_not_screened = tabulate(in_cell[dat$screened == 0L], nbins = 4),
    estimate = unname(vs_reference[, 1]),
    ci_low = unname(vs_reference[, 2]),
    ci_high = unname(vs_reference[, 3]),
    p_value = unname(vs_reference[, 4]),
    pr_within = unname(within[, 1]),
    pr_within_low = unname(within[, 2]),
    pr_within_high = unname(within[, 3]),
    pr_within_p = unname(within[, 4]),
    stringsAsFactors = FALSE
  )
  measures[[i]] <- data.frame(
    country = cty,
    ratio = ratio[["estimate"]],
    ratio_low = ratio[["ci_low"]],
    ratio_high = ratio[["ci_high"]],
    ratio_p = ratio[["p_value"]],
    reri = reri,
    reri_low = reri - 1.96 * se_reri,
    reri_high = reri + 1.96 * se_reri,
    reri_p = 2 * stats::pnorm(-abs(reri / se_reri)),
    stringsAsFactors = FALSE
  )
}
cells <- do.call(rbind, cells)
measures <- do.call(rbind, measures)
rownames(cells) <- NULL

cells_path <- file.path(tab_dir, "effect_modification_cells.csv")
measures_path <- file.path(tab_dir, "effect_modification_measures.csv")
utils::write.csv(cells, cells_path, row.names = FALSE)
utils::write.csv(measures, measures_path, row.names = FALSE)
message("Wrote ", cells_path)
message("Wrote ", measures_path)
print(measures, row.names = FALSE)
