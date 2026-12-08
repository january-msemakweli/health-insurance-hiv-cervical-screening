# Setup for the public reproducible code.
#
# The manuscript names the surveys, the age rule, the weight, and the
# models in words. This file is where those words are tied to file names,
# DHS item numbers, and the survey-package options used to produce the
# reported estimates. Later scripts source this file and then do one step.

find_release_root <- function(start = getwd()) {
  d <- normalizePath(start, winslash = "/", mustWork = TRUE)
  for (i in seq_len(6)) {
    has_runner <- file.exists(file.path(d, "run_all.R"))
    has_setup <- file.exists(file.path(d, "R", "01_setup.R"))
    if (has_runner && has_setup) {
      return(d)
    }
    parent <- dirname(d)
    if (identical(parent, d)) break
    d <- parent
  }
  stop(
    "Set the working directory to the Public Release folder, ",
    "the one that contains run_all.R.",
    call. = FALSE
  )
}

require_packages <- function(pkgs) {
  missing <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
  if (length(missing)) {
    stop(
      "Install these R packages, then run again:\n  install.packages(c(\"",
      paste(missing, collapse = "\", \""),
      "\"))",
      call. = FALSE
    )
  }
  invisible(TRUE)
}

root <- find_release_root()

env_raw <- Sys.getenv("DHS_RAW_DIR", unset = "")
raw_dir <- if (nzchar(env_raw)) {
  normalizePath(env_raw, winslash = "/", mustWork = TRUE)
} else {
  file.path(root, "data", "raw")
}

derived_dir <- file.path(root, "data", "derived")
boundary_dir <- file.path(root, "data", "boundaries")
tab_dir <- file.path(root, "outputs", "tables")
fig_dir <- file.path(root, "outputs", "figures")
dir.create(derived_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(boundary_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(tab_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(fig_dir, recursive = TRUE, showWarnings = FALSE)

# Ethiopia 2024, Zambia 2024, Rwanda 2025.
# IR is the women's interview. AR is the HIV test. GE is the cluster
# geography file used to name and draw subnational regions.
surveys <- data.frame(
  country = c("Ethiopia", "Zambia", "Rwanda"),
  country_code = c("ET", "ZM", "RW"),
  iso3 = c("ETH", "ZMB", "RWA"),
  survey_year = c(2024L, 2024L, 2025L),
  ir_stem = c("ETIR8AFL", "ZMIR81FL", "RWIR91FL"),
  ar_stem = c("ETAR8AFL", "ZMAR81FL", "RWAR91FL"),
  ge_stem = c("ETGE8AFL", "ZMGE81FL", "RWGE91FL"),
  stringsAsFactors = FALSE
)

# Manuscript order. Table 1 is Ethiopia, Table 2 is Zambia, Table 3 is Rwanda.
country_order <- c("Ethiopia", "Zambia", "Rwanda")

# A stratum with a single cluster is scaled by the survey package
# option below. The manuscript calls the standard errors design-based.
# This is the setting used for those standard errors.
options(survey.lonely.psu = "adjust")

find_file <- function(stem, dir = raw_dir) {
  if (!dir.exists(dir)) {
    stop(
      "No survey files in ", dir, ". ",
      "Put the DHS files in data/raw, or set DHS_RAW_DIR to the folder ",
      "that holds them. See README.md.",
      call. = FALSE
    )
  }
  files <- list.files(dir, full.names = TRUE)
  base <- tolower(basename(files))
  stem_l <- tolower(stem)
  for (ext in c("rds", "dta", "shp")) {
    hit <- files[base == paste0(stem_l, ".", ext)]
    if (length(hit)) return(hit[[1]])
  }
  stop(
    "Missing ", stem, " (.rds, .dta, or .shp) in ", dir, ".",
    call. = FALSE
  )
}

as_num <- function(x) {
  if (is.factor(x)) {
    stop(
      "A DHS item arrived as a factor. Expected a numeric code.",
      call. = FALSE
    )
  }
  suppressWarnings(as.numeric(haven::zap_labels(haven::zap_formats(x))))
}

# Final thesis sample: ages 30-49 years in both HIV groups.
ages_30_49 <- function(age, hiv) {
  age <- as.numeric(age)
  hiv <- as.numeric(hiv)
  known <- !is.na(hiv) & hiv %in% c(0, 1)
  known & !is.na(age) & age >= 30 & age <= 49
}

read_derived <- function(name, made_by) {
  path <- file.path(derived_dir, name)
  if (!file.exists(path)) {
    stop("Missing ", path, ". Run ", made_by, " first.", call. = FALSE)
  }
  readRDS(path)
}

read_analytic <- function() {
  read_derived("analytic_sample.rds", "R/03_analytic_sample.R")
}

read_table <- function(name, made_by) {
  path <- file.path(tab_dir, name)
  if (!file.exists(path)) {
    stop("Missing ", path, ". Run ", made_by, " first.", call. = FALSE)
  }
  utils::read.csv(path, stringsAsFactors = FALSE, check.names = FALSE)
}

design_of <- function(dat) {
  survey::svydesign(
    ids = ~psu,
    strata = ~stratum_id,
    weights = ~weight,
    data = dat,
    nest = TRUE
  )
}

# Every figure is written as a vector PDF and a compressed TIFF.
save_figure <- function(plot, stem, width, height, dpi) {
  pdf_path <- file.path(fig_dir, paste0(stem, ".pdf"))
  tiff_path <- file.path(fig_dir, paste0(stem, ".tiff"))
  ggplot2::ggsave(
    filename = pdf_path,
    plot = plot,
    width = width,
    height = height,
    units = "in",
    device = grDevices::cairo_pdf,
    bg = "white"
  )
  ggplot2::ggsave(
    filename = tiff_path,
    plot = plot,
    width = width,
    height = height,
    units = "in",
    dpi = dpi,
    device = "tiff",
    compression = "lzw",
    bg = "white"
  )
  message("Wrote ", pdf_path)
  message("Wrote ", tiff_path)
  invisible(c(pdf_path, tiff_path))
}

covariate_terms <- paste(
  "age_group", "education", "wealth", "residence",
  "marital", "parity", "media", "distance",
  sep = " + "
)

fmt_int <- function(n) {
  format(as.integer(round(n)), big.mark = ",", scientific = FALSE, trim = TRUE)
}

fmt_num <- function(x) {
  sprintf("%.1f", x)
}

fmt_ratio <- function(est, se) {
  sprintf(
    "%.2f (%.2f-%.2f)",
    exp(est),
    exp(est - 1.96 * se),
    exp(est + 1.96 * se)
  )
}

fmt_pd <- function(est, se) {
  lo <- est - 1.96 * se
  hi <- est + 1.96 * se
  paste0(fmt_num(100 * est), " (", fmt_num(100 * lo), " to ", fmt_num(100 * hi), ")")
}

pull_term <- function(fit, term) {
  if (!isTRUE(fit$converged)) {
    stop("A model did not converge.", call. = FALSE)
  }
  b <- unname(stats::coef(fit)[[term]])
  se <- sqrt(stats::vcov(fit)[term, term])
  if (!is.finite(b) || !is.finite(se)) {
    stop("A model did not converge.", call. = FALSE)
  }
  list(b = b, se = se)
}

# Stratum models use the insurance term. The modification models use
# ins:hiv_pos, with covariate associations allowed to differ by HIV.
fit_term <- function(dat, adjusted, family, term) {
  dat <- droplevels(dat)
  rhs <- if (identical(term, "ins:hiv_pos")) "ins * hiv_pos" else "ins"
  if (adjusted) {
    extra <- if (identical(term, "ins:hiv_pos")) {
      paste0("(", covariate_terms, ") * hiv_pos")
    } else {
      covariate_terms
    }
    rhs <- paste(rhs, extra, sep = " + ")
  }
  fml <- stats::as.formula(paste("screened ~", rhs))
  fit <- survey::svyglm(
    fml,
    design = design_of(dat),
    family = family
  )
  pull_term(fit, term)
}

if (!isTRUE(get0("release_ready", ifnotfound = FALSE))) {
  message(
    "Public release root: ", root,
    "\nSurvey files: ", raw_dir
  )
  release_ready <- TRUE
}
