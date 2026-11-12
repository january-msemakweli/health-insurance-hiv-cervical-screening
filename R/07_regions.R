# 07. Subnational regions used in the maps.
#
# Manuscript section 2.4 and Results 3.3. The region is the first-level
# administrative area on the survey GPS file, joined to the woman by
# cluster number. Screening, insurance, and HIV are survey-weighted
# percentages within the region. Regions are not pooled across countries.

source(file.path("R", "01_setup.R"))
require_packages(c("survey", "sf"))

read_cluster_regions <- function(path, country_code) {
  ext <- tolower(tools::file_ext(path))
  g <- if (ext == "shp") sf::st_read(path, quiet = TRUE) else readRDS(path)
  if (inherits(g, "sf")) g <- sf::st_drop_geometry(g)
  names(g) <- tolower(names(g))
  if (!all(c("dhsclust", "adm1dhs", "adm1name") %in% names(g))) {
    stop(path, " does not contain the cluster region variables.", call. = FALSE)
  }
  out <- data.frame(
    country_code = country_code,
    cluster = as.numeric(g$dhsclust),
    region_code = as.integer(g$adm1dhs),
    region = as.character(g$adm1name),
    stringsAsFactors = FALSE
  )
  out[!duplicated(out$cluster), , drop = FALSE]
}

regions <- vector("list", nrow(surveys))
for (i in seq_len(nrow(surveys))) {
  path <- find_file(surveys$ge_stem[i])
  message("  ", basename(path))
  regions[[i]] <- read_cluster_regions(path, surveys$country_code[i])
}
regions <- do.call(rbind, regions)

d <- merge(
  read_analytic(),
  regions,
  by = c("country_code", "cluster"),
  all.x = TRUE,
  sort = FALSE
)
if (anyNA(d$region_code)) {
  stop(
    "The GPS cluster join failed for ", sum(is.na(d$region_code)), " women.",
    call. = FALSE
  )
}

d$insured01 <- as.integer(d$insured == "Insured")
d$hiv01 <- as.integer(d$hiv == "HIV-positive")
des <- design_of(d)

keys <- c("country", "region_code")
by_region <- function(formula, design) {
  out <- as.data.frame(survey::svyby(
    formula,
    ~country + region_code,
    design,
    survey::svymean,
    vartype = NULL
  ))
  out$country <- as.character(out$country)
  out
}

regional <- unique(d[, c("country", "country_code", "region_code", "region")])
regional$country <- as.character(regional$country)
n_tab <- stats::aggregate(
  list(n = rep(1L, nrow(d))),
  by = list(country = as.character(d$country), region_code = d$region_code),
  FUN = sum
)
regional <- merge(regional, n_tab, by = keys)
regional <- merge(regional, by_region(~screened, des), by = keys)
regional <- merge(regional, by_region(~insured01, des), by = keys)
regional <- merge(regional, by_region(~hiv01, des), by = keys)
regional$screening <- 100 * regional$screened
regional$insurance <- 100 * regional$insured01
regional$hiv <- 100 * regional$hiv01

regional$country <- factor(regional$country, levels = country_order)
regional <- regional[order(regional$country, regional$region_code), ]
regional$country <- as.character(regional$country)
regional <- regional[, c(
  "country", "country_code", "region_code", "region", "n",
  "screening", "insurance", "hiv"
)]
rownames(regional) <- NULL

out <- file.path(tab_dir, "regional_prevalence.csv")
utils::write.csv(regional, out, row.names = FALSE)
message("Wrote ", out, " (", nrow(regional), " regions)")
print(regional, row.names = FALSE)
