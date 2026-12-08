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

# Same region estimator as the thesis map: survey-weighted proportion
# on the logit scale, within the country's own design, then the region.
est_bin <- function(des_sub, varname) {
  n <- nrow(des_sub$variables)
  y <- as.integer(des_sub$variables[[varname]] == 1)
  n_pos <- sum(y == 1L, na.rm = TRUE)
  if (n < 1L) {
    return(c(n = 0, pct = NA_real_))
  }
  if (n_pos == 0L) {
    return(c(n = n, pct = 0))
  }
  des_sub$variables$.bin <- y
  got <- tryCatch({
    est <- survey::svyciprop(~I(.bin == 1), des_sub, method = "logit", level = 0.95)
    c(n = n, pct = 100 * as.numeric(est))
  }, error = function(e) {
    c(n = n, pct = 100 * mean(y, na.rm = TRUE))
  })
  got
}

pieces <- vector("list", length(country_order))
for (i in seq_along(country_order)) {
  cty <- country_order[[i]]
  sub <- d[d$country == cty, , drop = FALSE]
  des_c <- design_of(droplevels(sub))
  regs <- sort(unique(sub$region_code))
  rows <- vector("list", length(regs))
  for (j in seq_along(regs)) {
    rg <- regs[[j]]
    des_r <- subset(des_c, region_code == rg)
    scr <- est_bin(des_r, "screened")
    ins <- est_bin(des_r, "insured01")
    hiv <- est_bin(des_r, "hiv01")
    rows[[j]] <- data.frame(
      country = cty,
      country_code = sub$country_code[match(rg, sub$region_code)],
      region_code = rg,
      region = sub$region[match(rg, sub$region_code)],
      n = unname(scr[["n"]]),
      screening = unname(scr[["pct"]]),
      insurance = unname(ins[["pct"]]),
      hiv = unname(hiv[["pct"]]),
      stringsAsFactors = FALSE
    )
  }
  pieces[[i]] <- do.call(rbind, rows)
}
regional <- do.call(rbind, pieces)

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
