# 02. Link each woman's interview to her HIV test.
#
# Manuscript section 2.1. Three Demographic and Health Surveys.
# The interview file and the HIV test file are separate. A woman is
# matched on cluster, household, and line number.

source(file.path("R", "01_setup.R"))
require_packages("haven")

read_microdata <- function(path) {
  ext <- tolower(tools::file_ext(path))
  x <- if (ext == "dta") {
    haven::read_dta(path)
  } else if (ext == "rds") {
    readRDS(path)
  } else {
    stop("Cannot read microdata from ", path, call. = FALSE)
  }
  names(x) <- tolower(names(x))
  x
}

check_columns <- function(x, columns, stem) {
  missing <- setdiff(columns, names(x))
  if (length(missing)) {
    stop(
      stem, " does not contain: ", paste(missing, collapse = ", "),
      call. = FALSE
    )
  }
  invisible(TRUE)
}

first_present <- function(x, preferred, fallback) {
  if (preferred %in% names(x)) preferred else fallback
}

ir_columns <- c(
  "v001", "v002", "v003", "v012", "v022", "v025", "v106", "v190",
  "v201", "v157", "v158", "v159", "v467d", "v481", "v484b", "v501"
)

# Interview item, then the name it carries in the linked file.
item_names <- c(
  v012 = "age",
  hiv03 = "hiv_code",
  v481 = "insured_code",
  v484b = "screen_code",
  v001 = "cluster",
  v022 = "stratum",
  hiv05 = "hiv_weight",
  v025 = "residence_code",
  v106 = "education_code",
  v190 = "wealth_code",
  v501 = "marital_code",
  v201 = "births",
  v157 = "news_code",
  v158 = "radio_code",
  v159 = "tv_code",
  v467d = "distance_code"
)

pieces <- vector("list", nrow(surveys))
for (i in seq_len(nrow(surveys))) {
  row <- surveys[i, ]
  message(row$country, " ", row$survey_year)

  ir_path <- find_file(row$ir_stem)
  message("  ", basename(ir_path))
  ir <- read_microdata(ir_path)
  check_columns(ir, ir_columns, row$ir_stem)
  ir <- as.data.frame(ir[, ir_columns, drop = FALSE])

  ar_path <- find_file(row$ar_stem)
  message("  ", basename(ar_path))
  ar <- read_microdata(ar_path)
  cluster <- first_present(ar, "hivclust", "v001")
  household <- first_present(ar, "hivnumb", "v002")
  line <- first_present(ar, "hivline", "v003")
  check_columns(ar, c(cluster, household, line, "hiv03", "hiv05"), row$ar_stem)

  ir$uid <- paste(
    as_num(ir$v001), as_num(ir$v002), as_num(ir$v003),
    sep = ":"
  )
  if (anyDuplicated(ir$uid)) {
    stop("Duplicate interview identifiers in ", row$ir_stem, call. = FALSE)
  }
  ar$uid <- paste(
    as_num(ar[[cluster]]), as_num(ar[[household]]), as_num(ar[[line]]),
    sep = ":"
  )
  ar <- as.data.frame(ar[!duplicated(ar$uid), c("uid", "hiv03", "hiv05")])

  linked <- merge(ir, ar, by = "uid", all.x = TRUE, sort = FALSE)
  out <- data.frame(
    country = rep(row$country, nrow(linked)),
    country_code = row$country_code,
    survey_year = row$survey_year,
    stringsAsFactors = FALSE
  )
  for (item in names(item_names)) {
    out[[item_names[[item]]]] <- as_num(linked[[item]])
  }
  pieces[[i]] <- out
}

linked <- do.call(rbind, pieces)
rownames(linked) <- NULL

out <- file.path(derived_dir, "linked_interviews.rds")
saveRDS(linked, out)
message(
  "Wrote ", out,
  " (", format(nrow(linked), big.mark = ","), " women interviewed)"
)
