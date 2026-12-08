# 12. Figure 2. Subnational maps and the region-level scatter.
#
# A: cervical cancer screening. B: insurance coverage. C: HIV.
# D: region-level insurance against screening.
# Region values come from R/07_regions.R. Region outlines are the
# geoBoundaries first-level boundaries matched to the survey GPS regions.
# Where the two do not match one to one, the regions are drawn as Voronoi
# cells around the survey clusters, clipped to the country.
# Country outlines are Natural Earth (rnaturalearth).

source(file.path("R", "01_setup.R"))
require_packages(c(
  "dplyr", "ggplot2", "sf", "rnaturalearth", "rnaturalearthdata",
  "ggspatial", "cowplot", "ragg", "png"
))
library(ggplot2)

regional <- read_table("regional_prevalence.csv", "R/07_regions.R")
regional <- regional[, c(
  "country_code", "region_code", "n", "screening", "insurance", "hiv"
)]
names(regional)[names(regional) == "region_code"] <- "adm1dhs"
names(regional)[names(regional) == "n"] <- "n_region"

display_map <- stats::setNames(surveys$country, surveys$country_code)
iso_map <- stats::setNames(surveys$iso3, surveys$country_code)
row_cc <- surveys$country_code
crs_aea <- paste(
  "+proj=aea +lat_1=7 +lat_2=-32 +lat_0=0 +lon_0=25",
  "+x_0=0 +y_0=0 +datum=WGS84 +units=m +no_defs"
)
# geoBoundaries release pinned to one commit so the outlines do not change.
gb_base <- paste0(
  "https://github.com/wmgeolab/geoBoundaries/raw/9469f09/",
  "releaseData/gbOpen"
)

fetch_gb_adm1 <- function(iso, dir) {
  dest <- file.path(dir, paste0(iso, "_ADM1_simplified.geojson"))
  if (!file.exists(dest) || isTRUE(file.info(dest)$size < 500)) {
    url <- paste0(
      gb_base, "/", iso, "/ADM1/geoBoundaries-", iso,
      "-ADM1_simplified.geojson"
    )
    utils::download.file(url, dest, mode = "wb", quiet = TRUE)
  }
  g <- sf::st_read(dest, quiet = TRUE)
  names(g) <- tolower(names(g))
  g <- sf::st_make_valid(sf::st_transform(g, 4326))
  g$poly_id <- seq_len(nrow(g))
  g
}

read_gps <- function(path, cc) {
  ext <- tolower(tools::file_ext(path))
  g <- if (ext == "shp") sf::st_read(path, quiet = TRUE) else readRDS(path)
  names(g) <- tolower(names(g))
  sf::st_geometry(g) <- "geometry"
  g <- sf::st_transform(g, 4326)
  g$country_code <- cc
  g$dhsclust <- as.numeric(g$dhsclust)
  g$adm1dhs <- as.integer(g$adm1dhs)
  g$adm1name <- as.character(g$adm1name)
  g[, c("country_code", "dhsclust", "adm1dhs", "adm1name", "geometry")]
}

match_gps_to_adm1 <- function(pts, adm) {
  j <- sf::st_join(
    pts,
    adm[, c("poly_id", "shapename")],
    join = sf::st_within
  )
  miss <- is.na(j$poly_id)
  if (any(miss)) {
    nn <- sf::st_nearest_feature(pts[miss, ], adm)
    j$poly_id[miss] <- adm$poly_id[nn]
    j$shapename[miss] <- adm$shapename[nn]
  }
  tab <- table(dhs = j$adm1dhs, poly = j$poly_id)
  dhs_ids <- as.integer(rownames(tab))
  poly_for_dhs <- vapply(seq_len(nrow(tab)), function(i) {
    as.integer(colnames(tab)[which.max(tab[i, ])])
  }, integer(1))
  ok <- length(unique(poly_for_dhs)) == length(dhs_ids) &&
    length(dhs_ids) == nrow(adm)
  map <- data.frame(
    adm1dhs = dhs_ids,
    adm1name = unname(tapply(j$adm1name, j$adm1dhs, function(x) x[[1]])),
    poly_id = unname(poly_for_dhs),
    stringsAsFactors = FALSE
  )
  list(ok = isTRUE(ok), map = map)
}

voronoi_regions <- function(pts, ctry) {
  pts_p <- sf::st_transform(pts, crs_aea)
  ctry_p <- sf::st_transform(sf::st_make_valid(sf::st_union(ctry)), crs_aea)
  env <- sf::st_as_sfc(sf::st_bbox(ctry_p), crs = sf::st_crs(ctry_p))
  v <- sf::st_voronoi(sf::st_union(sf::st_geometry(pts_p)), envelope = env)
  v <- sf::st_collection_extract(v, "POLYGON")
  v <- sf::st_sf(geometry = v)
  v <- sf::st_join(
    v, pts_p[, c("adm1dhs", "adm1name")],
    join = sf::st_intersects
  )
  v <- v[!is.na(v$adm1dhs), ]
  v <- suppressWarnings(sf::st_intersection(v, ctry_p))
  v <- sf::st_make_valid(v)
  v <- dplyr::summarise(
    dplyr::group_by(v, .data$adm1dhs, .data$adm1name),
    .groups = "drop"
  )
  v <- sf::st_simplify(v, dTolerance = 800, preserveTopology = TRUE)
  sf::st_transform(sf::st_make_valid(v), 4326)
}

build_regions <- function(cc, pts, ctry, gb_dir) {
  iso <- unname(iso_map[[cc]])
  adm <- fetch_gb_adm1(iso, gb_dir)
  matched <- match_gps_to_adm1(pts, adm)
  keep <- c("country_code", "iso", "adm1dhs", "adm1name", "geometry")
  if (isTRUE(matched$ok)) {
    message(cc, ": geoBoundaries ADM1 matched to DHS GPS regions")
    out <- adm[matched$map$poly_id, ]
    out$adm1dhs <- matched$map$adm1dhs
    out$adm1name <- matched$map$adm1name
  } else {
    message(cc, ": ADM1 does not match the DHS GPS regions; using Voronoi")
    out <- voronoi_regions(pts, ctry)
  }
  out$country_code <- cc
  out$iso <- iso
  out[, keep]
}

expand_bbox <- function(x, pad = 0.08) {
  bb <- sf::st_bbox(x)
  dx <- as.numeric(bb["xmax"] - bb["xmin"])
  dy <- as.numeric(bb["ymax"] - bb["ymin"])
  c(
    xmin = as.numeric(bb["xmin"]) - pad * dx,
    xmax = as.numeric(bb["xmax"]) + pad * dx,
    ymin = as.numeric(bb["ymin"]) - pad * dy,
    ymax = as.numeric(bb["ymax"]) + pad * dy
  )
}

map_constants <- list(
  font_family = "Times New Roman",
  ink = "#000000",
  heritage_blue = "#002D72",
  other_fill = "#E6E6E6",
  other_line = "#C8C8C8",
  na_fill = "#E6E6E6",
  fill_screening = c("#F7FBFF", "#C6DBEF", "#6BAED6", "#2171B5", "#002D72"),
  fill_insurance = c("#FEEDDE", "#FDBE85", "#FD8D3C", "#E6550D", "#A63603"),
  fill_hiv = c("#F2F0F7", "#CBC9E2", "#9E9AC8", "#756BB1", "#54278F"),
  torch_red = "#D55E00",
  map_xlim = c(10, 52),
  map_ylim = c(-19, 16)
)
map_sizes <- list(
  lab = 4.2,
  n_h = 1.0,
  n_w = 1.0,
  n_txt = 11,
  n_padx = 0.14,
  n_pady = 0.14,
  sc_pady = 0.74,
  sc_cex = 0.62,
  leg_title = 13,
  leg_text = 11,
  bar_w = 8.4,
  bar_h = 0.22,
  rw_title = 13,
  inset_w = 2.5,
  inset_h = 2.65,
  margin = ggplot2::margin(6, 6, 4, 6)
)

# One map panel. Rwanda is too small to read at this scale, so it is
# also drawn enlarged in an inset joined to its location by a shaded
# wedge. The inset is rendered once at 200 dpi and placed as a raster.
draw_choropleth <- function(geo, legend_title, fill_max, fill_breaks,
                            fill_cols) {
  cs <- map_constants
  sz <- map_sizes
  fill_scale <- ggplot2::scale_fill_gradientn(
    colours = fill_cols,
    limits = c(0, fill_max),
    breaks = fill_breaks,
    na.value = cs$na_fill,
    name = legend_title,
    guide = ggplot2::guide_colourbar(
      title.position = "top",
      title.hjust = 0.5,
      barwidth = ggplot2::unit(sz$bar_w, "cm"),
      barheight = ggplot2::unit(sz$bar_h, "cm")
    )
  )
  box_aes <- ggplot2::aes(
    xmin = .data$xmin, xmax = .data$xmax,
    ymin = .data$ymin, ymax = .data$ymax
  )

  rw <- geo$polys[geo$polys$country_code == "RW", ]
  main <- ggplot2::ggplot() +
    ggplot2::geom_sf(
      data = geo$afr,
      fill = cs$other_fill,
      color = cs$other_line,
      linewidth = 0.15
    ) +
    ggplot2::geom_sf(
      data = geo$polys,
      ggplot2::aes(fill = .data$fill_val),
      color = "white",
      linewidth = 0.12
    ) +
    ggplot2::geom_sf(
      data = geo$outlines,
      fill = NA,
      color = cs$ink,
      linewidth = 0.35
    ) +
    ggplot2::geom_polygon(
      data = geo$torch_slices,
      ggplot2::aes(
        x = .data$x, y = .data$y, group = .data$id, alpha = .data$alph
      ),
      fill = cs$torch_red,
      color = NA,
      inherit.aes = FALSE
    ) +
    ggplot2::geom_segment(
      data = geo$torch_edges,
      ggplot2::aes(
        x = .data$x,
        y = .data$y,
        xend = .data$xend,
        yend = .data$yend,
        alpha = .data$alph
      ),
      color = cs$torch_red,
      linewidth = 0.45,
      inherit.aes = FALSE
    ) +
    ggplot2::geom_rect(
      data = geo$rw_box,
      box_aes,
      fill = NA,
      color = cs$heritage_blue,
      linewidth = 0.55
    ) +
    ggplot2::geom_text(
      data = geo$lab_df,
      ggplot2::aes(x = .data$x, y = .data$y, label = .data$name),
      family = cs$font_family,
      size = sz$lab,
      color = cs$ink
    ) +
    ggspatial::annotation_north_arrow(
      location = "tl",
      which_north = "true",
      pad_x = ggplot2::unit(sz$n_padx, "in"),
      pad_y = ggplot2::unit(sz$n_pady, "in"),
      height = ggplot2::unit(sz$n_h, "cm"),
      width = ggplot2::unit(sz$n_w, "cm"),
      style = ggspatial::north_arrow_fancy_orienteering(
        fill = c("white", cs$heritage_blue),
        line_col = cs$heritage_blue,
        text_col = cs$heritage_blue,
        text_family = cs$font_family,
        text_size = sz$n_txt,
        line_width = 0.85
      )
    ) +
    ggspatial::annotation_scale(
      location = "tl",
      width_hint = 0.16,
      pad_x = ggplot2::unit(0.12, "in"),
      pad_y = ggplot2::unit(sz$sc_pady, "in"),
      height = ggplot2::unit(0.18, "cm"),
      bar_cols = c(cs$heritage_blue, "white"),
      line_width = 0.55,
      text_family = cs$font_family,
      text_col = cs$ink,
      text_cex = sz$sc_cex
    ) +
    fill_scale +
    ggplot2::scale_alpha_identity() +
    ggplot2::coord_sf(
      xlim = cs$map_xlim,
      ylim = cs$map_ylim,
      expand = FALSE,
      datum = NA
    ) +
    ggplot2::theme_void(base_family = cs$font_family, base_size = 11) +
    ggplot2::theme(
      legend.position = "bottom",
      legend.title = ggplot2::element_text(
        size = sz$leg_title,
        color = cs$ink,
        hjust = 0.5
      ),
      legend.text = ggplot2::element_text(size = sz$leg_text, color = cs$ink),
      legend.key.height = ggplot2::unit(sz$bar_h, "cm"),
      legend.box.margin = ggplot2::margin(t = 4),
      panel.background = ggplot2::element_blank(),
      panel.border = ggplot2::element_blank(),
      plot.margin = sz$margin,
      plot.background = ggplot2::element_rect(fill = "white", color = NA)
    )

  zoom <- geo$rw_zoom
  inset <- ggplot2::ggplot(rw) +
    ggplot2::geom_sf(
      ggplot2::aes(fill = .data$fill_val),
      color = "white",
      linewidth = 0.25
    ) +
    ggplot2::geom_sf(
      data = geo$rw_outline, fill = NA, color = cs$ink, linewidth = 0.4
    ) +
    fill_scale +
    ggplot2::coord_sf(
      xlim = c(zoom["xmin"], zoom["xmax"]),
      ylim = c(zoom["ymin"], zoom["ymax"]),
      expand = FALSE,
      datum = NA
    ) +
    ggplot2::labs(title = "Rwanda") +
    ggplot2::theme_void(base_family = cs$font_family, base_size = 11) +
    ggplot2::theme(
      legend.position = "none",
      plot.title = ggplot2::element_text(
        color = cs$ink,
        size = sz$rw_title,
        hjust = 0.5,
        family = cs$font_family,
        margin = ggplot2::margin(b = 2, t = 2)
      ),
      plot.background = ggplot2::element_rect(fill = "white", color = NA),
      plot.margin = ggplot2::margin(3, 4, 3, 4)
    )

  inset_file <- tempfile(fileext = ".png")
  ggplot2::ggsave(
    filename = inset_file,
    plot = inset,
    width = sz$inset_w,
    height = sz$inset_h,
    units = "in",
    dpi = 200,
    device = ragg::agg_png,
    bg = "white"
  )
  inset_ras <- png::readPNG(inset_file)
  unlink(inset_file)

  ib <- geo$inset_box
  main +
    ggplot2::annotation_raster(
      inset_ras,
      xmin = ib$xmin,
      xmax = ib$xmax,
      ymin = ib$ymin,
      ymax = ib$ymax,
      interpolate = TRUE
    ) +
    ggplot2::geom_rect(
      data = ib,
      box_aes,
      fill = NA,
      color = cs$heritage_blue,
      linewidth = 0.7
    )
}

# Polygons for the three countries.
afr <- rnaturalearth::ne_countries(
  scale = "medium",
  continent = "Africa",
  returnclass = "sf"
)
afr$iso <- as.character(afr[["adm0_a3"]])
poly_list <- vector("list", length(row_cc))
for (i in seq_along(row_cc)) {
  cc <- row_cc[[i]]
  pts <- read_gps(find_file(surveys$ge_stem[i]), cc)
  ctry <- afr[afr$iso == iso_map[[cc]], ]
  poly_list[[i]] <- build_regions(cc, pts, ctry, boundary_dir)
}
polys <- merge(
  do.call(rbind, poly_list),
  regional,
  by = c("country_code", "adm1dhs"),
  all.x = TRUE
)
# A region with fewer than 20 women is left unshaded.
thin <- is.na(polys$n_region) | polys$n_region < 20L
polys$screening[thin] <- NA_real_
polys$insurance[thin] <- NA_real_
polys$hiv[thin] <- NA_real_

outlines <- dplyr::summarise(
  dplyr::group_by(polys, .data$country_code),
  .groups = "drop"
)
lab_df <- data.frame(
  country_code = c("ET", "ZM"),
  name = unname(display_map[c("ET", "ZM")]),
  x = c(38.2, 31.2),
  y = c(7.2, -11.2),
  stringsAsFactors = FALSE
)

# Rwanda inset and the wedge that links it to the main map.
rw_geom <- polys[polys$country_code == "RW", ]
rw_bb <- expand_bbox(rw_geom, pad = 0.28)
rw_box <- data.frame(
  xmin = unname(rw_bb["xmin"]),
  xmax = unname(rw_bb["xmax"]),
  ymin = unname(rw_bb["ymin"]),
  ymax = unname(rw_bb["ymax"])
)
inset_box <- data.frame(xmin = 38.6, xmax = 51.3, ymin = -11.8, ymax = 3.2)
lerp <- function(a, b, t) a + t * (b - a)
edge_x <- function(t) lerp(rw_box$xmax, inset_box$xmin, t)
top_y <- function(t) lerp(rw_box$ymax, inset_box$ymax, t)
bottom_y <- function(t) lerp(rw_box$ymin, inset_box$ymin, t)

n_torch <- 80L
torch_slices <- do.call(rbind, lapply(seq_len(n_torch), function(i) {
  t0 <- (i - 1L) / n_torch
  t1 <- i / n_torch
  data.frame(
    x = c(edge_x(t0), edge_x(t1), edge_x(t1), edge_x(t0)),
    y = c(top_y(t0), top_y(t1), bottom_y(t1), bottom_y(t0)),
    id = i,
    alph = 0.02 + 0.34 * (((t0 + t1) / 2)^1.85),
    stringsAsFactors = FALSE
  )
}))
n_edge <- 50L
torch_edges <- do.call(rbind, lapply(seq_len(n_edge), function(i) {
  t0 <- (i - 1L) / n_edge
  t1 <- i / n_edge
  data.frame(
    x = c(edge_x(t0), edge_x(t0)),
    y = c(top_y(t0), bottom_y(t0)),
    xend = c(edge_x(t1), edge_x(t1)),
    yend = c(top_y(t1), bottom_y(t1)),
    alph = 0.04 + 0.42 * (((t0 + t1) / 2)^1.85),
    stringsAsFactors = FALSE
  )
}))

geo <- list(
  afr = afr,
  outlines = outlines,
  lab_df = lab_df,
  rw_box = rw_box,
  rw_outline = sf::st_sf(
    geometry = sf::st_union(sf::st_make_valid(rw_geom))
  ),
  rw_zoom = expand_bbox(rw_geom, pad = 0.12),
  inset_box = inset_box,
  torch_slices = torch_slices,
  torch_edges = torch_edges
)

pretty_max <- function(x) max(10, 10 * ceiling(max(x, na.rm = TRUE) / 10))
fill_a <- pretty_max(c(polys$screening, 60))
fill_b <- max(100, pretty_max(c(polys$insurance, 100)))
fill_c <- pretty_max(polys$hiv)

map_panel <- function(values, legend_title, fill_max, fill_cols, letter) {
  g <- geo
  g$polys <- polys
  g$polys$fill_val <- values
  draw_choropleth(
    g,
    legend_title = legend_title,
    fill_max = fill_max,
    fill_breaks = pretty(c(0, fill_max), n = 5),
    fill_cols = fill_cols
  ) +
    panel_tag(letter)
}
panel_tag <- function(letter) {
  list(
    ggplot2::labs(tag = letter),
    ggplot2::theme(
      plot.tag = ggplot2::element_text(
        size = 18,
        face = "bold",
        family = "Times New Roman",
        color = "#000000",
        margin = ggplot2::margin(0, 0, 0, 0)
      ),
      plot.tag.position = "topleft",
      plot.tag.location = "margin"
    )
  )
}

p_a <- map_panel(
  polys$screening,
  "Weighted prevalence of cervical cancer screening",
  fill_a, map_constants$fill_screening, "A"
)
p_b <- map_panel(
  polys$insurance,
  "Weighted prevalence of insurance coverage",
  fill_b, map_constants$fill_insurance, "B"
)
p_c <- map_panel(
  polys$hiv,
  "Weighted prevalence of HIV",
  fill_c, map_constants$fill_hiv, "C"
)

pts <- sf::st_drop_geometry(polys)
pts$country <- factor(
  unname(display_map[pts$country_code]),
  levels = country_order
)
country_cols <- c(
  "Ethiopia" = "#68ACE5",
  "Zambia" = "#CBA052",
  "Rwanda" = "#85C7BB"
)
p_d <- ggplot2::ggplot(
  pts,
  ggplot2::aes(
    x = .data$insurance,
    y = .data$screening,
    color = .data$country
  )
) +
  ggplot2::geom_point(size = 2.8, alpha = 0.92) +
  ggplot2::scale_color_manual(values = country_cols, name = NULL) +
  ggplot2::scale_x_continuous(
    limits = c(0, 100),
    breaks = seq(0, 100, 20),
    expand = ggplot2::expansion(mult = 0.04)
  ) +
  ggplot2::scale_y_continuous(
    limits = c(0, fill_a),
    breaks = pretty(c(0, fill_a), n = 5),
    expand = ggplot2::expansion(mult = 0.04)
  ) +
  ggplot2::labs(
    x = "Weighted insurance coverage (%)",
    y = "Weighted cervical screening (%)"
  ) +
  ggplot2::coord_cartesian(clip = "off") +
  ggplot2::guides(
    color = ggplot2::guide_legend(
      nrow = 1, override.aes = list(size = 3.2)
    )
  ) +
  ggplot2::theme_classic(base_family = "Times New Roman", base_size = 11) +
  ggplot2::theme(
    axis.title = ggplot2::element_text(size = 12, color = "#000000"),
    axis.text = ggplot2::element_text(size = 9, color = "#000000"),
    legend.position = "bottom",
    legend.text = ggplot2::element_text(size = 11, color = "#000000"),
    legend.background = ggplot2::element_blank(),
    legend.box.margin = ggplot2::margin(t = 4),
    legend.margin = ggplot2::margin(t = 2, b = 2),
    plot.background = ggplot2::element_rect(fill = "white", color = NA),
    panel.background = ggplot2::element_rect(fill = "white", color = NA),
    plot.margin = ggplot2::margin(16, 6, 4, 6)
  ) +
  panel_tag("D")

# cowplot measures the panels on its default null device, which has no
# entry for Times New Roman and warns once per string. The panel
# alignment in the manuscript figure was computed the same way.
aligned <- withCallingHandlers(
  cowplot::align_plots(p_a, p_b, p_c, p_d, align = "hv", axis = "tblr"),
  warning = function(w) {
    if (grepl("not found in PostScript font database", conditionMessage(w))) {
      invokeRestart("muffleWarning")
    }
  }
)
fig <- cowplot::plot_grid(
  plotlist = aligned,
  ncol = 2,
  nrow = 2,
  rel_widths = c(1, 1),
  rel_heights = c(1, 1)
)

save_figure(
  fig, "figure2_region",
  width = 14.2, height = 12.4, dpi = 400
)
ggplot2::ggsave(
  file.path(fig_dir, "figure2_region.png"),
  fig,
  width = 14.2,
  height = 12.4,
  units = "in",
  dpi = 250,
  bg = "white"
)
message("Colour scales: A 0-", fill_a, ", B 0-", fill_b, ", C 0-", fill_c)
