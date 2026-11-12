# 10. Figure 1. Participant flowchart.
#
# Interviewed women fan in from the three surveys. The chart then shows
# a valid HIV result, the WHO 2021 screening ages, and insurance
# completeness, and splits the analytic sample by HIV status and then by
# insurance. Every count is read from outputs/tables/participant_flow.csv.
#
# Positions are fractions of the page, as in the manuscript figure.
# The page height is adjusted until the lowest box sits just above the
# bottom margin.

source(file.path("R", "01_setup.R"))
require_packages(c("textshaping", "ragg"))

flow <- read_table("participant_flow.csv", "R/04_participant_flow.R")
years <- stats::setNames(surveys$survey_year, surveys$country)

n_of <- function(step, column = "total") {
  hit <- flow[flow$step == step, column]
  if (length(hit) != 1L) stop("Missing flow step: ", step, call. = FALSE)
  hit
}
by_country <- function(step, countries) {
  stats::setNames(
    vapply(countries, function(cty) n_of(step, cty), numeric(1)),
    countries
  )
}
fmt_n <- function(n) formatC(n, format = "d", big.mark = ",")
compact <- function(counts) {
  paste(names(counts), fmt_n(counts), collapse = ", ")
}
country_full <- function(counts, years) {
  parts <- paste0(
    names(counts), " ", years[names(counts)], " (n = ", fmt_n(counts), ")"
  )
  paste0(paste(parts, collapse = ", "), ".")
}

n_ir <- by_country("Interviewed", country_order)
n_unmatched <- by_country("No HIV test record", country_order)
n_invalid <- by_country("Indeterminate or missing HIV result", country_order)
n_tested <- by_country(
  "Negative or positive laboratory HIV result", country_order
)
n_age_out <- by_country("Outside the WHO 2021 age window", country_order)
n_aged <- by_country("Inside the WHO 2021 age window", country_order)
n_analytic <- by_country("Analytic sample", country_order)
n_neg <- by_country("HIV-negative", country_order)
n_pos <- by_country("HIV-positive", country_order)
n_ins_missing <- n_of("Missing health insurance")

# Page, type, and line settings.
fig_w <- 7.50
dpi <- 600
font <- "Times New Roman"
fill_head <- "#D9D9D9"
title_pt <- 12.2
step_title_pt <- 10.0
step_body_pt <- 9.0
ex_title_pt <- 8.8
ex_body_pt <- 8.6
head_pt <- 8.7
small_pt <- 8.2
step_ls <- 1.36
small_ls <- 1.28
box_lwd <- 0.70
line_lwd <- 0.95

# Ascent and descent of "lp" in Times New Roman, as a fraction of the
# font size. The first baseline sits one ascent below the top of a text
# block, and each later baseline sits one descent plus one ascent times
# the line spacing below the one before it.
asc_plain <- 0.684
asc_bold <- 0.660
desc_em <- 0.216

# Horizontal layout, as fractions of the page width.
x0 <- 0.032
x1 <- 0.968
main_w <- 0.500
ex_gap <- 0.018
main_x <- x0
ex_x <- x0 + main_w + ex_gap
ex_w <- x1 - ex_x
spine_x <- main_x + main_w / 2
analytic_w <- x1 - x0
hiv_gap <- 0.024
hiv_w <- (analytic_w - hiv_gap) / 2
ins_gap <- 0.012
ins_w <- (hiv_w - ins_gap) / 2
col_gap <- 0.012
col_w <- (x1 - x0 - 2 * col_gap) / 3

pt_in <- function(pt) pt / 72
gp_text <- function(pt, bold = FALSE) {
  grid::gpar(
    fontfamily = font,
    fontface = if (bold) "bold" else "plain",
    fontsize = pt,
    col = "black"
  )
}

# Kerned character positions for one line, in inches from the origin.
# Characters are placed one by one so the PDF and the TIFF share the
# same spacing, whatever the device does with kerning.
shape_line <- function(s, pt, bold = FALSE) {
  sh <- textshaping::shape_text(
    s,
    family = font,
    weight = if (bold) "bold" else "normal",
    size = pt,
    res = 72
  )
  list(
    chars = strsplit(s, "", fixed = TRUE)[[1]][sh$shape$glyph],
    x = pt_in(sh$shape$x_offset),
    width = pt_in(sh$metrics$width)
  )
}

# Greedy word wrap against the measured width of the text.
wrap_text <- function(text, pt, max_frac, bold = FALSE) {
  if (!nzchar(text)) return(character(0))
  limit <- max_frac * 0.98 * fig_w
  width_of <- function(s) shape_line(s, pt, bold)$width
  lines <- character(0)
  current <- character(0)
  for (word in strsplit(text, " ", fixed = TRUE)[[1]]) {
    trial <- paste(c(current, word), collapse = " ")
    if (!length(current) || width_of(trial) <= limit) {
      current <- c(current, word)
    } else {
      lines <- c(lines, paste(current, collapse = " "))
      current <- word
    }
  }
  c(lines, paste(current, collapse = " "))
}

block_in <- function(n_lines, pt, ls) n_lines * pt * ls / 72
header_band_in <- 0.10 + block_in(1, head_pt, 1.15) + 0.08

plain_box <- function(title, body, text_w, title_pt, body_pt) {
  title_l <- wrap_text(title, title_pt, text_w, bold = TRUE)
  body_l <- wrap_text(body, body_pt, text_w)
  h <- 0.11 + block_in(length(title_l), title_pt, 1.20)
  if (length(body_l)) {
    h <- h + 0.045 + block_in(length(body_l), body_pt, step_ls)
  }
  list(
    kind = "plain", title = title_l, body = body_l,
    title_pt = title_pt, body_pt = body_pt, h_in = h + 0.10
  )
}
banded_box <- function(header, body, text_w) {
  header_l <- wrap_text(header, head_pt, text_w, bold = TRUE)
  body_l <- wrap_text(body, small_pt, text_w)
  h <- header_band_in + 0.08
  if (length(body_l)) h <- h + block_in(length(body_l), small_pt, small_ls)
  list(kind = "banded", title = header_l, body = body_l, h_in = h + 0.09)
}

country_boxes <- lapply(country_order, function(cty) {
  banded_box(
    paste(cty, years[[cty]]),
    paste("n =", fmt_n(n_ir[[cty]])),
    col_w - 0.028
  )
})
total_box <- plain_box(
  paste0(
    "Total number of women in the three countries (n = ",
    fmt_n(sum(n_ir)), ")"
  ),
  country_full(n_ir, years),
  main_w - 0.032, step_title_pt, step_body_pt
)
hiv_box <- plain_box(
  paste0("HIV testing result available (n = ", fmt_n(sum(n_tested)), ")"),
  paste0(
    "Negative or positive laboratory result. ", compact(n_tested), "."
  ),
  main_w - 0.032, step_title_pt, step_body_pt
)
hiv_ex_box <- plain_box(
  "Excluded",
  paste0(
    "Missing HIV testing (n = ", fmt_n(sum(n_unmatched) + sum(n_invalid)),
    "). Not matched to the HIV recode (n = ", fmt_n(sum(n_unmatched)),
    "): ", compact(n_unmatched), ". Indeterminate or missing result (n = ",
    fmt_n(sum(n_invalid)), "): ", compact(n_invalid), "."
  ),
  ex_w - 0.032, ex_title_pt, ex_body_pt
)
age_box <- plain_box(
  paste0("WHO 2021 screening ages (n = ", fmt_n(sum(n_aged)), ")"),
  paste0(
    "30-49 years if HIV-negative; 25-49 years if HIV-positive. ",
    compact(n_aged), "."
  ),
  main_w - 0.032, step_title_pt, step_body_pt
)
age_ex_box <- plain_box(
  "Excluded",
  paste0(
    "Women outside WHO 2021 screening ages (n = ", fmt_n(sum(n_age_out)),
    "): younger than 30 if HIV-negative, younger than 25 if HIV-positive, ",
    "or older than 49. ", compact(n_age_out), "."
  ),
  ex_w - 0.032, ex_title_pt, ex_body_pt
)
ins_note <- if (n_ins_missing == 0) {
  "No missing insurance. "
} else {
  paste0("Missing insurance (n = ", fmt_n(n_ins_missing), "). ")
}
analytic_box <- plain_box(
  paste0("Primary analytic sample (n = ", fmt_n(sum(n_analytic)), ")"),
  paste0(ins_note, country_full(n_analytic, years)),
  analytic_w - 0.032, step_title_pt, step_body_pt
)
hiv_split <- list(
  banded_box(
    paste0("HIV-negative (n = ", fmt_n(sum(n_neg)), ")"),
    paste0(compact(n_neg), "."),
    hiv_w - 0.028
  ),
  banded_box(
    paste0("HIV-positive (n = ", fmt_n(sum(n_pos)), ")"),
    paste0(compact(n_pos), "."),
    hiv_w - 0.028
  )
)
ins_counts <- c(
  n_of("HIV-negative, uninsured"), n_of("HIV-negative, insured"),
  n_of("HIV-positive, uninsured"), n_of("HIV-positive, insured")
)
ins_boxes <- lapply(seq_along(ins_counts), function(i) {
  banded_box(
    c("Uninsured", "Insured")[[2 - i %% 2]],
    paste("n =", fmt_n(ins_counts[[i]])),
    ins_w - 0.024
  )
})

for (i in seq_along(country_boxes)) {
  country_boxes[[i]]$x <- x0 + (i - 1) * (col_w + col_gap)
  country_boxes[[i]]$w <- col_w
}
total_box$x <- main_x
total_box$w <- main_w
hiv_box$x <- main_x
hiv_box$w <- main_w
age_box$x <- main_x
age_box$w <- main_w
hiv_ex_box$x <- ex_x
hiv_ex_box$w <- ex_w
age_ex_box$x <- ex_x
age_ex_box$w <- ex_w
analytic_box$x <- x0
analytic_box$w <- analytic_w
hiv_x <- c(x0, x0 + hiv_w + hiv_gap)
for (i in 1:2) {
  hiv_split[[i]]$x <- hiv_x[[i]]
  hiv_split[[i]]$w <- hiv_w
}
ins_x <- c(rbind(hiv_x, hiv_x + ins_w + ins_gap))
for (i in 1:4) {
  ins_boxes[[i]]$x <- ins_x[[i]]
  ins_boxes[[i]]$w <- ins_w
}

h_country_in <- max(vapply(country_boxes, `[[`, numeric(1), "h_in"))
h_hiv_row_in <- max(hiv_box$h_in, hiv_ex_box$h_in)
h_age_row_in <- max(age_box$h_in, age_ex_box$h_in)
h_split_in <- max(vapply(hiv_split, `[[`, numeric(1), "h_in"))
h_ins_in <- max(vapply(ins_boxes, `[[`, numeric(1), "h_in"))

# Vertical positions, as fractions of the page height.
vertical_layout <- function(fig_h) {
  inch <- function(v) v / fig_h
  y <- list()
  y$country <- 0.948 - inch(h_country_in)
  y$total <- y$country - inch(0.36) - inch(total_box$h_in)
  y$hiv <- y$total - inch(0.26) - inch(h_hiv_row_in)
  y$age <- y$hiv - inch(0.26) - inch(h_age_row_in)
  y$analytic <- y$age - inch(0.26) - inch(analytic_box$h_in)
  y$split <- y$analytic - inch(0.32) - inch(h_split_in)
  y$ins <- y$split - inch(0.32) - inch(h_ins_in)
  y$foot <- y$ins - inch(0.08)
  y
}

fig_h <- 10.80
pass <- 0
repeat {
  y <- vertical_layout(fig_h)
  if (y$foot < 0.016) {
    fig_h <- fig_h + (0.020 - y$foot) * fig_h + 0.14
    next
  }
  if (y$foot > 0.055 && pass < 2) {
    new_h <- (0.978 - y$foot) * fig_h / (0.978 - 0.028)
    if (abs(new_h - fig_h) > 0.12) {
      fig_h <- new_h
      pass <- pass + 1
      next
    }
  }
  break
}

# From here on, every box carries its position in inches.
place <- function(box, y_frac, h_in) {
  box$x_in <- box$x * fig_w
  box$w_in <- box$w * fig_w
  box$y_in <- y_frac * fig_h
  box$h_in <- h_in
  box
}
mid_y <- function(top, bottom) (top + bottom) / 2
country_boxes <- lapply(country_boxes, place, y$country, h_country_in)
total_box <- place(total_box, y$total, total_box$h_in)
hiv_box <- place(hiv_box, y$hiv, h_hiv_row_in)
age_box <- place(age_box, y$age, h_age_row_in)
analytic_box <- place(analytic_box, y$analytic, analytic_box$h_in)
hiv_split <- lapply(hiv_split, place, y$split, h_split_in)
ins_boxes <- lapply(ins_boxes, place, y$ins, h_ins_in)
hiv_ex_y <- mid_y(y$total, y$hiv + h_hiv_row_in / fig_h) -
  hiv_ex_box$h_in / fig_h / 2
age_ex_y <- mid_y(y$hiv, y$age + h_age_row_in / fig_h) -
  age_ex_box$h_in / fig_h / 2
hiv_ex_box <- place(hiv_ex_box, hiv_ex_y, hiv_ex_box$h_in)
age_ex_box <- place(age_ex_box, age_ex_y, age_ex_box$h_in)

top_of <- function(box) box$y_in + box$h_in
center_of <- function(box) box$x_in + box$w_in / 2

# Drawing. Coordinates are inches from the bottom-left of the page.
lwd_of <- function(pt) pt * 96 / 72
inch_vp <- function() {
  grid::viewport(
    x = grid::unit(0, "npc"), y = grid::unit(1, "npc"),
    just = c("left", "top"),
    width = grid::unit(fig_w, "in"), height = grid::unit(fig_h, "in"),
    xscale = c(0, fig_w), yscale = c(0, fig_h),
    default.units = "native"
  )
}
draw_rect <- function(x, y, w, h, fill) {
  grid::grid.rect(
    x = x, y = y, width = w, height = h,
    just = c("left", "bottom"), default.units = "native",
    gp = grid::gpar(
      fill = fill, col = "black", lwd = lwd_of(box_lwd), linejoin = "mitre"
    )
  )
}
draw_line <- function(xs, ys, lineend = "butt") {
  grid::grid.lines(
    xs, ys, default.units = "native",
    gp = grid::gpar(col = "black", lwd = lwd_of(line_lwd), lineend = lineend)
  )
}
draw_lines_of_text <- function(lines, x, top, pt, ls, bold, center = FALSE) {
  asc <- if (bold) asc_bold else asc_plain
  step <- (desc_em + asc * ls) * pt_in(pt)
  for (k in seq_along(lines)) {
    sh <- shape_line(lines[[k]], pt, bold)
    x_start <- if (center) x - sh$width / 2 else x
    grid::grid.text(
      sh$chars,
      x = x_start + sh$x,
      y = top - asc * pt_in(pt) - (k - 1) * step,
      hjust = 0, vjust = 0,
      default.units = "native", gp = gp_text(pt, bold)
    )
  }
}

# Dashes along a straight segment, measured from its start.
dash_segments <- function(xa, ya, xb, yb, on_in, off_in) {
  len <- sqrt((xb - xa)^2 + (yb - ya)^2)
  starts <- seq(0, len, by = on_in + off_in)
  ends <- pmin(starts + on_in, len)
  ux <- (xb - xa) / len
  uy <- (yb - ya) / len
  grid::grid.segments(
    xa + starts * ux, ya + starts * uy, xa + ends * ux, ya + ends * uy,
    default.units = "native",
    gp = grid::gpar(col = "black", lwd = lwd_of(line_lwd), lineend = "round")
  )
}

# A straight arrow with a filled triangular head. The head is pulled back
# by half the line width so the stroked tip ends at the target.
draw_arrow <- function(xa, ya, xb, yb, mutation, dotted = FALSE) {
  head_len <- pt_in(0.4 * mutation)
  head_half <- pt_in(0.2 * mutation)
  sin_t <- head_half / sqrt(head_len^2 + head_half^2)
  len <- sqrt((xb - xa)^2 + (yb - ya)^2)
  ux <- (xb - xa) / len
  uy <- (yb - ya) / len
  pull <- 0.5 * pt_in(line_lwd) / sin_t
  tip_x <- xb - pull * ux
  tip_y <- yb - pull * uy
  base_x <- tip_x - head_len * ux
  base_y <- tip_y - head_len * uy
  head_x <- c(base_x - head_half * uy, tip_x, base_x + head_half * uy)
  head_y <- c(base_y + head_half * ux, tip_y, base_y - head_half * ux)
  outline <- grid::gpar(
    col = if (dotted) NA else "black", fill = "black",
    lwd = lwd_of(line_lwd), linejoin = "round", lineend = "round"
  )
  grid::grid.polygon(head_x, head_y, default.units = "native", gp = outline)
  if (dotted) {
    on_in <- pt_in(0.45 * line_lwd)
    off_in <- pt_in(1.55 * line_lwd)
    dash_segments(xa, ya, tip_x, tip_y, on_in, off_in)
    hx <- c(head_x, head_x[1])
    hy <- c(head_y, head_y[1])
    for (k in 1:3) {
      dash_segments(hx[k], hy[k], hx[k + 1], hy[k + 1], on_in, off_in)
    }
  } else {
    draw_line(c(xa, tip_x), c(ya, tip_y), lineend = "round")
  }
}

v_arrow <- function(x, y_top, y_bottom) {
  inset <- 0.0012 * fig_h
  draw_arrow(x, y_top - inset, x, y_bottom + inset, 9.5)
}
dotted_arrow <- function(y) {
  draw_arrow(
    spine_x * fig_w, y, (ex_x - 0.0012) * fig_w, y, 8.5, dotted = TRUE
  )
}
collector_join <- function(sources, dest) {
  dest_cx <- center_of(dest)
  dest_top <- top_of(dest)
  lowest <- min(vapply(sources, `[[`, numeric(1), "y_in"))
  bar_y <- dest_top + (lowest - dest_top) * 0.55
  cxs <- vapply(sources, center_of, numeric(1))
  for (k in seq_along(sources)) {
    draw_line(c(cxs[k], cxs[k]), c(sources[[k]]$y_in, bar_y))
  }
  draw_line(range(c(cxs, dest_cx)), c(bar_y, bar_y))
  v_arrow(dest_cx, bar_y, dest_top)
}
fan_split <- function(parent, children) {
  px <- center_of(parent)
  y0 <- parent$y_in
  child_top <- top_of(children[[1]])
  bar_y <- child_top + (y0 - child_top) * 0.50
  draw_line(c(px, px), c(y0, bar_y))
  cxs <- vapply(children, center_of, numeric(1))
  draw_line(range(cxs), c(bar_y, bar_y))
  for (cx in cxs) v_arrow(cx, bar_y, child_top)
}

draw_box <- function(box) {
  x <- box$x_in
  w <- box$w_in
  top <- top_of(box)
  draw_rect(x, box$y_in, w, box$h_in, "white")
  if (box$kind == "plain") {
    title_top <- top - 0.12
    draw_lines_of_text(
      box$title, x + 0.014 * fig_w, title_top, box$title_pt, 1.20, TRUE
    )
    body_top <- title_top - block_in(length(box$title), box$title_pt, 1.20) -
      0.040
    draw_lines_of_text(
      box$body, x + 0.014 * fig_w, body_top, box$body_pt, step_ls, FALSE
    )
  } else {
    draw_rect(x, top - header_band_in, w, header_band_in, fill_head)
    center <- top - header_band_in / 2
    draw_lines_of_text(
      box$title, x + w / 2,
      center + (asc_bold + desc_em) / 2 * pt_in(head_pt),
      head_pt, 1, TRUE, center = TRUE
    )
    draw_lines_of_text(
      box$body, x + 0.012 * fig_w, top - header_band_in - 0.075,
      small_pt, small_ls, FALSE
    )
  }
}

draw_flowchart <- function() {
  grid::grid.newpage()
  grid::grid.rect(gp = grid::gpar(fill = "white", col = NA))
  grid::pushViewport(inch_vp())
  boxes <- c(
    country_boxes, list(total_box, hiv_box, hiv_ex_box, age_box, age_ex_box),
    list(analytic_box), hiv_split, ins_boxes
  )
  for (box in boxes) draw_box(box)
  collector_join(country_boxes, total_box)
  v_arrow(spine_x * fig_w, total_box$y_in, top_of(hiv_box))
  dotted_arrow(hiv_ex_box$y_in + hiv_ex_box$h_in / 2)
  v_arrow(spine_x * fig_w, hiv_box$y_in, top_of(age_box))
  dotted_arrow(age_ex_box$y_in + age_ex_box$h_in / 2)
  v_arrow(spine_x * fig_w, age_box$y_in, top_of(analytic_box))
  fan_split(analytic_box, hiv_split)
  fan_split(hiv_split[[1]], ins_boxes[1:2])
  fan_split(hiv_split[[2]], ins_boxes[3:4])
  draw_lines_of_text(
    "Participant Flowchart", 0.50 * fig_w,
    0.978 * fig_h + (asc_bold + desc_em) / 2 * pt_in(title_pt),
    title_pt, 1, TRUE, center = TRUE
  )
  grid::popViewport()
}

stem <- file.path(fig_dir, "figure1_participant_flowchart")
grDevices::cairo_pdf(paste0(stem, ".pdf"), width = fig_w, height = fig_h)
draw_flowchart()
grDevices::dev.off()

# The TIFF keeps 0.16 inch of white space below the lowest box.
lowest_ink_in <- fig_h - ins_boxes[[1]]$y_in + pt_in(box_lwd) / 2
tiff_px <- c(round(fig_w * dpi), round(lowest_ink_in * dpi) + 96)
ragg::agg_tiff(
  paste0(stem, ".tiff"),
  width = tiff_px[1], height = tiff_px[2], units = "px", res = dpi,
  compression = "lzw", background = "white"
)
draw_flowchart()
grDevices::dev.off()

message("Wrote ", stem, ".pdf")
message("Wrote ", stem, ".tiff")
message(sprintf("Page height %.3f in", fig_h))
