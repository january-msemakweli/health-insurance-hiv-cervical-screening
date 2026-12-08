# 11. Figure 1. Screening prevalence by country.
#
# Ethiopia, Zambia, and Rwanda. Labels sit on the bars.
# There are no error bars. Ages 30-49 in both HIV groups.
# The estimates are the country totals from R/06_prevalence.R.

source(file.path("R", "01_setup.R"))
require_packages("ggplot2")
library(ggplot2)

prev <- read_table("screening_prevalence.csv", "R/06_prevalence.R")
tab <- prev[prev$hiv == "All" & prev$insurance == "All", ]
tab <- tab[match(country_order, tab$country), ]
tab$country <- factor(tab$country, levels = country_order)
tab$label <- sprintf("%.1f (%.1f-%.1f)", tab$prevalence, tab$ci_low, tab$ci_high)

ink <- "#000000"
p <- ggplot(tab, aes(x = country, y = prevalence)) +
  geom_col(width = 0.62, fill = "#002D72") +
  geom_text(
    aes(label = label),
    vjust = -0.45,
    family = "Times New Roman",
    size = 4.6,
    color = ink
  ) +
  scale_y_continuous(
    limits = c(0, 62),
    breaks = seq(0, 50, 10),
    expand = c(0, 0)
  ) +
  labs(x = NULL, y = "Weighted prevalence (%)") +
  theme_classic(base_family = "Times New Roman", base_size = 16) +
  theme(
    axis.text = element_text(color = ink, size = 15),
    axis.title.y = element_text(color = ink, size = 15),
    axis.line = element_line(color = ink, linewidth = 0.4),
    panel.grid.major.y = element_line(color = "#D6DCE8", linewidth = 0.3),
    plot.background = element_rect(fill = "white", color = NA),
    panel.background = element_rect(fill = "white", color = NA),
    plot.margin = margin(12, 16, 8, 8)
  )

save_figure(p, "figure1_country_screening", width = 8.4, height = 4.6, dpi = 300)
ggplot2::ggsave(
  file.path(fig_dir, "figure1_country_screening.png"),
  p,
  width = 8.4,
  height = 4.6,
  units = "in",
  dpi = 300,
  bg = "white"
)
