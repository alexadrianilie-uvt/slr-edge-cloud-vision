# 04_graphical_abstract.R
# This script generates a graphical abstract summarizing the systematic review process and findings.

suppressPackageStartupMessages({
  library(ggplot2)
  library(grid)
})

dir.create("figs", showWarnings = FALSE, recursive = TRUE)

panels <- data.frame(
  step = 1:4,
  title = c(
    "1. Search & Screening",
    "2. Core Corpus (2020–2024)",
    "3. Bibliometric & MCA",
    "4. Offloading Synthesis"
  ),
  body = c(
    "Scopus + WoS\n979 -> 596 refined\n507 unique (Rayyan)",
    "31 core studies\n913 cited references\nEdge + Cloud Vision",
    "Bradford law & TC\nThematic Map\nMCA (3 clusters)",
    "Split & task offloading\nLatency vs. energy\nRL & edge-cloud trade-offs"
  ),
  x = c(2.0, 5.0, 8.0, 11.0),
  y = rep(5.0, 4),
  fill = c("#EBF5FB", "#E8F8F5", "#FEF9E7", "#EAFAF1"),
  border = c("#1B4F72", "#117864", "#B7950B", "#1E8449"),
  stringsAsFactors = FALSE
)

conn <- data.frame(
  x = c(3.25, 6.25, 9.25),
  xend = c(3.75, 6.75, 9.75),
  y = rep(5.0, 3),
  yend = rep(5.0, 3)
)

p_ga <- ggplot() +
  geom_rect(
    data = panels,
    aes(
      xmin = x - 1.25, xmax = x + 1.25,
      ymin = y - 1.75, ymax = y + 1.75,
      fill = I(fill), color = I(border)
    ),
    linewidth = 1
  ) +
  geom_text(
    data = panels,
    aes(x = x, y = y + 1.15, label = title),
    fontface = "bold", size = 3.8, color = "#0F2942"
  ) +
  geom_text(
    data = panels,
    aes(x = x, y = y - 0.15, label = body),
    size = 3.3, lineheight = 1.25, color = "#1F2D3D"
  ) +
  geom_segment(
    data = conn,
    aes(x = x, xend = xend, y = y, yend = yend),
    arrow = arrow(length = unit(0.25, "cm"), type = "closed"),
    linewidth = 0.9, color = "#2C3E50"
  ) +
  annotate(
    "text",
    x = 6.5, y = 7.75,
    label = "Graphical Abstract — Adaptive Edge-to-Cloud Computation Offloading for Computer Vision",
    fontface = "bold", size = 4.6, color = "#0F2942"
  ) +
  annotate(
    "text",
    x = 6.5, y = 2.45,
    label = "Reproducible R + Quarto pipeline | Scopus & Web of Science (2020–2024)",
    size = 3.2, color = "#566573"
  ) +
  xlim(0.4, 12.6) +
  ylim(1.8, 8.3) +
  theme_void()

ggsave("figs/graphical_abstract.png", plot = p_ga, width = 12, height = 5.2, dpi = 300, bg = "white")
cat("Saved: figs/graphical_abstract.png\n")