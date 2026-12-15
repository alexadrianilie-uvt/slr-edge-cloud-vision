# 03_prisma_flow.R
# This script generates a PRISMA flow diagram for the systematic review process.

suppressPackageStartupMessages({
  library(dplyr)
  library(ggplot2)
})

dir.create("outputs", showWarnings = FALSE, recursive = TRUE)
dir.create("figs", showWarnings = FALSE, recursive = TRUE)

prisma_tbl <- data.frame(
  Step = c(
    "Identification: Initial records (Scopus + WoS)",
    "Identification: Refined search records",
    "Deduplication: Duplicates removed",
    "Screening: Unique records screened",
    "Screening: Records excluded",
    "Included: Final core studies analyzed",
    "References: Cited references in core corpus"
  ),
  Count = c(979, 596, 89, 507, 476, 31, 913),
  Notes = c(
    "741 Scopus + 238 WoS (2020-2024, English)",
    "501 Scopus + 95 WoS (title-anchored offloading/split; excl. VEC/UAV/IIoT)",
    "Removed prior to Rayyan screening",
    "Screened in Rayyan",
    "Excluded by scope/relevance criteria",
    "Core studies retained + DOI re-queried in Scopus",
    "Total cited references preserved across core corpus"
  ),
  stringsAsFactors = FALSE
)

write.csv(prisma_tbl, "outputs/prisma_summary.csv", row.names = FALSE)

# PRISMA Flow Diagram Generation
boxes <- data.frame(
  id = 1:6,
  label = c(
    "Initial Records (2020–2024)\nScopus: 741 | WoS: 238\nTotal: n = 979",
    "Refined Query Records\nScopus: 501 | WoS: 95\nTotal: n = 596",
    "Unique Records Screened\n(Rayyan)\nn = 507",
    "Core Studies Included\nn = 31\n(913 cited references)",
    "Duplicates Removed\nn = 89",
    "Excluded After Screening\nn = 476"
  ),
  x = c(3.2, 3.2, 3.2, 3.2, 7.6, 7.6),
  y = c(8.8, 6.7, 4.6, 2.3, 5.65, 4.6),
  w = c(4.4, 4.4, 4.4, 4.4, 3.4, 3.4),
  h = c(1.35, 1.35, 1.35, 1.45, 1.15, 1.25),
  fill = c("#EBF5FB", "#E8F8F5", "#FEF9E7", "#EAFAF1", "#FDEDEC", "#FDEDEC"),
  border = c("#1B4F72", "#117864", "#B7950B", "#1E8449", "#922B21", "#922B21"),
  stringsAsFactors = FALSE
)

arrows_df <- data.frame(
  x = c(3.2, 3.2, 3.2, 5.4, 5.4),
  xend = c(3.2, 3.2, 3.2, 5.9, 5.9),
  y = c(8.12, 6.02, 3.92, 5.65, 4.6),
  yend = c(7.38, 5.28, 3.03, 5.65, 4.6),
  stringsAsFactors = FALSE
)

p_prisma <- ggplot() +
  geom_rect(
    data = boxes,
    aes(
      xmin = x - w / 2, xmax = x + w / 2,
      ymin = y - h / 2, ymax = y + h / 2,
      fill = I(fill), color = I(border)
    ),
    linewidth = 0.9
  ) +
  geom_text(
    data = boxes,
    aes(x = x, y = y, label = label),
    size = 3.2,
    lineheight = 1.15,
    color = "#1A252F"
  ) +
  geom_segment(
    data = arrows_df,
    aes(x = x, xend = xend, y = y, yend = yend),
    arrow = arrow(length = unit(0.22, "cm"), type = "closed"),
    linewidth = 0.8,
    color = "#34495E"
  ) +
  annotate(
    "text",
    x = 5.2, y = 9.75,
    label = "PRISMA Selection Flow — Adaptive Edge-to-Cloud Offloading for Computer Vision",
    fontface = "bold", size = 4.2, color = "#0F2942"
  ) +
  xlim(0.5, 9.8) +
  ylim(1.3, 10.2) +
  theme_void()

ggsave("figs/prisma_flowdiagram.png", plot = p_prisma, width = 9.5, height = 7.2, dpi = 300, bg = "white")
cat("Saved: outputs/prisma_summary.csv and figs/prisma_flowdiagram.png\n")