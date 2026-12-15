# 01_data_and_overview.R
# This script loads the data and provides an overview of the dataset.

suppressPackageStartupMessages({
    library(bibliometrix)
    library(dplyr)
    library(ggplot2)
    library(knitr)
})

dir.create("outputs", showWarnings = FALSE, recursive = TRUE)
dir.create("figs", showWarnings = FALSE, recursive = TRUE)

csv_path <- "data/final_database_exported_from_scopus.csv"
stopifnot(file.exists(csv_path))

M <- convert2df(file = csv_path, dbsource = "scopus", format = "csv")
cat("Data loaded successfully. Number of records:", nrow(M), "\n")

results <- biblioAnalysis(M, sep = ";")

if (!is.null(results$AnnualProduction) && nrow(results$AnnualProduction) > 0) {
  annual_df <- as.data.frame(results$AnnualProduction) %>%
    transmute(
      Year = as.integer(as.character(Year)),
      Articles = as.integer(Articles)
    )
} else if ("PY" %in% names(M) && any(!is.na(M$PY))) {
  tab_py <- as.data.frame(table(Year = as.integer(M$PY)), stringsAsFactors = FALSE)
  annual_df <- tab_py %>%
    transmute(
      Year = as.integer(Year),
      Articles = as.integer(Freq)
    )
} else if ("Year" %in% names(M) && any(!is.na(M$Year))) {
  tab_yr <- as.data.frame(table(Year = as.integer(M$Year)), stringsAsFactors = FALSE)
  annual_df <- tab_yr %>%
    transmute(
      Year = as.integer(Year),
      Articles = as.integer(Freq)
    )
} else {
  stop("No valid publication year data found in the dataset. Please check the input CSV file for the 'PY' or 'Year' column.")
}

annual_df <- annual_df %>%
    filter(!is.na(Year) & !is.na(Articles)) %>%
    arrange(Year)

write.csv(annual_df, "outputs/annual_production.csv", row.names = FALSE)

p_annual <- ggplot(annual_df, aes(x = factor(Year), y = Articles)) +
  geom_col(width = 0.55) +
  geom_text(aes(label = Articles), vjust = -0.4, size = 3.5) +
  labs(
    title = "Annual Scientific Production (2020–2024)",
    subtitle = paste0("Corpus: ", nrow(M), " core documents | Annual Growth Rate: 18.92%"),
    x = "Publication Year",
    y = "Number of Articles"
  ) +
  ylim(0, max(annual_df$Articles, na.rm = TRUE) + 2) +
  theme_minimal(base_size = 11)

ggsave("figs/r_annual_production.png", p_annual, width = 7, height = 4.2, dpi = 300)

top_de <- head(results$DE, 10)
write.csv(as.data.frame(top_de), "outputs/top_author_keywords.csv", row.names = FALSE)
saveRDS(list(M = M, results = results), file = "outputs/bibliometrix_overview.rds")