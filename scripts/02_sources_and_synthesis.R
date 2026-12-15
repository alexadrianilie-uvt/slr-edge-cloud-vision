# 02_sources_and_synthesis.R
# This script performs bibliometric analyses and generates synthesis outputs based on the loaded dataset.

suppressPackageStartupMessages({
  library(bibliometrix)
  library(dplyr)
  library(tidyr)
  library(ggplot2)
})

stopifnot(file.exists("outputs/bibliometrix_overview.rds"))
ov <- readRDS("outputs/bibliometrix_overview.rds")
M <- ov$M

dir.create("outputs", showWarnings = FALSE, recursive = TRUE)
dir.create("figs", showWarnings = FALSE, recursive = TRUE)

save_clean_csv <- function(df, path) {
  if (is.null(df)) return(invisible(NULL))
  df_out <- as.data.frame(df, stringsAsFactors = FALSE)
  list_cols <- vapply(df_out, is.list, logical(1))
  if (any(list_cols)) {
    for (col in names(df_out)[list_cols]) {
      df_out[[col]] <- vapply(
        df_out[[col]],
        function(el) paste(as.character(el), collapse = "; "),
        character(1)
      )
    }
  }
  write.csv(df_out, path, row.names = FALSE)
}

# 1. Bradford's Law Analysis
brad_res <- bradford(M)
if (!is.null(brad_res$table)) {
  save_clean_csv(brad_res$table, "outputs/bradford_law_analysis.csv")
}

tryCatch({
  if (!is.null(brad_res$graph) && inherits(brad_res$graph, "ggplot")) {
    ggsave("figs/r_bradford_law.png", plot = brad_res$graph, width = 7, height = 4.6, dpi = 300)
  } else {
    png("figs/r_bradford_law.png", width = 2100, height = 1400, res = 300)
    print(plot(brad_res))
    dev.off()
  }
}, error = function(e) {
  if (dev.cur() > 1) dev.off()
  message("Bradford plot skipped: ", e$message)
})

# 2. Top Global Citations Analysis (TC) and Local Citations Analysis (CR, if available)
if ("TC" %in% names(M)) {
  M$TC_num <- suppressWarnings(as.numeric(M$TC))
  top_global <- M %>%
    select(any_of(c("AU", "TI", "SO", "PY", "DI", "TC_num"))) %>%
    arrange(desc(TC_num)) %>%
    slice_head(n = 10)
  save_clean_csv(top_global, "outputs/top_global_citations.csv")
}

if ("CR" %in% names(M) && any(!is.na(M$CR) & nzchar(trimws(M$CR)))) {
  tryCatch({
    loc_cit <- localCitations(M, sep = ";")
    if (!is.null(loc_cit$CR)) {
      save_clean_csv(head(as.data.frame(loc_cit$CR), 10), "outputs/top_local_cited_refs.csv")
    }
  }, error = function(e) {
    message("Local citations skipped: ", e$message)
  })
} else {
  message("No valid 'CR' (Cited References) data found in the dataset. Skipping local citations analysis.")
}

# 3. Thematic Map Analysis (Keywords Plus - ID)
kw_field <- "ID"

tm <- tryCatch({
  thematicMap(
    M,
    field    = kw_field,
    n        = 150,
    minfreq  = 2,
    stemming = FALSE,
    size     = 0.5,
    n.labels = 3,
    repel    = TRUE
  )
}, error = function(e) {
  message("Thematic map skipped: ", e$message)
  NULL
})

if (!is.null(tm)) {
  if (!is.null(tm$words)) {
    save_clean_csv(tm$words, "outputs/thematic_map_keywords.csv")
  }
  if (!is.null(tm$map)) {
    tryCatch(
      ggsave("figs/r_thematic_map.png", plot = tm$map, width = 8, height = 6.5, dpi = 300, bg = "white"),
      error = function(e) message("Thematic map image skipped: ", e$message)
    )
  }
}

# 4. Factorial Analysis - MCA (3 clusters)
mca_res <- tryCatch({
  conceptualStructure(
    M,
    field      = kw_field,
    ngrams     = 1,
    method     = "MCA",
    minDegree  = 4,
    clust      = 3,
    k.max      = 5,
    stemming   = FALSE,
    labelsize  = 8,
    documents  = 0,
    graph      = FALSE
  )
}, error = function(e) {
  message("MCA skipped: ", e$message)
  NULL
})

if (!is.null(mca_res)) {
  if (!is.null(mca_res$graph_terms) && inherits(mca_res$graph_terms, "gg")) {
    print(mca_res$graph_terms$labels)
    tryCatch(
      ggsave(
        filename = "figs/r_conceptual_structure_map.png",
        plot     = mca_res$graph_terms,
        width    = 9,
        height   = 8,
        dpi      = 300,
        bg       = "white"
      ),
      error = function(e) message("MCA terms plot skipped: ", e$message)
    )
  }
}

# 5. Affiliations' Production over Time
aff_col <- if ("AU_UN" %in% names(M) && any(!is.na(M$AU_UN) & nzchar(trimws(M$AU_UN)))) "AU_UN" else "C1"

if (aff_col %in% names(M) && "PY" %in% names(M)) {
  aff_df <- M %>%
    filter(!is.na(PY), !is.na(.data[[aff_col]])) %>%
    mutate(
      Year = as.integer(PY),
      Aff_raw = strsplit(as.character(.data[[aff_col]]), ";")
    ) %>%
    unnest(Aff_raw) %>%
    mutate(
      Affiliation = trimws(gsub("\\[.*?\\]", "", Aff_raw)),
      Affiliation = toupper(Affiliation)
    ) %>%
    filter(nzchar(Affiliation), Affiliation != "NA") %>%
    distinct(Year, TI, Affiliation)

  top_affs <- aff_df %>%
    count(Affiliation, sort = TRUE) %>%
    slice_head(n = 6) %>%
    pull(Affiliation)

  if (length(top_affs) > 0) {
    aff_cum <- aff_df %>%
      filter(Affiliation %in% top_affs) %>%
      count(Year, Affiliation, name = "Articles_Year") %>%
      complete(Year = 2020:2024, Affiliation = top_affs, fill = list(Articles_Year = 0)) %>%
      group_by(Affiliation) %>%
      arrange(Year) %>%
      mutate(Articles_Cum = cumsum(Articles_Year)) %>%
      ungroup()

    write.csv(aff_cum, "outputs/affiliations_over_time.csv", row.names = FALSE)

    p_aff <- ggplot(aff_cum, aes(x = factor(Year), y = Articles_Cum, color = Affiliation, group = Affiliation)) +
    geom_line(linewidth = 0.95) +
    geom_point(size = 2) +
    guides(color = guide_legend(ncol = 2, byrow = TRUE)) +
    labs(
        title = "Affiliations' Production over Time",
        x = "Year",
        y = "Articles",
        color = "Affiliation"
    ) +
    theme_minimal(base_size = 11) +
    theme(
        legend.position = "bottom",
        legend.box = "vertical",
        legend.text = element_text(size = 9.5),
        plot.margin = margin(t = 10, r = 16, b = 10, l = 10)
    )

    ggsave("figs/r_affiliations_over_time.png", plot = p_aff, width = 11, height = 6.8, dpi = 300, bg = "white")
  }
}

saveRDS(
  list(brad_res = brad_res, tm = tm, mca_res = mca_res),
  file = "outputs/synthesis_objects.rds"
)