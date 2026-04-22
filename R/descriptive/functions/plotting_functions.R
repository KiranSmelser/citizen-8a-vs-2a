# R/functions/plotting_functions.R
# Functions for Figure 5 and Figure 5a

library(ggplot2)
library(ggstatsplot)
library(RColorBrewer)

# Constants
MED_COLORS <- RColorBrewer::brewer.pal(10, "Set3")

# Box plot of medication durations
plot_medication_duration_boxplot <- function(df, split_by_dataset = FALSE) {
  if (split_by_dataset && ("dataset" %in% names(df))) {
    med_levels <- if (is.factor(df$medication)) levels(df$medication) else unique(as.character(df$medication))
    dataset_levels <- c("8A", "2A")
    combo_levels <- as.vector(t(outer(med_levels, dataset_levels, paste, sep = "\n")))

    plot_df <- df %>%
      dplyr::mutate(
        dataset_label = dplyr::case_when(
          tolower(dataset) == "8a" ~ "8A",
          tolower(dataset) == "2a" ~ "2A",
          TRUE ~ toupper(as.character(dataset))
        ),
        medication_dataset = factor(
          paste0(as.character(medication), "\n", dataset_label),
          levels = combo_levels,
          ordered = TRUE
        )
      ) %>%
      dplyr::filter(!is.na(medication_dataset))

    return(
      suppressWarnings(
        ggstatsplot::ggbetweenstats(
          data                 = plot_df,
          x                    = medication_dataset,
          y                    = duration_months,
          type                 = "robust",
          pairwise.comparisons = FALSE,
          pairwise.display     = "significant",
          p.adjust.method      = "BH",
          ggtheme              = ggplot2::theme_classic(),
          package              = "RColorBrewer",
          palette              = "Set3"
        ) +
          ggplot2::labs(
            x = "Medications",
            y = "Duration on Medication (months)"
          ) +
          ggplot2::coord_cartesian(ylim = c(0, NA))
      )
    )
  }

  suppressWarnings(
    ggstatsplot::ggbetweenstats(
      data                 = df,
      x                    = medication,
      y                    = duration_months,
      type                 = "robust",
      pairwise.comparisons = TRUE,
      pairwise.display     = "significant",
      p.adjust.method      = "BH",
      ggtheme              = ggplot2::theme_classic(),
      package              = "RColorBrewer",
      palette              = "Set3"
    ) +
      ggplot2::labs(
        x = "Medication",
        y = "Duration on Medication (months)"
      ) +
      ggplot2::coord_cartesian(ylim = c(0, NA))
  )
}

# Compare medications between datasets (2A vs 8A)
plot_medication_dataset_comparison <- function(df,
                                               p_adjust_method = "BH") {
  plot_df <- df %>%
    dplyr::mutate(
      dataset_label = dplyr::case_when(
        tolower(dataset) == "8a" ~ "8A",
        tolower(dataset) == "2a" ~ "2A",
        TRUE ~ toupper(as.character(dataset))
      )
    ) %>%
    dplyr::filter(!is.na(duration_months), dataset_label %in% c("8A", "2A"))

  valid_meds <- plot_df %>%
    dplyr::group_by(medication, dataset_label) %>%
    dplyr::summarise(n = dplyr::n(), .groups = "drop") %>%
    dplyr::group_by(medication) %>%
    dplyr::summarise(
      has_both = dplyr::n_distinct(dataset_label) == 2,
      min_n = min(n),
      .groups = "drop"
    ) %>%
    dplyr::filter(has_both, min_n >= 2) %>%
    dplyr::pull(medication)

  if (length(valid_meds) == 0) {
    return(
      ggplot2::ggplot() +
        ggplot2::annotate(
          "text",
          x = 1,
          y = 1,
          label = "No medications have enough 8A and 2A data for comparison."
        ) +
        ggplot2::theme_void()
    )
  }

  med_levels <- if (is.factor(df$medication)) levels(df$medication) else unique(as.character(df$medication))
  med_levels <- med_levels[med_levels %in% valid_meds]

  plot_df <- plot_df %>%
    dplyr::filter(medication %in% med_levels) %>%
    dplyr::mutate(
      medication = factor(medication, levels = med_levels, ordered = TRUE),
      dataset_label = factor(dataset_label, levels = c("8A", "2A"), ordered = TRUE)
    )

  p <- suppressWarnings(
    ggstatsplot::grouped_ggbetweenstats(
      data                 = plot_df,
      x                    = dataset_label,
      y                    = duration_months,
      grouping.var         = medication,
      type                 = "robust",
      pairwise.comparisons = FALSE,
      p.adjust.method      = p_adjust_method,
      ggtheme              = ggplot2::theme_classic(),
      package              = "RColorBrewer",
      palette              = "Set2",
      xlab                 = "Dataset",
      ylab                 = "Duration on Medication (months)",
      plotgrid.args        = list(ncol = 2)
    )
  )

  n_panels <- length(p)
  ncol <- 2
  nrow <- ceiling(n_panels / ncol)
  target_idx <- ((ceiling(nrow / 2) - 1) * ncol) + 1
  target_idx <- min(max(1, target_idx), n_panels)

  for (i in seq_len(n_panels)) {
    p[[i]] <- p[[i]] +
      ggplot2::theme(
        axis.title.x = ggplot2::element_blank(),
        axis.text.x = ggplot2::element_blank(),
        axis.ticks.x = ggplot2::element_blank(),
        axis.title.y = ggplot2::element_blank()
      )
  }

  p[[target_idx]] <- p[[target_idx]] +
    ggplot2::labs(y = "Duration on Medication (months)") +
    ggplot2::theme(axis.title.y = ggplot2::element_text(angle = 90))

  p
}

# Compare medication categories between datasets (2A vs 8A)
plot_medication_category_dataset_comparison <- function(df,
                                                        p_adjust_method = "BH") {
  plot_df <- df %>%
    dplyr::mutate(
      dataset_label = dplyr::case_when(
        tolower(dataset) == "8a" ~ "8A",
        tolower(dataset) == "2a" ~ "2A",
        TRUE ~ toupper(as.character(dataset))
      )
    ) %>%
    dplyr::filter(!is.na(duration_months), dataset_label %in% c("8A", "2A"))

  valid_categories <- plot_df %>%
    dplyr::group_by(medication, dataset_label) %>%
    dplyr::summarise(n = dplyr::n(), .groups = "drop") %>%
    dplyr::group_by(medication) %>%
    dplyr::summarise(
      has_both = dplyr::n_distinct(dataset_label) == 2,
      min_n = min(n),
      .groups = "drop"
    ) %>%
    dplyr::filter(has_both, min_n >= 2) %>%
    dplyr::pull(medication)

  if (length(valid_categories) == 0) {
    return(
      ggplot2::ggplot() +
        ggplot2::annotate(
          "text",
          x = 1,
          y = 1,
          label = "No medication categories have enough 8A and 2A data for comparison."
        ) +
        ggplot2::theme_void()
    )
  }

  plot_df <- plot_df %>%
    dplyr::filter(medication %in% valid_categories) %>%
    dplyr::mutate(
      medication = factor(medication, levels = valid_categories, ordered = TRUE),
      dataset_label = factor(dataset_label, levels = c("8A", "2A"), ordered = TRUE)
    )

  p <- suppressWarnings(
    ggstatsplot::grouped_ggbetweenstats(
      data                 = plot_df,
      x                    = dataset_label,
      y                    = duration_months,
      grouping.var         = medication,
      type                 = "robust",
      pairwise.comparisons = FALSE,
      p.adjust.method      = p_adjust_method,
      ggtheme              = ggplot2::theme_classic(),
      package              = "RColorBrewer",
      palette              = "Set2",
      xlab                 = "Dataset",
      ylab                 = "Duration on Medication (months)",
      plotgrid.args        = list(ncol = 3)
    )
  )

  n_panels <- length(p)
  ncol <- 3
  nrow <- ceiling(n_panels / ncol)
  target_idx <- ((ceiling(nrow / 2) - 1) * ncol) + 1
  target_idx <- min(max(1, target_idx), n_panels)

  for (i in seq_len(n_panels)) {
    p[[i]] <- p[[i]] +
      ggplot2::theme(
        axis.title.x = ggplot2::element_blank(),
        axis.text.x = ggplot2::element_blank(),
        axis.ticks.x = ggplot2::element_blank(),
        axis.title.y = ggplot2::element_blank()
      )
  }

  p[[target_idx]] <- p[[target_idx]] +
    ggplot2::labs(y = "Duration on Medication (months)") +
    ggplot2::theme(axis.title.y = ggplot2::element_text(angle = 90))

  p
}
