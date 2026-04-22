# R/functions/cleaning_functions.R
# Functions for Figure 5 and Figure 5a

library(dplyr)
library(readr)
library(stringr)
library(tibble)

source(file.path(".", "R", "config.R"))
source(file.path(".", "R", "data_import_functions.R"))

# Backward-compatible aliases for legacy single-dataset constants.
if (!exists("MEDS_TO_USE", inherits = TRUE) && exists("MEDS_TO_USE_8A", inherits = TRUE)) {
  MEDS_TO_USE <- MEDS_TO_USE_8A
}
if (!exists("ABBREVIATIONS_MEDS", inherits = TRUE) && exists("ABBREVIATIONS_MEDS_8A", inherits = TRUE)) {
  ABBREVIATIONS_MEDS <- ABBREVIATIONS_MEDS_8A
}
if (!exists("PATH_MED_CLASSIFIER", inherits = TRUE) && exists("PATH_MED_CLASSIFIER_8A", inherits = TRUE)) {
  PATH_MED_CLASSIFIER <- PATH_MED_CLASSIFIER_8A
}

# Resolve med-category classifier path for a dataset.
.dataset_med_classifier_path <- function(dataset = "8a") {
  dataset <- .normalize_dataset(dataset)
  if (dataset == "2a" && exists("PATH_MED_CLASSIFIER_2A", inherits = TRUE)) {
    return(PATH_MED_CLASSIFIER_2A)
  }
  if (dataset == "8a" && exists("PATH_MED_CLASSIFIER_8A", inherits = TRUE)) {
    return(PATH_MED_CLASSIFIER_8A)
  }
  PATH_MED_CLASSIFIER
}

# Normalize dataset selector.
.normalize_dataset <- function(dataset = "8a") {
  value <- tolower(trimws(as.character(dataset)[1]))
  if (value %in% c("8a", "scn8a", "scn-8a")) return("8a")
  if (value %in% c("2a", "scn2a", "scn-2a")) return("2a")
  if (value %in% c("both", "all")) return("both")
  stop("`dataset` must be one of: '8a', '2a', or 'both'.")
}

.dataset_abbreviations <- function(dataset = "8a") {
  dataset <- .normalize_dataset(dataset)
  if (dataset == "2a" && exists("ABBREVIATIONS_MEDS_2A", inherits = TRUE)) {
    return(ABBREVIATIONS_MEDS_2A)
  }
  if (exists("ABBREVIATIONS_MEDS_8A", inherits = TRUE)) {
    return(ABBREVIATIONS_MEDS_8A)
  }
  ABBREVIATIONS_MEDS
}

.dataset_meds_regex <- function(dataset = "8a") {
  dataset <- .normalize_dataset(dataset)
  if (dataset == "2a" && exists("MEDS_TO_USE_2A", inherits = TRUE)) {
    return(MEDS_TO_USE_2A)
  }
  if (exists("MEDS_TO_USE_8A", inherits = TRUE)) {
    return(MEDS_TO_USE_8A)
  }
  MEDS_TO_USE
}

# Determine the medications to compare in Figure 5 from the union of
# dataset-specific top medications.
get_figure5_medication_levels <- function(df_med_duration, top_n = 10) {
  .top_meds <- function(df_subset, abbr_map) {
    if (nrow(df_subset) == 0) return(character(0))
    meds <- df_subset %>%
      dplyr::mutate(medication_base = sub(" \\d+$", "", medication)) %>%
      dplyr::distinct(patient_uuid, medication_base) %>%
      dplyr::count(medication_base, name = "patient_count", sort = TRUE) %>%
      dplyr::slice_head(n = top_n) %>%
      dplyr::pull(medication_base)

    as.character(dplyr::recode(meds, !!!abbr_map, .default = meds))
  }

  if (!"dataset" %in% names(df_med_duration)) {
    levels <- .top_meds(df_med_duration, .dataset_abbreviations("8a"))
    return(unique(levels))
  }

  levels_8a <- .top_meds(
    df_med_duration %>% dplyr::filter(dataset == "8a"),
    .dataset_abbreviations("8a")
  )
  levels_2a <- .top_meds(
    df_med_duration %>% dplyr::filter(dataset == "2a"),
    .dataset_abbreviations("2a")
  )

  unique(c(levels_8a, levels_2a))
}

# Clean medication data
clean_medication_data <- function(dataset = "8a") {
  dataset <- .normalize_dataset(dataset)
  df_med <- read_medication_aggregate(dataset = dataset)

  if (!"dataset" %in% names(df_med)) {
    df_med$dataset <- dataset
  } else {
    df_med$dataset <- as.character(df_med$dataset)
  }

  if (!"gene" %in% names(df_med)) {
    df_med$gene <- dplyr::case_when(
      df_med$dataset == "8a" ~ "SCN8A",
      df_med$dataset == "2a" ~ "SCN2A",
      TRUE ~ NA_character_
    )
  } else {
    df_med$gene <- as.character(df_med$gene)
  }

  df_med <- df_med %>%
    mutate(
      medication = ifelse(grepl("ACTH", medication), "ACTH", medication),
      medication = recode(medication,
                          `Epidiolex` = "Epidiolex/CBD",
                          `Cannabidiol` = "Epidiolex/CBD")
    )

  if (dataset == "both") {
    regex_8a <- .dataset_meds_regex("8a")
    regex_2a <- .dataset_meds_regex("2a")
    df_med <- df_med %>%
      dplyr::filter(
        (dataset == "8a" & grepl(regex_8a, medication)) |
          (dataset == "2a" & grepl(regex_2a, medication))
      )
  } else {
    meds_regex <- .dataset_meds_regex(dataset)
    df_med <- df_med %>% dplyr::filter(grepl(meds_regex, medication))
  }

  df_duration <- df_med %>%
    transmute(
      dataset,
      gene,
      patient_uuid,
      medication,
      start_med_age = medication_age_days_firstDate,
      end_med_age   = medication_age_days_lastDate
    ) %>%
    distinct() %>%
    arrange(dataset, patient_uuid, medication, start_med_age, end_med_age) %>%
    group_by(dataset, patient_uuid, medication) %>%
    group_modify(~ merge_intervals(.x)) %>%
    ungroup() %>%
    filter((end_med_age - start_med_age) > 0) %>%
    group_by(dataset, patient_uuid, medication) %>%
    mutate(
      interval_id = row_number(),
      intervals_for_this_med = n()
    ) %>%
    ungroup() %>%
    mutate(
      medication = if_else(intervals_for_this_med > 1,
                           paste0(medication, " ", interval_id),
                           medication)
    )
  return(df_duration)
}

# Merge overlapping intervals for medication duration data
merge_intervals <- function(intervals_df) {
  intervals_df <- intervals_df %>% arrange(start_med_age)

  if (nrow(intervals_df) == 0) {
    return(tibble(start_med_age = numeric(0), end_med_age = numeric(0)))
  }

  current_start <- intervals_df$start_med_age[1]
  current_end   <- intervals_df$end_med_age[1]
  merged_list   <- list()

  if (nrow(intervals_df) > 1) {
    for (i in seq(2, nrow(intervals_df))) {
      s <- intervals_df$start_med_age[i]
      e <- intervals_df$end_med_age[i]

      if (s <= current_end) {
        current_end <- max(current_end, e, na.rm = TRUE)
      } else {
        merged_list[[length(merged_list) + 1]] <- tibble(
          start_med_age = current_start,
          end_med_age   = current_end
        )
        current_start <- s
        current_end   <- e
      }
    }
  }

  merged_list[[length(merged_list) + 1]] <- tibble(
    start_med_age = current_start,
    end_med_age   = current_end
  )

  bind_rows(merged_list)
}

# Prepare med durations for plotting
prepare_medication_durations <- function(
    df_med_duration,
    present_levels = NULL) {
  if (is.null(present_levels)) {
    present_levels <- get_figure5_medication_levels(df_med_duration)
  }

  abbr_8a <- .dataset_abbreviations("8a")
  abbr_2a <- .dataset_abbreviations("2a")

  if ("dataset" %in% names(df_med_duration)) {
    df_durations <- df_med_duration %>%
      mutate(
        medication_base = sub(" \\d+$", "", medication),
        medication      = dplyr::case_when(
          dataset == "2a" ~ dplyr::recode(medication_base, !!!abbr_2a, .default = medication_base),
          TRUE ~ dplyr::recode(medication_base, !!!abbr_8a, .default = medication_base)
        ),
        duration_months = (end_med_age - start_med_age) / 30
      ) %>%
      filter(medication %in% present_levels)
  } else {
    df_durations <- df_med_duration %>%
      mutate(
        medication_base = sub(" \\d+$", "", medication),
        medication      = dplyr::recode(medication_base, !!!abbr_8a, .default = medication_base),
        duration_months = (end_med_age - start_med_age) / 30
      ) %>%
      filter(medication %in% present_levels)
  }

  present_levels <- present_levels[present_levels %in% unique(df_durations$medication)]
  df_durations$medication <- factor(df_durations$medication,
                                    levels  = present_levels,
                                    ordered = TRUE)
  return(df_durations)
}

# Prepare durations by med categories for plotting
prepare_medication_category_durations <- function(
    df_med_duration,
    exclude_categories = c("Steroids"),
    category_levels = c("Sodium Channel Blockers", "GABAergic",
                        "Calcium Channel Blockers", "SVP2A",
                        "Other/Multiple")) {
  .to_med_map <- function(path, dataset_tag = NULL) {
    map <- readr::read_csv(path, show_col_types = FALSE) %>%
      tidyr::pivot_longer(cols = tidyselect::everything(),
                          names_to  = "category",
                          values_to = "medication") %>%
      dplyr::filter(!is.na(medication) & medication != "") %>%
      dplyr::mutate(medication = stringr::str_trim(medication))

    if (!is.null(dataset_tag)) {
      map$dataset <- dataset_tag
    }
    map
  }

  if ("dataset" %in% names(df_med_duration)) {
    map_parts <- list()
    if (any(df_med_duration$dataset == "8a")) {
      map_parts[[length(map_parts) + 1]] <- .to_med_map(
        .dataset_med_classifier_path("8a"),
        dataset_tag = "8a"
      )
    }
    if (any(df_med_duration$dataset == "2a")) {
      map_parts[[length(map_parts) + 1]] <- .to_med_map(
        .dataset_med_classifier_path("2a"),
        dataset_tag = "2a"
      )
    }
    med_map <- dplyr::bind_rows(map_parts)
  } else {
    med_map <- .to_med_map(PATH_MED_CLASSIFIER)
  }

  df_durations_cat <- df_med_duration %>%
    dplyr::mutate(
      medication_base = sub(" \\d+$", "", medication),
      duration_months = (end_med_age - start_med_age) / 30
    )

  if ("dataset" %in% names(df_durations_cat) && ("dataset" %in% names(med_map))) {
    df_durations_cat <- df_durations_cat %>%
      dplyr::left_join(med_map, by = c("dataset", "medication_base" = "medication"))
  } else {
    df_durations_cat <- df_durations_cat %>%
      dplyr::left_join(med_map, by = c("medication_base" = "medication"))
  }

  df_durations_cat <- df_durations_cat %>%
    dplyr::filter(!is.na(category), !(category %in% exclude_categories)) %>%
    dplyr::select(-medication)

  df_durations_cat$category <- factor(df_durations_cat$category,
                                      levels  = category_levels,
                                      ordered = TRUE)

  df_plot_cat <- df_durations_cat %>%
    dplyr::rename(medication = category)

  return(list(
    df_plot_cat     = df_plot_cat,
    category_levels = category_levels
  ))
}
