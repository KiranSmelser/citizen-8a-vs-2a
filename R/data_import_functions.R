# R/data_import_functions.R
# Functions to import main datasets

library(readr)
library(readxl)

# Backward-compatible aliases for legacy single-dataset code paths.
if (!exists("PATH_CITIZEN_DATA", inherits = TRUE) && exists("PATH_CITIZEN_DATA_8A", inherits = TRUE)) {
  PATH_CITIZEN_DATA <- PATH_CITIZEN_DATA_8A
}
if (!exists("PATH_CLASSIFIER", inherits = TRUE) && exists("PATH_CLASSIFIER_8A", inherits = TRUE)) {
  PATH_CLASSIFIER <- PATH_CLASSIFIER_8A
}
if (!exists("PATH_SUPP_DATA", inherits = TRUE) && exists("PATH_SUPP_DATA_8A", inherits = TRUE)) {
  PATH_SUPP_DATA <- PATH_SUPP_DATA_8A
}
if (!exists("PATH_OVERLAP_PATIENTS", inherits = TRUE) && exists("PATH_OVERLAP_PATIENTS_8A", inherits = TRUE)) {
  PATH_OVERLAP_PATIENTS <- PATH_OVERLAP_PATIENTS_8A
}

.normalize_dataset <- function(dataset = "8a") {
  value <- tolower(trimws(as.character(dataset)[1]))
  if (value %in% c("8a", "scn8a", "scn-8a")) return("8a")
  if (value %in% c("2a", "scn2a", "scn-2a")) return("2a")
  if (value %in% c("both", "all")) return("both")
  stop("`dataset` must be one of: '8a', '2a', or 'both'.")
}

.dataset_to_gene <- function(dataset) {
  if (dataset == "8a") return("SCN8A")
  if (dataset == "2a") return("SCN2A")
  NA_character_
}

.get_citizen_path <- function(dataset = "8a") {
  dataset <- .normalize_dataset(dataset)
  if (dataset == "both") {
    stop("Use dataset = '8a' or '2a' for path resolution.")
  }

  if (dataset == "8a") {
    if (!exists("PATH_CITIZEN_DATA_8A", inherits = TRUE)) {
      stop("`PATH_CITIZEN_DATA_8A` was not found in config.R.")
    }
    return(PATH_CITIZEN_DATA_8A)
  }

  if (!exists("PATH_CITIZEN_DATA_2A", inherits = TRUE)) {
    stop("`PATH_CITIZEN_DATA_2A` was not found in config.R.")
  }
  PATH_CITIZEN_DATA_2A
}

.get_classifier_path <- function(dataset = "8a") {
  dataset <- .normalize_dataset(dataset)
  if (dataset == "both") {
    stop("Use dataset = '8a' or '2a' for path resolution.")
  }

  if (dataset == "8a") {
    if (!exists("PATH_CLASSIFIER_8A", inherits = TRUE)) {
      stop("`PATH_CLASSIFIER_8A` was not found in config.R.")
    }
    return(PATH_CLASSIFIER_8A)
  }

  if (!exists("PATH_CLASSIFIER_2A", inherits = TRUE)) {
    stop("`PATH_CLASSIFIER_2A` was not found in config.R.")
  }
  PATH_CLASSIFIER_2A
}

.bind_rows_fill <- function(dfs) {
  all_cols <- unique(unlist(lapply(dfs, names)))
  normalized <- lapply(dfs, function(df) {
    missing_cols <- setdiff(all_cols, names(df))
    if (length(missing_cols) > 0) {
      for (col_name in missing_cols) df[[col_name]] <- NA
    }
    df[all_cols]
  })
  out <- do.call(rbind, normalized)
  rownames(out) <- NULL
  out
}

.read_citizen_file <- function(path, sheet = NULL) {
  ext <- tolower(tools::file_ext(path))
  if (ext == "csv") {
    return(read_csv(path, show_col_types = FALSE))
  }

  if (is.null(sheet)) {
    return(read_excel(path))
  }
  read_excel(path, sheet = sheet)
}

.read_citizen_sheet <- function(sheet, dataset = "8a") {
  dataset <- .normalize_dataset(dataset)
  if (dataset %in% c("8a", "2a")) {
    return(read_excel(.get_citizen_path(dataset), sheet = sheet))
  }

  df_8a <- read_excel(.get_citizen_path("8a"), sheet = sheet)
  df_2a <- read_excel(.get_citizen_path("2a"), sheet = sheet)
  df_8a$dataset <- "8a"
  df_8a$gene <- .dataset_to_gene("8a")
  df_2a$dataset <- "2a"
  df_2a$gene <- .dataset_to_gene("2a")
  .bind_rows_fill(list(df_8a, df_2a))
}

read_supp_data <- function(dataset = "8a") {
  dataset <- .normalize_dataset(dataset)
  if (dataset != "8a") {
    stop("Supplementary group data is currently only configured for dataset = '8a'.")
  }
  data <- read_csv(PATH_SUPP_DATA_8A, show_col_types = FALSE)
  data <- data[, -1]
  data
}

read_citizen_data <- function(dataset = "8a", sheet = NULL) {
  dataset <- .normalize_dataset(dataset)
  if (dataset %in% c("8a", "2a")) {
    return(.read_citizen_file(.get_citizen_path(dataset), sheet = sheet))
  }

  df_8a <- .read_citizen_file(.get_citizen_path("8a"), sheet = sheet)
  df_2a <- .read_citizen_file(.get_citizen_path("2a"), sheet = sheet)
  df_8a$dataset <- "8a"
  df_8a$gene <- .dataset_to_gene("8a")
  df_2a$dataset <- "2a"
  df_2a$gene <- .dataset_to_gene("2a")
  .bind_rows_fill(list(df_8a, df_2a))
}

read_classifier <- function(dataset = "8a") {
  dataset <- .normalize_dataset(dataset)
  if (dataset %in% c("8a", "2a")) {
    return(read_excel(.get_classifier_path(dataset)))
  }

  df_8a <- read_excel(.get_classifier_path("8a"))
  df_2a <- read_excel(.get_classifier_path("2a"))
  df_8a$dataset <- "8a"
  df_8a$gene <- .dataset_to_gene("8a")
  df_2a$dataset <- "2a"
  df_2a$gene <- .dataset_to_gene("2a")
  .bind_rows_fill(list(df_8a, df_2a))
}

read_medication_aggregate <- function(dataset = "8a") {
  .read_citizen_sheet("medication_aggregate", dataset = dataset)
}

read_seizure_history <- function(dataset = "8a") {
  .read_citizen_sheet("seizure_history", dataset = dataset)
}

read_clinical_diagnosis <- function(dataset = "8a") {
  .read_citizen_sheet("clinical_diagnosis", dataset = dataset)
}

read_adverse_effects <- function(dataset = "8a") {
  .read_citizen_sheet("adverse_effects", dataset = dataset)
}

read_hospitalizations <- function(dataset = "8a") {
  .read_citizen_sheet("hospital_admission", dataset = dataset)
}

read_eeg <- function(dataset = "8a") {
  .read_citizen_sheet("diagnostic_procedures", dataset = dataset)
}

read_demographics <- function(dataset = "8a") {
  .read_citizen_sheet("demographics", dataset = dataset)
}

read_overlap_patients <- function(dataset = "8a") {
  dataset <- .normalize_dataset(dataset)
  if (dataset != "8a") {
    stop("Overlap patients data is currently only configured for dataset = '8a'.")
  }
  read_excel(PATH_OVERLAP_PATIENTS_8A)
}
