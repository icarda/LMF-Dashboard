# ==============================================================================
# LMF Selection Index Dashboard
# ==============================================================================
#
# A single-file R Shiny application that implements a Livestock and Methane
# Forage (LMF) Selection Index Dashboard. This tool enables researchers to:
#
#   1. Upload raw multi-trial accession data (CSV, TSV, Excel)
#   2. Map dataset columns to semantic roles (accession ID, trial ID, traits)
#   3. Aggregate replicated observations into accession-level best estimates
#   4. Configure classification thresholds and scoring weights
#   5. Calculate selection indices across four predefined selection approaches
#   6. Display ranked results in sortable, filterable tables
#   7. Visualize accession distribution via interactive scatter plots
#   8. Diagnose data quality issues
#   9. Export complete results as a multi-sheet Excel workbook
#
# The application replaces an Excel-based workflow, providing an interactive
# interface for the complete LMF selection index analysis pipeline.
#
# ==============================================================================

# --- Install Missing Packages -------------------------------------------------

# required_packages <- c(
#   "shiny", "bslib", "shinyjs", "dplyr", "tidyr", "readr", "readxl", "openxlsx2",
#   "DT", "ggplot2", "ggExtra", "patchwork", "plotly", "lme4", "emmeans"
# )
# 
# missing_packages <- required_packages[!vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)]
# 
# if (length(missing_packages) > 0) {
#   install.packages(missing_packages)
# }

# --- Package Loading ----------------------------------------------------------

library(shiny)
library(shinyjs)
library(bslib)
library(dplyr)
library(tidyr)
library(readr)
library(readxl)
library(openxlsx2)
library(DT)
library(ggplot2)
library(ggExtra)
library(patchwork)
library(plotly)
library(lme4)
library(emmeans)

# --- Global Options -----------------------------------------------------------

options(shiny.maxRequestSize = 50 * 1024^2)  # 50 MB upload limit

# --- Standalone Functions -----------------------------------------------------
# (Defined at the top level so they can be sourced and tested independently)

#' Parse an uploaded file and return a data.frame
#'
#' Reads a user-uploaded file (CSV, TSV, or Excel) and returns its contents
#' as a data.frame. The file format is detected from the extension of the
#' original file name. The first row is treated as column headers.
#'
#' @param file_path Character. Temporary file path from Shiny file input.
#' @param file_name Character. Original file name (used to detect format).
#' @return A data.frame with all columns as-is from the file, OR a list with
#'   element \code{error} containing an error message string.
#' @details Detects format from extension: .csv/.tsv → readr; .xlsx/.xls → readxl.
#'          First row is treated as headers. Returns error message on failure.
#'          Error conditions handled:
#'          - Unsupported file extension
#'          - File with zero data rows (headers only)
#'          - Parse failures (encoding errors, file corruption)
parse_upload <- function(file_path, file_name) {
  # Extract file extension (lowercase, without dot)
  ext <- tolower(tools::file_ext(file_name))

  # Validate supported formats
  supported_formats <- c("csv", "tsv", "xlsx", "xls")
  if (!(ext %in% supported_formats)) {
    return(list(error = "Unsupported file format. Please upload a CSV, TSV, .xlsx, or .xls file."))
  }

  # Attempt to read the file based on detected format
  df <- tryCatch(
    {
      if (ext == "csv") {
        readr::read_csv(file_path, col_names = TRUE, show_col_types = FALSE)
      } else if (ext == "tsv") {
        readr::read_tsv(file_path, col_names = TRUE, show_col_types = FALSE)
      } else if (ext %in% c("xlsx", "xls")) {
        readxl::read_excel(file_path, sheet = 1, col_names = TRUE)
      }
    },
    error = function(e) {
      return(NULL)
    }
  )

  # Handle parse failure

  if (is.null(df)) {
    return(list(error = "Unable to read the file. Please verify the file integrity and encoding."))
  }

  # Convert tibble to plain data.frame
  df <- as.data.frame(df)

  # Check for empty file (0 data rows)
  if (nrow(df) == 0) {
    return(list(error = "The uploaded file contains no data rows (only headers detected)."))
  }

  return(df)
}

#' Validate whether a column contains a sufficient proportion of numeric values
#'
#' Checks if at least 50% of non-missing values in a column can be coerced to
#' numeric. Missing values (NA, blank "", or whitespace-only strings) are excluded
#' from both the numerator and denominator of the proportion calculation.
#'
#' @param x A vector (typically character) representing a column from a data.frame.
#' @return Logical. TRUE if the proportion of successfully numeric-coercible
#'   non-missing values is >= 0.5, or if all values are missing. FALSE otherwise.
#' @details
#'   - NA, blank (""), and whitespace-only strings are treated as missing and
#'     excluded from the check (not counted as non-numeric failures).
#'   - Remaining non-missing values are tested via suppressWarnings(as.numeric(x)).
#'   - If all values are missing (count_non_missing == 0), returns TRUE.
#' @examples
#' validate_numeric_column(c("1", "2", "abc", NA, ""))
#' # 3 non-missing: "1", "2", "abc"; 2 numeric out of 3 => 0.67 >= 0.5 => TRUE
#'
#' validate_numeric_column(c("abc", "def", "ghi"))
#' # 3 non-missing, 0 numeric => 0/3 = 0 < 0.5 => FALSE
validate_numeric_column <- function(x) {
  # Convert to character to handle mixed-type inputs uniformly
  x <- as.character(x)

  # Identify missing values: NA, blank, or whitespace-only
  is_missing <- is.na(x) | trimws(x) == ""

  # Extract non-missing values
  non_missing <- x[!is_missing]

  # Edge case: if all values are missing, return TRUE (no non-numeric failures)
  count_non_missing <- length(non_missing)
  if (count_non_missing == 0) {
    return(TRUE)
  }

  # Attempt numeric coercion on non-missing values
  numeric_values <- suppressWarnings(as.numeric(non_missing))

  # Count how many successfully converted (non-NA after coercion)
  count_numeric <- sum(!is.na(numeric_values))

  # Compute proportion and check threshold
  proportion <- count_numeric / count_non_missing
  return(proportion >= 0.5)
}

#' Aggregate Accession-Level Estimates from Raw Multi-Trial Data
#'
#' Groups raw observations by accession and computes summary statistics for each
#' numerical trait and categorical grouping variable. Returns a best-estimate
#' dataset (one row per accession) and a quality-control dataset with variability
#' and replication metrics.
#'
#' @param raw_data data.frame. The uploaded raw data containing per-accession,
#'   per-trial observations.
#' @param accession_col Character. Name of the column containing the accession
#'   (genotype) identifier.
#' @param trial_col Character. Name of the column containing the trial/run
#'   identifier.
#' @param trait_cols Character vector. Names of numerical trait columns to
#'   aggregate (e.g., CH4_Intensity, TDDM).
#' @param group_cols Character vector. Names of categorical/grouping columns
#'   (e.g., Functional_Group, Taxonomic_Name). May be empty (character(0)).
#' @return A named list with two elements:
#'   \describe{
#'     \item{estimates}{data.frame with one row per unique accession. Contains
#'       the accession ID column, the arithmetic mean of each trait (NA when all
#'       observations are NA), and the modal value for each grouping variable.}
#'     \item{qc}{data.frame with one row per unique accession. Contains the
#'       accession ID column, sample standard deviation (sd_{trait}, NA when
#'       n=1), and count of non-missing observations (n_obs_{trait}) for each
#'       trait.}
#'   }
aggregate_accessions <- function(raw_data, accession_col, trial_col, trait_cols, group_cols) {
  # Get unique accessions preserving original order of appearance
  accessions <- unique(raw_data[[accession_col]])

  # Initialize output data.frames
  estimates <- data.frame(accession = accessions, stringsAsFactors = FALSE)
  names(estimates)[1] <- accession_col

  qc <- data.frame(accession = accessions, stringsAsFactors = FALSE)
  names(qc)[1] <- accession_col

  # Split raw data by accession for efficient grouped computation
  split_data <- split(raw_data, raw_data[[accession_col]])

  # --- Aggregate numerical trait columns ---
  for (trait in trait_cols) {
    trait_means <- vapply(accessions, function(acc) {
      values <- split_data[[as.character(acc)]][[trait]]
      non_na <- values[!is.na(values)]
      if (length(non_na) == 0L) {
        return(NA_real_)
      }
      mean(non_na)
    }, numeric(1))

    trait_sds <- vapply(accessions, function(acc) {
      values <- split_data[[as.character(acc)]][[trait]]
      non_na <- values[!is.na(values)]
      if (length(non_na) <= 1L) {
        return(NA_real_)
      }
      sd(non_na)
    }, numeric(1))

    trait_nobs <- vapply(accessions, function(acc) {
      values <- split_data[[as.character(acc)]][[trait]]
      sum(!is.na(values))
    }, integer(1))

    estimates[[trait]] <- trait_means
    qc[[paste0("sd_", trait)]] <- trait_sds
    qc[[paste0("n_obs_", trait)]] <- trait_nobs
  }

  # --- Aggregate categorical/grouping columns ---
  for (gcol in group_cols) {
    group_modes <- vapply(accessions, function(acc) {
      values <- split_data[[as.character(acc)]][[gcol]]
      # Remove NA values before computing mode
      values <- values[!is.na(values)]
      if (length(values) == 0L) {
        return(NA_character_)
      }
      # table() preserves order of first occurrence; sort decreasing picks
      # the most frequent value with first-encountered tie-break
      freq_table <- sort(table(values), decreasing = TRUE)
      names(freq_table)[1]
    }, character(1))

    estimates[[gcol]] <- group_modes
  }

  list(estimates = estimates, qc = qc)
}

#' Calculate Selection Index Across Four Selection Approaches
#'
#' Computes reference baseline, CH4 decrease percentages, classifies accessions
#' into CH4 and TDDM categories, calculates Z-scores and composite scores within
#' each selection approach subset, assigns competition rankings, and computes
#' additional reduction metrics (CH4_8h, CH4_24h, Benchmark vs Control).
#'
#' @param estimates data.frame. Accession-level estimates with columns for
#'        CH4_Intensity and TDDM at minimum. Must contain a column named
#'        "ch4_intensity" and "tddm" (or the mapped column names).
#' @param config list. Configuration parameters:
#'   - ch4_col: character. Name of CH4 Intensity column in estimates
#'   - tddm_col: character. Name of TDDM column in estimates
#'   - accession_col: character. Name of accession ID column
#'   - ch4_low_threshold: numeric (percentage, e.g. 35)
#'   - ch4_medium_threshold: numeric (percentage, e.g. 20)
#'   - tddm_high_cutoff: numeric (mg/g, e.g. 60)
#'   - reference_baseline_pct: numeric (percentage, e.g. 10)
#'   - reference_control_id: character (e.g. "ABC-18447-1")
#'   - weights: named list of 4 approaches, each with w1 and w2
#'     - cat_1a = list(w1 = 2, w2 = 1)
#'     - cat_1b = list(w1 = 2, w2 = 1)
#'     - cat_2  = list(w1 = 1, w2 = 0)
#'     - cat_3  = list(w1 = 1, w2 = 2)
#'   - ch4_8h_col: character or NULL (column name for CH4 8h data)
#'   - ch4_24h_col: character or NULL (column name for CH4 24h data)
#' @return A named list with:
#'   - all_estimates: data.frame with CH4_Decrease_Pct, categories, Z-scores,
#'                    composite scores for each approach
#'   - approach_results: named list of 4 data.frames (cat_1a, cat_1b, cat_2, cat_3),
#'                       each filtered and ranked by Overall_Rank
#'   - reference_baseline_avg: numeric
calculate_selection_index <- function(estimates, config) {
  # Extract configuration parameters
  ch4_col <- config$ch4_col
  tddm_col <- config$tddm_col
  accession_col <- config$accession_col
  ch4_low_threshold <- config$ch4_low_threshold
  ch4_medium_threshold <- config$ch4_medium_threshold
  tddm_high_cutoff <- config$tddm_high_cutoff
  reference_baseline_pct <- config$reference_baseline_pct
  reference_control_id <- config$reference_control_id
  weights <- config$weights
  ch4_8h_col <- config$ch4_8h_col
  ch4_24h_col <- config$ch4_24h_col

  # Work on a copy of estimates
  df <- estimates

  # --- Step 1: Compute Reference Baseline Average ---
  ch4_values <- df[[ch4_col]]
  n_total <- length(ch4_values)
  n_top <- ceiling(n_total * reference_baseline_pct / 100)
  # Sort descending and take top n_top values

  sorted_ch4 <- sort(ch4_values, decreasing = TRUE, na.last = TRUE)
  top_values <- sorted_ch4[seq_len(n_top)]
  reference_baseline_avg <- mean(top_values, na.rm = TRUE)

  # --- Step 2: Compute CH4 Decrease Percentage ---
  df$CH4_Decrease_Pct <- ((reference_baseline_avg - df[[ch4_col]]) / reference_baseline_avg) * 100

  # --- Step 3: Classify CH4 Category ---
  df$CH4_Category <- ifelse(
    df$CH4_Decrease_Pct >= ch4_low_threshold, "Low",
    ifelse(df$CH4_Decrease_Pct >= ch4_medium_threshold, "Medium", "High")
  )

  # --- Step 4: Classify TDDM Category ---
  df$TDDM_Category <- ifelse(df[[tddm_col]] >= tddm_high_cutoff, "High", "Not High")

  # --- Step 5: CH4_8h Reduction Percentage ---
  if (!is.null(ch4_8h_col) && ch4_8h_col %in% names(df)) {
    mean_ch4_8h <- mean(df[[ch4_8h_col]], na.rm = TRUE)
    df$CH4_8h_Reduction_Pct <- ((mean_ch4_8h - df[[ch4_8h_col]]) / mean_ch4_8h) * 100
  } else {
    df$CH4_8h_Reduction_Pct <- NA_real_
  }

  # --- Step 6: CH4_24h Reduction Percentage ---
  if (!is.null(ch4_24h_col) && ch4_24h_col %in% names(df)) {
    mean_ch4_24h <- mean(df[[ch4_24h_col]], na.rm = TRUE)
    df$CH4_24h_Reduction_Pct <- ((mean_ch4_24h - df[[ch4_24h_col]]) / mean_ch4_24h) * 100
  } else {
    df$CH4_24h_Reduction_Pct <- NA_real_
  }

  # --- Step 7: Benchmark vs Control ---
  control_rows <- df[[accession_col]] == reference_control_id
  if (any(control_rows, na.rm = TRUE)) {
    control_ch4 <- df[[ch4_col]][which(control_rows)[1]]
    df$Benchmark_vs_Control <- ((control_ch4 - df[[ch4_col]]) / control_ch4) * 100
  } else {
    df$Benchmark_vs_Control <- NA_real_
  }

  # --- Step 8: Define approach filtering criteria ---
  approach_filters <- list(
    cat_1a = function(d) d$CH4_Category == "Low" & d$TDDM_Category == "High",
    cat_1b = function(d) d$CH4_Category == "Medium" & d$TDDM_Category == "High",
    cat_2  = function(d) (d$CH4_Category == "Low" | d$CH4_Category == "Medium") & d$TDDM_Category == "Not High",
    cat_3  = function(d) d$CH4_Category == "High" & d$TDDM_Category == "High",
    cat_4  = function(d) d$CH4_Category == "High" & d$TDDM_Category == "Not High"
  )

  # --- Step 9: For each approach, filter, compute Z-scores, composite, rank ---
  approach_names <- c("cat_1a", "cat_1b", "cat_2", "cat_3", "cat_4")

  # Compute Z-scores using the WHOLE dataset (matching Excel formula)
  # Z_Score_TDDM = (TDDM - mean(TDDM)) / sd(TDDM)
  # Z_Score_CH4 = -1 * (CH4 - mean(CH4)) / sd(CH4)  (negated: lower CH4 is better)
  all_ch4 <- df[[ch4_col]]
  all_tddm <- df[[tddm_col]]

  mean_ch4_all <- mean(all_ch4, na.rm = TRUE)
  sd_ch4_all <- sd(all_ch4, na.rm = TRUE)
  mean_tddm_all <- mean(all_tddm, na.rm = TRUE)
  sd_tddm_all <- sd(all_tddm, na.rm = TRUE)

  # Compute global Z-scores for all accessions
  if (is.na(sd_ch4_all) || sd_ch4_all == 0) {
    df$Z_Score_CH4 <- rep(0, nrow(df))
  } else {
    df$Z_Score_CH4 <- -1 * (all_ch4 - mean_ch4_all) / sd_ch4_all
  }

  if (is.na(sd_tddm_all) || sd_tddm_all == 0) {
    df$Z_Score_TDDM <- rep(0, nrow(df))
  } else {
    df$Z_Score_TDDM <- (all_tddm - mean_tddm_all) / sd_tddm_all
  }

  # Initialize composite and rank columns for all_estimates
  for (app_name in approach_names) {
    df[[paste0("Composite_", app_name)]] <- NA_real_
    df[[paste0("Rank_", app_name)]] <- NA_integer_
  }

  approach_results <- list()

  for (app_name in approach_names) {
    # Get filter mask
    mask <- approach_filters[[app_name]](df)
    # Handle NA in mask (from NA categories)
    mask[is.na(mask)] <- FALSE
    subset_indices <- which(mask)
    subset_df <- df[subset_indices, , drop = FALSE]

    w1 <- weights[[app_name]]$w1
    w2 <- weights[[app_name]]$w2

    n_subset <- nrow(subset_df)

    if (n_subset < 2) {
      # Edge case: fewer than 2 accessions - composite = NA
      composite <- rep(NA_real_, n_subset)
      ranks <- rep(NA_integer_, n_subset)
    } else {
      # Use global Z-scores (already computed above) for composite
      z_ch4 <- subset_df$Z_Score_CH4
      z_tddm <- subset_df$Z_Score_TDDM

      # Composite score
      composite <- w1 * z_ch4 + w2 * z_tddm

      # Competition ranking (descending, highest = rank 1)
      ranks <- rank(-composite, ties.method = "min")
    }

    # Store composite and rank back into main df for all_estimates
    if (n_subset > 0) {
      df[[paste0("Composite_", app_name)]][subset_indices] <- composite
      df[[paste0("Rank_", app_name)]][subset_indices] <- ranks
    }

    # Build approach result data.frame
    result_df <- subset_df
    result_df$Z_Score_CH4 <- subset_df$Z_Score_CH4
    result_df$Z_Score_TDDM <- subset_df$Z_Score_TDDM
    result_df$Composite_Score <- composite
    result_df$Overall_Rank <- ranks

    # Sort by Overall_Rank ascending (best first)
    if (n_subset > 0 && !all(is.na(ranks))) {
      result_df <- result_df[order(result_df$Overall_Rank), , drop = FALSE]
    }

    approach_results[[app_name]] <- result_df
  }

  # --- Return results ---
  list(
    all_estimates = df,
    approach_results = approach_results,
    reference_baseline_avg = reference_baseline_avg
  )
}

#' Compute Data Quality Diagnostics
#'
#' Generates a comprehensive set of data quality metrics and reference control
#' verification results from the raw uploaded data and aggregated accession
#' estimates. Used to populate the diagnostic panel and the diagnostics sheet
#' in the exported workbook.
#'
#' @param raw_data data.frame. Original uploaded data containing per-accession,
#'   per-trial observations.
#' @param estimates data.frame. Aggregated accession-level estimates (one row
#'   per unique accession).
#' @param mapping list. Column mapping configuration with elements:
#'   \describe{
#'     \item{accession_col}{character. Name of the accession ID column.}
#'     \item{trial_col}{character. Name of the trial/run ID column.}
#'     \item{trait_cols}{character vector. Names of mapped numerical trait columns.}
#'   }
#' @param config list. Configuration parameters with element:
#'   \describe{
#'     \item{reference_control_id}{character. The accession identifier designated
#'       as the reference control (e.g., "ABC-18447-1").}
#'   }
#' @return A named list with the following elements:
#'   \describe{
#'     \item{n_records}{integer. Total number of rows in the raw data.}
#'     \item{n_accessions}{integer. Number of unique accessions.}
#'     \item{n_trials}{integer. Number of unique trials/runs.}
#'     \item{obs_per_accession}{list with elements min (integer), median (numeric),
#'       max (integer) summarising the distribution of observation counts per accession.}
#'     \item{missing_per_trait}{named integer vector. Count of missing (NA or blank)
#'       values per mapped trait in the raw data.}
#'     \item{sd_per_trait}{named numeric vector. Standard deviation of each trait
#'       across all accession estimates.}
#'     \item{control_in_trials}{named logical vector. For each trial, TRUE if the
#'       reference control is present, FALSE otherwise. NULL if control not found at all.}
#'     \item{control_missing_trials}{character vector. Trial names where the reference
#'       control accession is absent. NULL if control not found at all.}
#'     \item{low_replication_count}{integer. Number of accessions with fewer than
#'       2 total observations in the raw data.}
#'     \item{control_error}{character or NULL. Error message if the reference control
#'       accession is not found in any record of the raw data; NULL otherwise.}
#'   }
compute_diagnostics <- function(raw_data, estimates, mapping, config) {
  accession_col <- mapping$accession_col
  trial_col <- mapping$trial_col
  trait_cols <- mapping$trait_cols
  reference_control_id <- config$reference_control_id


  # --- Basic counts ---
  n_records <- nrow(raw_data)
  n_accessions <- length(unique(raw_data[[accession_col]]))
  n_trials <- length(unique(raw_data[[trial_col]]))

  # --- Observations per accession summary ---
  obs_counts <- table(raw_data[[accession_col]])
  obs_per_accession <- list(
    min = as.integer(min(obs_counts)),
    median = median(as.numeric(obs_counts)),
    max = as.integer(max(obs_counts))
  )

  # --- Missing values per trait (NA or blank/empty string) ---
  missing_per_trait <- vapply(trait_cols, function(trait) {
    values <- raw_data[[trait]]
    # Count NA values
    na_count <- sum(is.na(values))
    # Count blank/empty string values (only for character columns)
    if (is.character(values)) {
      blank_count <- sum(trimws(values) == "", na.rm = TRUE)
    } else {
      blank_count <- 0L
    }
    as.integer(na_count + blank_count)
  }, integer(1))
  names(missing_per_trait) <- trait_cols

  # --- SD per trait across accession estimates ---
  sd_per_trait <- vapply(trait_cols, function(trait) {
    if (trait %in% names(estimates)) {
      sd(estimates[[trait]], na.rm = TRUE)
    } else {
      NA_real_
    }
  }, numeric(1))
  names(sd_per_trait) <- trait_cols

  # --- Reference control verification ---
  control_error <- NULL
  control_in_trials <- NULL
  control_missing_trials <- NULL

  if (!is.null(reference_control_id) && nzchar(reference_control_id)) {
    # Check if control exists anywhere in the data
    control_present <- reference_control_id %in% raw_data[[accession_col]]

    if (!control_present) {
      control_error <- paste0(
        "Reference control '", reference_control_id,
        "' was not found in the dataset."
      )
    } else {
      # For each trial, check if the control accession appears
      trials <- unique(raw_data[[trial_col]])
      control_in_trials <- vapply(trials, function(trial) {
        trial_data <- raw_data[raw_data[[trial_col]] == trial, , drop = FALSE]
        reference_control_id %in% trial_data[[accession_col]]
      }, logical(1))
      names(control_in_trials) <- trials

      # Identify trials where control is missing
      control_missing_trials <- names(control_in_trials[!control_in_trials])
    }
  }

  # --- Low replication count (accessions with < 2 observations) ---
  low_replication_count <- as.integer(sum(obs_counts < 2))

  # --- Trial connectivity ---
  # Connectivity measures how well trials are linked through shared accessions.
  # Two trials are "connected" if they share at least one common accession.
  # We compute a trial-by-trial connectivity matrix and summarise.
  trials <- unique(raw_data[[trial_col]])
  n_tr <- length(trials)
  
  if (n_tr > 1) {
    # For each trial, get the set of accessions
    trial_accessions <- lapply(trials, function(tr) {
      unique(raw_data[[accession_col]][raw_data[[trial_col]] == tr])
    })
    names(trial_accessions) <- trials
    
    # Build connectivity matrix: number of shared accessions between each pair
    connectivity_matrix <- matrix(0L, nrow = n_tr, ncol = n_tr,
                                  dimnames = list(trials, trials))
    for (i in seq_len(n_tr)) {
      for (j in seq_len(n_tr)) {
        connectivity_matrix[i, j] <- length(intersect(trial_accessions[[i]], trial_accessions[[j]]))
      }
    }
    
    # Summary: for each trial pair, how many shared accessions
    shared_counts <- connectivity_matrix[upper.tri(connectivity_matrix)]
    trial_connectivity <- list(
      matrix = connectivity_matrix,
      all_connected = all(shared_counts > 0),
      min_shared = min(shared_counts),
      max_shared = max(shared_counts),
      mean_shared = round(mean(shared_counts), 1),
      disconnected_pairs = sum(shared_counts == 0),
      total_pairs = length(shared_counts)
    )
  } else {
    trial_connectivity <- NULL
  }

  # --- Return diagnostics named list ---
  list(
    n_records = n_records,
    n_accessions = n_accessions,
    n_trials = n_trials,
    obs_per_accession = obs_per_accession,
    missing_per_trait = missing_per_trait,
    sd_per_trait = sd_per_trait,
    control_in_trials = control_in_trials,
    control_missing_trials = control_missing_trials,
    low_replication_count = low_replication_count,
    control_error = control_error,
    trial_connectivity = trial_connectivity
  )
}


#' Calculate Technical-Replicate CV% for Each Trait
#'
#' Computes the coefficient of variation (CV%) within each accession x trial
#' combination for each numerical trait. CV% = 100 * SD / abs(mean).
#'
#' @param raw_data data.frame. The uploaded raw data.
#' @param trait_cols Character vector. Names of numerical trait columns.
#' @param accession_col Character. Name of the accession ID column.
#' @param trial_col Character. Name of the trial/run ID column.
#' @return A data.frame with one row per trait and summary statistics:
#'   trait, groups, groups_with_cv, groups_lt_3_obs, mean_cv_percent,
#'   median_cv_percent, sd_cv_percent, q90_cv_percent.
calculate_trait_cv <- function(raw_data, trait_cols, accession_col, trial_col) {
  cv_summary <- lapply(trait_cols, function(trait) {
    cv_by_group <- raw_data %>%
      dplyr::group_by(
        id_lab = .data[[accession_col]],
        batch = .data[[trial_col]]
      ) %>%
      dplyr::summarise(
        n_samples = sum(!is.na(.data[[trait]])),
        mean_value = mean(.data[[trait]], na.rm = TRUE),
        sd_value = sd(.data[[trait]], na.rm = TRUE),
        cv_percent = ifelse(
          n_samples >= 2 & mean_value != 0,
          100 * sd_value / abs(mean_value),
          NA_real_
        ),
        .groups = "drop"
      )

    data.frame(
      Trait = trait,
      Groups = nrow(cv_by_group),
      Groups_with_CV = sum(!is.na(cv_by_group$cv_percent)),
      Groups_lt_3_obs = sum(cv_by_group$n_samples < 3),
      Mean_CV_Pct = round(mean(cv_by_group$cv_percent, na.rm = TRUE), 3),
      Median_CV_Pct = round(median(cv_by_group$cv_percent, na.rm = TRUE), 3),
      SD_CV_Pct = round(sd(cv_by_group$cv_percent, na.rm = TRUE), 3),
      Q90_CV_Pct = round(as.numeric(quantile(cv_by_group$cv_percent, 0.90, na.rm = TRUE)), 3),
      stringsAsFactors = FALSE
    )
  })

  dplyr::bind_rows(cv_summary)
}


#' Compute BLUEs, Variance Components, and Average LSD Using Mixed Models
#'
#' For each trait, fits a mixed model with accession as fixed effect and trial
#' as random effect. Extracts BLUEs (best linear unbiased estimates) via emmeans,
#' computes variance components from a random-effects-only model, and calculates
#' the average LSD for pairwise comparisons.
#'
#' @param raw_data data.frame. The uploaded raw data with multiple observations
#'   per accession across trials.
#' @param trait_cols Character vector. Names of numerical trait columns.
#' @param accession_col Character. Name of the accession ID column.
#' @param trial_col Character. Name of the trial/run ID column.
#' @return A named list with:
#'   - blues: data.frame with one row per accession, columns for each trait BLUE
#'   - variance_components: data.frame with variance sources per trait
#'   - avg_lsd: named numeric vector of average LSD per trait
#'   - errors: character vector of traits that failed model fitting
compute_blues <- function(raw_data, trait_cols, accession_col, trial_col) {
  # Ensure factors
  raw_data[[accession_col]] <- factor(raw_data[[accession_col]])
  raw_data[[trial_col]] <- factor(raw_data[[trial_col]])

  blues_list <- list()
  variance_list <- list()
  lsd_values <- c()
  outlier_list <- list()
  residual_diag_list <- list()
  errors <- character(0)

  for (trait in trait_cols) {
    tryCatch({
      # Skip if trait has too few non-NA values
      non_na_count <- sum(!is.na(raw_data[[trait]]))
      if (non_na_count < 5) {
        errors <- c(errors, paste0(trait, " (insufficient data)"))
        next
      }

      # Model 1: random-effects only for variance components
      formula_vc <- as.formula(paste0("`", trait, "` ~ (1 | `", accession_col, "`) + (1 | `", trial_col, "`)"))
      model_vc <- lme4::lmer(formula_vc, data = raw_data, REML = TRUE)

      vc <- as.data.frame(lme4::VarCorr(model_vc))
      total_var <- sum(vc$vcov)
      vc_df <- data.frame(
        Trait = trait,
        Source = vc$grp,
        Variance = round(vc$vcov, 4),
        Pct_of_Total = round(100 * vc$vcov / total_var, 2),
        stringsAsFactors = FALSE
      )
      variance_list[[trait]] <- vc_df

      # Model 2: accession fixed, trial random for BLUEs
      formula_blue <- as.formula(paste0("`", trait, "` ~ `", accession_col, "` + (1 | `", trial_col, "`)"))
      model_blue <- lme4::lmer(formula_blue, data = raw_data, REML = TRUE)

      # Outlier detection from BLUEs model residuals
      resid_vals <- residuals(model_blue)
      fitted_vals <- fitted(model_blue)
      std_resid <- resid_vals / sd(resid_vals, na.rm = TRUE)
      non_na_idx <- which(!is.na(raw_data[[trait]]))

      # Store residual diagnostics for plots
      resid_diag <- data.frame(
        Trait = trait,
        Residual = resid_vals,
        Fitted = fitted_vals,
        Std_Residual = std_resid,
        Accession = as.character(raw_data[[accession_col]][non_na_idx]),
        Trial = as.character(raw_data[[trial_col]][non_na_idx]),
        Value = raw_data[[trait]][non_na_idx],
        stringsAsFactors = FALSE
      )
      residual_diag_list[[trait]] <- resid_diag

      # Flag outliers: |standardized residual| > 3
      outlier_mask <- abs(std_resid) > 3
      if (any(outlier_mask)) {
        outlier_rows <- non_na_idx[outlier_mask]
        outlier_df <- data.frame(
          Trait = trait,
          Row = outlier_rows,
          Accession = as.character(raw_data[[accession_col]][outlier_rows]),
          Trial = as.character(raw_data[[trial_col]][outlier_rows]),
          Value = raw_data[[trait]][outlier_rows],
          Fitted = round(fitted_vals[outlier_mask], 3),
          Std_Residual = round(std_resid[outlier_mask], 2),
          stringsAsFactors = FALSE
        )
        outlier_list[[trait]] <- outlier_df
      }

      # Extract BLUEs via emmeans
      blues_emm <- emmeans::emmeans(model_blue, as.formula(paste0("~ `", accession_col, "`")), lmer.df = "asymptotic")
      blues_df <- as.data.frame(summary(blues_emm))

      # Compute average LSD
      vcov_mat <- vcov(blues_emm)
      pairwise_se <- sqrt(outer(diag(vcov_mat), diag(vcov_mat), "+") - 2 * as.matrix(vcov_mat))
      pairwise_se_vals <- pairwise_se[upper.tri(pairwise_se)]
      df_val <- summary(blues_emm)$df[1]
      avg_lsd <- signif(mean(qt(0.975, df = df_val) * pairwise_se_vals, na.rm = TRUE), 4)
      lsd_values[trait] <- avg_lsd

      # Store BLUEs
      blue_result <- data.frame(
        accession = blues_df[[accession_col]],
        value = blues_df$emmean,
        se = blues_df$SE,
        stringsAsFactors = FALSE
      )
      names(blue_result) <- c(accession_col, trait, paste0(trait, "_SE"))
      blues_list[[trait]] <- blue_result

    }, error = function(e) {
      errors <<- c(errors, paste0(trait, " (", e$message, ")"))
    })
  }

  # Merge all BLUE estimates into one data.frame
  if (length(blues_list) > 0) {
    blues_merged <- Reduce(function(x, y) merge(x, y, by = accession_col, all = TRUE), blues_list)
  } else {
    blues_merged <- data.frame()
  }

  # Combine variance components
  variance_df <- if (length(variance_list) > 0) dplyr::bind_rows(variance_list) else data.frame()

  # Combine outliers
  outliers_df <- if (length(outlier_list) > 0) dplyr::bind_rows(outlier_list) else data.frame()

  # Combine residual diagnostics
  residual_diag_df <- if (length(residual_diag_list) > 0) dplyr::bind_rows(residual_diag_list) else data.frame()

  list(
    blues = blues_merged,
    variance_components = variance_df,
    avg_lsd = lsd_values,
    outliers = outliers_df,
    residual_diagnostics = residual_diag_df,
    errors = errors
  )
}


#' Export Results as a Multi-Sheet Excel Workbook
#'
#' Generates a multi-sheet Excel (.xlsx) workbook containing selection approach
#' results, all accession estimates, configuration settings, and diagnostic
#' metrics. Each approach sheet is sorted by Overall_Rank ascending (rank 1 first).
#'
#' @param approach_results Named list of 4 data.frames (cat_1a, cat_1b, cat_2, cat_3).
#'   Each data.frame contains the filtered and ranked accessions for that approach.
#' @param all_estimates data.frame. Complete accession estimates with all computed fields.
#' @param config list. Configuration settings for the config sheet. Contains:
#'   - ch4_low_threshold, ch4_medium_threshold, tddm_high_cutoff,
#'   - reference_baseline_pct, reference_control_id,
#'   - weights (list of 4 approaches each with w1, w2)
#'   - reference_baseline_avg (computed value)
#' @param diagnostics list. Diagnostic summary for the diagnostics sheet. Contains:
#'   - n_records, n_accessions, n_trials,
#'   - obs_per_accession (list with min, median, max),
#'   - missing_per_trait, sd_per_trait,
#'   - control_in_trials, control_missing_trials, low_replication_count
#' @param mapping list. Column mapping with accession_col, group_cols, trait_cols.
#' @return Character. Path to the temporary .xlsx file.
export_workbook <- function(approach_results, all_estimates, config, diagnostics, mapping = NULL) {
  # Create a new workbook

  wb <- openxlsx2::wb_workbook()

  # Helper to reorder columns to match Excel dashboard layout
  reorder_cols <- function(app_df) {
    if (is.null(mapping)) return(app_df)
    desired_order <- c(
      mapping$accession_col,
      mapping$group_cols,
      mapping$trait_cols,
      "CH4_Decrease_Pct",
      "Benchmark_vs_Control",
      "CH4_Category",
      "TDDM_Category",
      "Z_Score_CH4",
      "Z_Score_TDDM",
      "Composite_Score",
      "Overall_Rank",
      "CH4_8h_Reduction_Pct",
      "CH4_24h_Reduction_Pct"
    )
    ordered_cols <- desired_order[desired_order %in% names(app_df)]
    remaining <- setdiff(names(app_df), ordered_cols)
    app_df[, c(ordered_cols, remaining), drop = FALSE]
  }

  # --- Approach result sheets ---
  # Map internal names to display sheet names
  sheet_names <- c(
    cat_1a = "Category_1a",
    cat_1b = "Category_1b",
    cat_2  = "Category_2",
    cat_3  = "Category_3",
    cat_4  = "Category_4"
  )

  for (app_name in names(sheet_names)) {
    sheet_label <- sheet_names[[app_name]]
    app_df <- approach_results[[app_name]]

    # Sort by Overall_Rank ascending (best rank first)
    if (!is.null(app_df) && nrow(app_df) > 0 && "Overall_Rank" %in% names(app_df)) {
      app_df <- app_df[order(app_df$Overall_Rank), , drop = FALSE]
    }

    # Remove intermediate per-approach columns
    drop_pattern <- "^(Composite_cat_|Rank_cat_|Z_CH4_cat_|Z_TDDM_cat_)"
    drop_cols <- grep(drop_pattern, names(app_df), value = TRUE)
    if (length(drop_cols) > 0) {
      app_df <- app_df[, !(names(app_df) %in% drop_cols), drop = FALSE]
    }

    # Reorder columns to match Excel dashboard layout
    app_df <- reorder_cols(app_df)

    wb$add_worksheet(sheet = sheet_label)
    wb$add_data(sheet = sheet_label, x = app_df)
  }

  # --- All Estimates sheet ---
  all_est_df <- all_estimates
  # Remove intermediate columns
  drop_pattern <- "^(Composite_cat_|Rank_cat_|Z_CH4_cat_|Z_TDDM_cat_)"
  drop_cols <- grep(drop_pattern, names(all_est_df), value = TRUE)
  if (length(drop_cols) > 0) {
    all_est_df <- all_est_df[, !(names(all_est_df) %in% drop_cols), drop = FALSE]
  }
  all_est_df <- reorder_cols(all_est_df)
  wb$add_worksheet(sheet = "All_Estimates")
  wb$add_data(sheet = "All_Estimates", x = all_est_df)

  # --- Configuration sheet ---
  # Build a 2-column data.frame summarising configuration parameters
  config_params <- data.frame(
    Parameter = character(0),
    Value = character(0),
    stringsAsFactors = FALSE
  )

  config_params <- rbind(config_params, data.frame(
    Parameter = "CH4 Low Threshold (%)",
    Value = as.character(config$ch4_low_threshold),
    stringsAsFactors = FALSE
  ))
  config_params <- rbind(config_params, data.frame(
    Parameter = "CH4 Medium Threshold (%)",
    Value = as.character(config$ch4_medium_threshold),
    stringsAsFactors = FALSE
  ))
  config_params <- rbind(config_params, data.frame(
    Parameter = "TDDM High Cutoff (mg/g)",
    Value = as.character(config$tddm_high_cutoff),
    stringsAsFactors = FALSE
  ))
  config_params <- rbind(config_params, data.frame(
    Parameter = "Reference Baseline (%)",
    Value = as.character(config$reference_baseline_pct),
    stringsAsFactors = FALSE
  ))
  config_params <- rbind(config_params, data.frame(
    Parameter = "Reference Control ID",
    Value = as.character(config$reference_control_id),
    stringsAsFactors = FALSE
  ))

  # Reference baseline average (computed value)
  if (!is.null(config$reference_baseline_avg)) {
    config_params <- rbind(config_params, data.frame(
      Parameter = "Reference Baseline Average (computed)",
      Value = as.character(round(config$reference_baseline_avg, 4)),
      stringsAsFactors = FALSE
    ))
  }

  # Weights per approach
  weight_names <- c("cat_1a", "cat_1b", "cat_2", "cat_3")
  for (wn in weight_names) {
    if (!is.null(config$weights[[wn]])) {
      config_params <- rbind(config_params, data.frame(
        Parameter = paste0("Weight ", wn, " W1 (CH4)"),
        Value = as.character(config$weights[[wn]]$w1),
        stringsAsFactors = FALSE
      ))
      config_params <- rbind(config_params, data.frame(
        Parameter = paste0("Weight ", wn, " W2 (TDDM)"),
        Value = as.character(config$weights[[wn]]$w2),
        stringsAsFactors = FALSE
      ))
    }
  }

  wb$add_worksheet(sheet = "Configuration")
  wb$add_data(sheet = "Configuration", x = config_params)

  # --- Diagnostics sheet ---
  # Build a 2-column data.frame summarising diagnostic metrics
  diag_params <- data.frame(
    Metric = character(0),
    Value = character(0),
    stringsAsFactors = FALSE
  )

  diag_params <- rbind(diag_params, data.frame(
    Metric = "Total Records (Raw Data)",
    Value = as.character(diagnostics$n_records),
    stringsAsFactors = FALSE
  ))
  diag_params <- rbind(diag_params, data.frame(
    Metric = "Unique Accessions",
    Value = as.character(diagnostics$n_accessions),
    stringsAsFactors = FALSE
  ))
  diag_params <- rbind(diag_params, data.frame(
    Metric = "Unique Trials/Runs",
    Value = as.character(diagnostics$n_trials),
    stringsAsFactors = FALSE
  ))

  # Observations per accession summary
  if (!is.null(diagnostics$obs_per_accession)) {
    diag_params <- rbind(diag_params, data.frame(
      Metric = "Obs per Accession (min)",
      Value = as.character(diagnostics$obs_per_accession$min),
      stringsAsFactors = FALSE
    ))
    diag_params <- rbind(diag_params, data.frame(
      Metric = "Obs per Accession (median)",
      Value = as.character(diagnostics$obs_per_accession$median),
      stringsAsFactors = FALSE
    ))
    diag_params <- rbind(diag_params, data.frame(
      Metric = "Obs per Accession (max)",
      Value = as.character(diagnostics$obs_per_accession$max),
      stringsAsFactors = FALSE
    ))
  }

  # Missing values per trait
  if (!is.null(diagnostics$missing_per_trait) && length(diagnostics$missing_per_trait) > 0) {
    for (trait_name in names(diagnostics$missing_per_trait)) {
      diag_params <- rbind(diag_params, data.frame(
        Metric = paste0("Missing Values: ", trait_name),
        Value = as.character(diagnostics$missing_per_trait[[trait_name]]),
        stringsAsFactors = FALSE
      ))
    }
  }

  # Standard deviation per trait
  if (!is.null(diagnostics$sd_per_trait) && length(diagnostics$sd_per_trait) > 0) {
    for (trait_name in names(diagnostics$sd_per_trait)) {
      diag_params <- rbind(diag_params, data.frame(
        Metric = paste0("SD (Estimates): ", trait_name),
        Value = as.character(round(diagnostics$sd_per_trait[[trait_name]], 4)),
        stringsAsFactors = FALSE
      ))
    }
  }

  # Control verification
  if (!is.null(diagnostics$control_missing_trials) && length(diagnostics$control_missing_trials) > 0) {
    diag_params <- rbind(diag_params, data.frame(
      Metric = "Control Missing from Trials",
      Value = paste(diagnostics$control_missing_trials, collapse = ", "),
      stringsAsFactors = FALSE
    ))
  } else {
    diag_params <- rbind(diag_params, data.frame(
      Metric = "Control Missing from Trials",
      Value = "None (present in all trials)",
      stringsAsFactors = FALSE
    ))
  }

  # Low replication count
  diag_params <- rbind(diag_params, data.frame(
    Metric = "Accessions with < 2 Observations",
    Value = as.character(diagnostics$low_replication_count),
    stringsAsFactors = FALSE
  ))

  wb$add_worksheet(sheet = "Diagnostics")
  wb$add_data(sheet = "Diagnostics", x = diag_params)

  # --- Save workbook to temporary file ---
  tmp_path <- tempfile(fileext = ".xlsx")
  wb$save(file = tmp_path)

  return(tmp_path)
}

#' Create Interactive Scatter Plot with Threshold Lines and Sector Annotations
#'
#' Generates a scatter plot of TDDM (x-axis) versus CH4_Intensity (y-axis) with
#' configurable threshold lines that divide the plot into six sectors. Computes
#' accession counts per sector and annotates them on the plot. Returns both an
#' interactive plotly version with tooltips and a static ggExtra version with
#' marginal histograms.
#'
#' @param estimates data.frame. Accession-level estimates containing at minimum the
#'   CH4_Intensity and TDDM columns.
#' @param config list. Configuration parameters:
#'   - ch4_col: character. Name of CH4 Intensity column
#'   - tddm_col: character. Name of TDDM column
#'   - accession_col: character. Name of accession ID column
#'   - tddm_high_cutoff: numeric (mg/g) - vertical threshold line
#'   - reference_baseline_avg: numeric - the computed reference baseline average
#'   - ch4_low_threshold: numeric (percentage) - for computing absolute CH4 cutoff
#'   - ch4_medium_threshold: numeric (percentage) - for computing absolute CH4 cutoff
#' @param colour_var Character or NULL. Column name for point colour mapping.
#' @param size_var Character or NULL. Column name for point size mapping.
#' @return A named list with:
#'   - plotly_scatter: a plotly object (interactive scatter with tooltip)
#'   - static_marginal: a ggplot/ggExtra object (static scatter with marginal histograms)
plot_scatter_with_thresholds <- function(estimates, config, colour_var = NULL, size_var = NULL) {
  # Extract configuration parameters
  ch4_col <- config$ch4_col
  tddm_col <- config$tddm_col
  accession_col <- config$accession_col
  tddm_high_cutoff <- config$tddm_high_cutoff
  reference_baseline_avg <- config$reference_baseline_avg
  ch4_low_threshold <- config$ch4_low_threshold
  ch4_medium_threshold <- config$ch4_medium_threshold

  # --- Step 1: Compute absolute CH4 cutoffs ---
  ch4_low_cutoff <- reference_baseline_avg * (1 - ch4_low_threshold / 100)
  ch4_medium_cutoff <- reference_baseline_avg * (1 - ch4_medium_threshold / 100)

  # --- Step 2: Prepare plot data ---
  plot_df <- data.frame(
    accession_id = estimates[[accession_col]],
    tddm = estimates[[tddm_col]],
    ch4_intensity = estimates[[ch4_col]],
    stringsAsFactors = FALSE
  )

  # Add colour variable if specified and present in data
  has_colour <- !is.null(colour_var) && colour_var %in% names(estimates)
  if (has_colour) {
    plot_df$colour_var <- estimates[[colour_var]]
  }

  # Add size variable if specified and present in data
  has_size <- !is.null(size_var) && size_var %in% names(estimates)
  if (has_size) {
    plot_df$size_var <- estimates[[size_var]]
  }

  # Build tooltip text
  tooltip_text <- paste0(
    "Accession: ", plot_df$accession_id, "\n",
    "TDDM: ", round(plot_df$tddm, 2), "\n",
    "CH4 Intensity: ", round(plot_df$ch4_intensity, 2)
  )
  if (has_colour) {
    tooltip_text <- paste0(tooltip_text, "\n", colour_var, ": ", plot_df$colour_var)
  }

  plot_df$tooltip_text <- tooltip_text

  # --- Step 3: Compute sector counts ---
  tddm_vals <- plot_df$tddm
  ch4_vals <- plot_df$ch4_intensity

  count_top_left <- sum(tddm_vals < tddm_high_cutoff & ch4_vals >= ch4_medium_cutoff, na.rm = TRUE)
  count_top_right <- sum(tddm_vals >= tddm_high_cutoff & ch4_vals >= ch4_medium_cutoff, na.rm = TRUE)
  count_mid_left <- sum(tddm_vals < tddm_high_cutoff & ch4_vals >= ch4_low_cutoff & ch4_vals < ch4_medium_cutoff, na.rm = TRUE)
  count_mid_right <- sum(tddm_vals >= tddm_high_cutoff & ch4_vals >= ch4_low_cutoff & ch4_vals < ch4_medium_cutoff, na.rm = TRUE)
  count_bot_left <- sum(tddm_vals < tddm_high_cutoff & ch4_vals < ch4_low_cutoff, na.rm = TRUE)
  count_bot_right <- sum(tddm_vals >= tddm_high_cutoff & ch4_vals < ch4_low_cutoff, na.rm = TRUE)

  # Compute annotation positions (center of each sector region)
  tddm_range <- range(tddm_vals, na.rm = TRUE)
  ch4_range <- range(ch4_vals, na.rm = TRUE)

  x_left <- mean(c(tddm_range[1], tddm_high_cutoff))
  x_right <- mean(c(tddm_high_cutoff, tddm_range[2]))

  y_top <- mean(c(ch4_medium_cutoff, ch4_range[2]))
  y_mid <- mean(c(ch4_low_cutoff, ch4_medium_cutoff))
  y_bot <- mean(c(ch4_range[1], ch4_low_cutoff))

  # --- Step 4: Sector labels (minimal) ---
  label_top_left <- paste0("Cat 4 (n=", count_top_left, ")")
  label_top_right <- paste0("Cat 3 (n=", count_top_right, ")")
  label_mid_left <- paste0("Cat 2 (n=", count_mid_left, ")")
  label_mid_right <- paste0("Cat 1b (n=", count_mid_right, ")")
  label_bot_left <- paste0("Cat 2 (n=", count_bot_left, ")")
  label_bot_right <- paste0("Cat 1a (n=", count_bot_right, ")")

  # --- Step 5: Build native plotly scatter (interactive with hover) ---
  colour_label <- if (has_colour) colour_var else NULL
  size_label <- if (has_size) size_var else NULL

  # Build main scatter trace
  # Determine marker size
  if (has_size) {
    size_vals <- plot_df$size_var
    # Normalize to small plotly sizes (5-25) for dense plots
    size_min <- min(size_vals, na.rm = TRUE)
    size_max <- max(size_vals, na.rm = TRUE)
    if (size_max > size_min) {
      plot_df$marker_size <- 5 + 20 * (size_vals - size_min) / (size_max - size_min)
    } else {
      plot_df$marker_size <- 10
    }
  }

  if (has_colour && has_size) {
    fig <- plotly::plot_ly(plot_df, x = ~tddm, y = ~ch4_intensity,
                           color = ~colour_var, colors = "Set1",
                           type = "scatter", mode = "markers",
                           marker = list(opacity = 0.7, size = ~marker_size,
                                         sizemode = "diameter", sizeref = 1, sizemin = 2),
                           hoverinfo = "text",
                           text = ~tooltip_text)
  } else if (has_colour) {
    fig <- plotly::plot_ly(plot_df, x = ~tddm, y = ~ch4_intensity,
                           color = ~colour_var, colors = "Set1",
                           type = "scatter", mode = "markers",
                           marker = list(opacity = 0.7, size = 7),
                           hoverinfo = "text",
                           text = ~tooltip_text)
  } else if (has_size) {
    fig <- plotly::plot_ly(plot_df, x = ~tddm, y = ~ch4_intensity,
                           type = "scatter", mode = "markers",
                           marker = list(opacity = 0.7, color = "steelblue",
                                         size = ~marker_size,
                                         sizemode = "diameter", sizeref = 1, sizemin = 2),
                           hoverinfo = "text",
                           text = ~tooltip_text)
  } else {
    fig <- plotly::plot_ly(plot_df, x = ~tddm, y = ~ch4_intensity,
                           type = "scatter", mode = "markers",
                           marker = list(opacity = 0.7, color = "steelblue", size = 7),
                           hoverinfo = "text",
                           text = ~tooltip_text)
  }

  # Apply layout with threshold lines, annotations, and proper axes
  fig <- fig %>%
    plotly::layout(
      xaxis = list(
        title = "TDDM (mg/g)",
        showline = TRUE, linewidth = 1, linecolor = "black",
        ticks = "outside", tickwidth = 1, tickcolor = "black",
        mirror = FALSE, zeroline = FALSE
      ),
      yaxis = list(
        title = "CH4 Intensity (ml CH4/g TDDM)",
        showline = TRUE, linewidth = 1, linecolor = "black",
        ticks = "outside", tickwidth = 1, tickcolor = "black",
        mirror = FALSE, zeroline = FALSE
      ),
      shapes = list(
        list(type = "line", x0 = tddm_high_cutoff, x1 = tddm_high_cutoff,
             y0 = 0, y1 = 1, yref = "paper",
             line = list(color = "rgba(100,100,100,0.6)", dash = "dash", width = 1.5)),
        list(type = "line", x0 = 0, x1 = 1, xref = "paper",
             y0 = ch4_low_cutoff, y1 = ch4_low_cutoff,
             line = list(color = "rgba(100,100,100,0.6)", dash = "dash", width = 1.5)),
        list(type = "line", x0 = 0, x1 = 1, xref = "paper",
             y0 = ch4_medium_cutoff, y1 = ch4_medium_cutoff,
             line = list(color = "rgba(100,100,100,0.6)", dash = "dash", width = 1.5))
      ),
      annotations = list(
        # Sector labels
        list(x = x_left, y = y_top, text = paste0("<b>", label_top_left, "</b>"), showarrow = FALSE,
             font = list(size = 10, color = "#444"), bgcolor = "rgba(255,255,255,0.85)",
             bordercolor = "#888", borderwidth = 1, borderpad = 4),
        list(x = x_right, y = y_top, text = paste0("<b>", label_top_right, "</b>"), showarrow = FALSE,
             font = list(size = 10, color = "#444"), bgcolor = "rgba(255,255,255,0.85)",
             bordercolor = "#888", borderwidth = 1, borderpad = 4),
        list(x = x_left, y = y_mid, text = paste0("<b>", label_mid_left, "</b>"), showarrow = FALSE,
             font = list(size = 10, color = "#444"), bgcolor = "rgba(255,255,255,0.85)",
             bordercolor = "#888", borderwidth = 1, borderpad = 4),
        list(x = x_right, y = y_mid, text = paste0("<b>", label_mid_right, "</b>"), showarrow = FALSE,
             font = list(size = 10, color = "#444"), bgcolor = "rgba(255,255,255,0.85)",
             bordercolor = "#888", borderwidth = 1, borderpad = 4),
        list(x = x_left, y = y_bot, text = paste0("<b>", label_bot_left, "</b>"), showarrow = FALSE,
             font = list(size = 10, color = "#444"), bgcolor = "rgba(255,255,255,0.85)",
             bordercolor = "#888", borderwidth = 1, borderpad = 4),
        list(x = x_right, y = y_bot, text = paste0("<b>", label_bot_right, "</b>"), showarrow = FALSE,
             font = list(size = 10, color = "#444"), bgcolor = "rgba(255,255,255,0.85)",
             bordercolor = "#888", borderwidth = 1, borderpad = 4),
        # Threshold value labels at 10% into axis range
        list(x = tddm_high_cutoff, y = ch4_range[1] - 0.05 * diff(ch4_range),
             text = paste0("TDDM = ", round(tddm_high_cutoff, 1), " mg/g"),
             showarrow = FALSE, xanchor = "left", yanchor = "middle",
             font = list(size = 9, color = "#555"), bgcolor = "rgba(220,220,220,0.8)",
             bordercolor = "#888", borderwidth = 1, borderpad = 4),
        list(x = tddm_range[1] - 0.05 * diff(tddm_range), y = ch4_low_cutoff,
             text = paste0("CH4 = ", round(ch4_low_cutoff, 1), " ml/g"),
             showarrow = FALSE, xanchor = "left", yanchor = "bottom",
             font = list(size = 9, color = "#555"), bgcolor = "rgba(220,220,220,0.8)",
             bordercolor = "#888", borderwidth = 1, borderpad = 4),
        list(x = tddm_range[1] - 0.05 * diff(tddm_range), y = ch4_medium_cutoff,
             text = paste0("CH4 = ", round(ch4_medium_cutoff, 1), " ml/g"),
             showarrow = FALSE, xanchor = "left", yanchor = "bottom",
             font = list(size = 9, color = "#555"), bgcolor = "rgba(220,220,220,0.8)",
             bordercolor = "#888", borderwidth = 1, borderpad = 4)
      )
    )

  # --- Step 8: Build static ggplot for download (with marginal density) ---
  if (has_colour && has_size) {
    p_main <- ggplot(plot_df, aes(x = tddm, y = ch4_intensity,
                                  colour = colour_var, size = size_var))
  } else if (has_colour) {
    p_main <- ggplot(plot_df, aes(x = tddm, y = ch4_intensity,
                                  colour = colour_var))
  } else if (has_size) {
    p_main <- ggplot(plot_df, aes(x = tddm, y = ch4_intensity,
                                  size = size_var))
  } else {
    p_main <- ggplot(plot_df, aes(x = tddm, y = ch4_intensity))
  }

  p_main <- p_main +
    geom_point(alpha = 0.7) +
    geom_vline(xintercept = tddm_high_cutoff, linetype = "dashed", colour = "grey40") +
    geom_hline(yintercept = ch4_low_cutoff, linetype = "dashed", colour = "grey40") +
    geom_hline(yintercept = ch4_medium_cutoff, linetype = "dashed", colour = "grey40") +
    annotate("label", x = x_left, y = y_top, label = label_top_left,
             size = 3, colour = "grey30", fill = "white", alpha = 0.8, label.size = 0.3) +
    annotate("label", x = x_right, y = y_top, label = label_top_right,
             size = 3, colour = "grey30", fill = "white", alpha = 0.8, label.size = 0.3) +
    annotate("label", x = x_left, y = y_mid, label = label_mid_left,
             size = 3, colour = "grey30", fill = "white", alpha = 0.8, label.size = 0.3) +
    annotate("label", x = x_right, y = y_mid, label = label_mid_right,
             size = 3, colour = "grey30", fill = "white", alpha = 0.8, label.size = 0.3) +
    annotate("label", x = x_left, y = y_bot, label = label_bot_left,
             size = 3, colour = "grey30", fill = "white", alpha = 0.8, label.size = 0.3) +
    annotate("label", x = x_right, y = y_bot, label = label_bot_right,
             size = 3, colour = "grey30", fill = "white", alpha = 0.8, label.size = 0.3) +
    # Threshold value labels — positioned at 10% into axis range
    annotate("label", x = tddm_high_cutoff,
             y = ch4_range[1] + 0.1 * diff(ch4_range),
             label = paste0("TDDM = ", round(tddm_high_cutoff, 1), " mg/g"),
             size = 2.8, hjust = -0.05, colour = "grey40",
             fill = "white", alpha = 0.8, label.size = 0.2) +
    annotate("label", x = tddm_range[1] + 0.1 * diff(tddm_range),
             y = ch4_low_cutoff,
             label = paste0("CH4 = ", round(ch4_low_cutoff, 1), " ml/g"),
             size = 2.8, vjust = -0.3, colour = "grey40",
             fill = "white", alpha = 0.8, label.size = 0.2) +
    annotate("label", x = tddm_range[1] + 0.1 * diff(tddm_range),
             y = ch4_medium_cutoff,
             label = paste0("CH4 = ", round(ch4_medium_cutoff, 1), " ml/g"),
             size = 2.8, vjust = -0.3, colour = "grey40",
             fill = "white", alpha = 0.8, label.size = 0.2) +
    labs(
      x = "TDDM (mg/g)",
      y = "CH4 Intensity (ml CH4/g TDDM)",
      colour = colour_label,
      size = size_label
    ) +
    theme_minimal()

  # Add marginal density plots
  static_plot <- ggExtra::ggMarginal(p_main, type = "density",
                                     fill = "steelblue", alpha = 0.4)

  # --- Return plot objects ---
  list(
    plotly_scatter = fig,
    static_plot = static_plot
  )
}


# --- UI -----------------------------------------------------------------------
icon_base64 <- paste0(
  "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",
  "mMH/Uwb/2nXv4nX7t+oXEMI6liTVKHi0XxnYOW7bbbbCRgckQaufLaOsn/lQbBTnyPqoCGF4rl/6u2JYDn0NadPZKsF84zagBKPN",
  "R4nLy8fFhpiwJVEk/uYnJY9vmN1EmRZra8yCTdrBP9SgfKy8na8T4slyS+KluikIpJcm/emTXx50gXT9tKkd10yZfK92M9J+HD9s",
  "ZPcfXX5xTX6r2IVRdYHnQ5uDStV/rOZUD7UqkPDxGr5WjMSTsKTE9ocuumjQvyX0zY0rFv1gy9M3I+GaAJLErskSxdZY7gfSwoRq",
  "c5J4sjh5wrWCeekqB+Kxjfnsw8/mBqGjcaNN7YyXalk27KGYUBE/a2fzZVk2Fn0wX5eFdVCbjefbyz7Gg7/GtALYRkPnIZ75VGgz",
  "Npcd50sAgDb9bfs4jgLfVPAgYzouJvGnHaJRbLFYDNYUHNh/TU1d+7fPX9J536B/QeA3L75I7j2K2y3rSNBuO//sxWePGV1TfycN",
  "uDCqPvDH5bU5qLg4ck6KWhVIv3XxeSJ+mICYlCk1hjTdFIQTbuDG+GDxVPf61qWd932cSUcTENYxJk3akJiZxGVI7BQTmWjI5iKW",
  "jMcxbDvnI0nLvHyuzY/+LOFBxAyXX/QprG+ok1DhunOc64oSxQVKiW9uo1DDfG5K3AbxUX8pxdiF7dW2lNDGumBCnKvttP+sz3Hb",
  "nrjNVmvbYkd7rHWddD0BasQB2PdyZU3HbB/avgLm3xEEcyiD+prDG4zrpk65N36kqgXbjpuw2847uyq+4XkyuDByjoeLI+ekqUWB",
  "NDe8q33DzOnLmYCYeJiEhjR9+KILB/Wq0b7DByf/1aqvL0MyBZJ0NXFCIBAmTkuiMQkHiyXTOEfmM3FZsk/z4Gdz0Ve/4EE/EhO7",
  "zFeknebZXImn7fhRmvatHeeVFM7N4qLYHC0m4sKgrUYAvgQ+BuazgXH6iE2Xwf1CkSfxxaYJP86hzewSLo5LqNCmTdYjm8dCsP35",
  "ONYJoA+7XdGSdYIP6mxOXK9Q/uX5+xZ37ts2qB83/ObF58c3GITbcPP5Zy+utW+nuTByTkRVi6MJw2vz66CNQC0KpJvPO1fe3Vry",
  "wlWFm+YO/lWjf1j9/SX7jh6ehPVCQrQrCkiYQBKo9mMJ/ZiUtQaSuGFTuwkBCgy161gOY+jckjEkwXgVJzgxhjRlrByOS/IP846g",
  "j/hZkXVBCWMFsaI2iy/bKT5pHWxcBFAo0sQ49ls2PxI6ZuNy1N/m0KWEFMWWQdC2ZWKMnmagjesA0j7XMWmnPkjrHEpoYw7WjdC2",
  "/8hLk/4+HCdqHBRw9ejaqbz3yNYV2/CuGrsJ24VRdXPdtMH/xjCoanFUi38EtZGoNYH0immTO+aMHtPF5M3k85sXXzCoV42+tuGx",
  "RQ/u6LrJEqSJgZgwYwZNibUUmRf9tVTwNT/DfOAvwkPFRX7FguPBN4tpgqC8jdhoA63DA6wpZuaPNuKWLZM+UexkheJG21ksbr/2",
  "QyPGETvbvHJj/VCkD0JdmJ98TKhyTEt4kOfJ/FBrm1sLH70iFPscT9ukcdXONuKjTVFF8WZjQ5ue37tr/r88/6NB/fjq1ovPb8f6",
  "YCWxnuE1de/ZY2vnXiMXRtVPtVwUqfqP1fAXnbXpVCG1JpDeOHv6MktGuEkbH7fp0ICz5cCe5n9/4Se80VUSoSbOMCYl2pkoYZS+",
  "CBnaLHlK0te2lGxu3i+0NcHZsmw56Kd1sUKfshjStmSeXQGSuKwpMGxZOie0uaxUxA9xpGBOcTwVxqHQ0XUtjIcS1wMFsI7+2Vja",
  "D6EvdrZtfViwjDSPYkrHJE7qc30A/aLAir66vHxuMKT5+nf+bFxqzvnqhidufaJ746D9UB7eYFw2fsJKu/fojbPOWqZDVY8Lo9qg",
  "Wi6KVL04qpZLbE7v1JJAetNMnMyRWJua2s47Z1Dfhd/xzL1L9h8+pB+nlSZDS4jWZhEj/LNELeJExxGnFEu8SNpS1E/mqC0uq3TZ",
  "sa82iZ+WgX78uEuWk80rzOXyo720iE8QUtFf46CU+ac4pesufxYFY6FvQs98LR4oxFU72wD72drqq+O279C3/QA/e/4ghMRH/biP",
  "tUg7W3bBL38ebJlsEy4P8xY/0zGoH2Phm2lcryFNb545rSbEkQuj2uCaKVMq/GTE4FD94mjqVBdHNUCtCCS8833n2bOW/mwog/lL",
  "vg9s71r4+O5NC1KiJSmJltfpCoT6yjwtwcZkymRbmGs28UGbcSAAJHmjiC/HK8axNsYkDq/A5MkfCV4SeBbHBBGXH7ZBhJSNZ0WM",
  "th+4bnC0ZeVzuM4qCDWuFB1nwVzYi+tUWGeJYfsUfRasK3wokNgH8DcYnzHtOTC/uP4Kl8Pl2TKsiBF2iaXjulwTgZgr66TtTQf2",
  "z/u3rkcH7ePgd50zc8mbZk1bfkvz3Dtq4SM1F0a1wxtmzaoasT3kmJyVqpuf6ujo3NDTM0+7ThXz0SuvvOWmuXNr8ldyB4p9hw9N",
  "/uUHv9i59/ChSUNCfkQqHDpE0rG0hwzha5J2plFJm6W+OmY+9Ktgz8YtRrKV9IMB8iGcGeIY4kjczI99PCQ/set8joUCV+nQD8T5",
  "Ma5xLHolG6EnCLNTJ/pbJIxhG0y4SAmiAssyoYEa2BjbgH20Sz8KA7BbPx/LlwUBQ5uJMFuOisLC/DTP7EmIJVvpPPP5zPXvPW/m",
  "6PE1c7/PYODCqLb40RvfOAV/00+7g0rVXzkCnmxrh1r8FttA87nOR9t3H8a305AAkQgt+WkbTgr7TIoG+6EOD5YsS/3wGBNqSWI1",
  "G+C8NDclc+2HInOyeXblyYSG2PJ+qAs/GokFoM6WB2LMOAZfLdLP/elnwgCgzxpgnjSKcTWWXDHCelcYsz5iy3YEP+7BRPKHPRRd",
  "FucUhZTF5UPqy5iU0A4PsS9txkKf68p1AXEOSrCLLdR/88x9fl48Di6MaouQ55dWizACNSGO3t/cvHj8sGHd2nWqHBdIvbP5wN7m",
  "ZetX3SqZLibHSjUTurRDsSQrSVPGteg4fO1qBxChYuNZDZhoOScSjGaPBbYwj8OwFePmdj7osmW9pUkz6tCQdZB5GgP+YueYzFN7",
  "vu0cYy2xbK62uW/Qox1NqdWfdtiSXYr6I3b+MVjaRl2fCv4Qf/nVJYlxHODHGqCt/WCwuGkd1Ybl6L7E/pAS7FY/tmvzgh9te2Eh",
  "4jhFXBjVHtXwVwpyakIcQU1+6OKLq2rHOcfHBVJl/ubp+5ZIgpMkV5oYmRBRUyjYeKjV1xJracJGG6SECnsxJn20r/HiWMEPkWxZ",
  "JhYY2yjvcz59dTlZyfvcNrQzIXKcEq/MxAKxoO3QSdvA9ZD4um5mt/uHuG3JbnPtOcG+w7oyfjYf7WCz5VJMhXbmJ9ui4+U115lx",
  "4M853McpXqwV+KX9ZfGCHXUon3zuoZr7ZeozjQuj2uOXmpvvqIa/bZlTE/ccGW3hgH9k584F2nXOALhCh5viXj9z5jJ8pTI/YDf0",
  "9DTjxPPQjh2t39+8eWFf7gPze5ASK3dtbv3fK759j6S5kP803UkulGsBev8OoM8xygKxp3uIZFzbsZY24pTaijFQhyr2i/clgWw5",
  "+ToGhg3BLwvZXI7BH8sF5idzdK6M66P01RfbC6SrtpM5FSFejKl9NLlEbDHDUohwARQnnCd+IjTSmNgzm7UZM42hhhAq+Ehd4heK",
  "xNW+zNH1KfqpAMr61gZx3eKcbLmh/K9LX3XLT826wF9jgb4Ko/4+zzmnTtj3XV969atbqukjNVBT4gh/kO7N99zT6e8I+h+cLHB1",
  "bmEQMn09SHFl6BOrV7ef6OThAon89orvdDyxa3MQ95rWQu6LKS4IDlBql5uvC2Ik1CpeUCBY4rjGoNBKMaJ/FsfaQ4fgy/NmQ53m",
  "ApsrbfiE2m4I583YNkZftunHPgp6tBnio+sAODNBO2/QzueZn8xModlX7KpbHAzkV6t4FSnNiYID4wUhoja1i29o50JK9kScQ2w8",
  "LjP2GYO1zpGxtM6l/tIPBY/s82J/HAv1zNFju/7pup9uGT98ZFUll4GmL8II57nfv/zyRa+fMWNZf5/nnJMHz8edN9zQWo0/+Dys",
  "vb12Pq0aNWzYgddMn/6tb27Y8POHjh0brWbnNLlx5szlS17xilb8phT2sZpPCA5o3A+25/DhKY/t2nWDmsvAu6+5Y8d2VeMLYKDA",
  "VaPPrn38NrSHQH0YyK2S8PiNKqRBihMWWGQMbTxoO/qoTTqCWMO/kGrNFpziMFrRzoe0OmGWdmJ8aTMJ0x9gjqVss9tg7gf0k3uJ",
  "awWkuRJb2qzxSFKL6BzUJg40PoUJBQmgH4BvuTCy2FGQiJ/W0lZ7ZissV2vEg0AqzA2lVBih5vIYJ4mqXLgl/1wY2Vyus/VZY3zv",
  "4cOTRw4ddrBlysyG/dmTvggjO89dOXnyAyd7nsObxoNHj4453nnOOXn+5Iorfh05XbtVRU1dOTL6eunUOTG/e9llH4HA0e4pg3dX",
  "uM9IuxVp5CtItz7y3Y4ndm9ZoOlO8pzUAbFpv/Qr/YUa9qxtV27k6pH4wZjm2kd1knpDjWSa95Mf6zhX+naFCH0k9ZJ1Cn2Mg7Qu",
  "gLX54RE1MD9rmx3kbToSWedsDC2ssbX5ECYgrvzH1oRa7agQzq7MAK5ZsIo/fUxoiD3r51doxF5ik7llfhQ/lQRW6dUo+nEO73fK",
  "lq1jWIbYQx+C6oiOWwzMHjN8ePfXX/feyfRsLPqSDwbyPOf0jWrPBzV15cg4a9SoTX4F6fTBwfnec8/9lHZPC7y7wtUhXCVSUxmN",
  "egVpxc4trUs7n9SrRkhy0mKyQ2YzpE1bNGsDviZ+zEZBZR1ta1cIDtINDzKfJiU0tG3CKLflzZB/pS1F2rHHSlps25htIyvapGm1",
  "VNYD5lMsiGNiiH3db7KA5JPaqEGqaUu1oKIjH5OiwkNcsOE6bj4UQZyXz8n9IGrgZGO5X1lb59JejCs7HjX62VyzEdpeOnps9MzR",
  "47sumjCloV5bfRFGA32ec05MLbxRtrNOzYGDFJ9V4jNLNTknwZk4OBEPcbVbkUb8Fttnnn+i+PfTUEtSC/kvS3psEybKYrJEYk5j",
  "6h+K/TJ1fhXCkqf5sZ3Hsz5t/EZYaIcHmxOFgNRacnvoA46pXygGbJK82Uh+GseWVfhYKRbON7+431DL8pMPwDphDNg6mA/b7Jsf",
  "x+DH+DJutfjp8qSdapK2MUfWM9aIa+sBG5cnxdoFGzxLbKEADBV/S6kkptruXPNEQ32jt6/CaDDOc07v1IIwAjV55cjwK0inxpk8",
  "OP0KUpGNPfua/371io/HhGpVqHHdBN10NSbBKyvAGuIkyVC85WoPxzhfWuE/PKKBSBtz2Iy12ogahV7awdkStmBD+hBHYp8W1rYs",
  "tkmKV4gLxNnGcx/a0EpjZgcclzEVD3gPKOJCHOgHQWHvDSmEtJjgQFGBRCwW7MmHQjHZ7GqPjRdi5mOhnQsoa8d5YSXNDzXmgTRe",
  "rMHeI4cnXzBhysp54yY+LYY6ZrCEkeFXkE6NWhFGoGavHBl+BenkGIiDE/GxHO1WpFGuIP3L88V385KYLakVEqDBviRdtYtPXmSs",
  "mHSRXAlsYY7FjiXr2zy1A85JNs7P5oTCdcps6m8ipGAXWz4/tNUOCv6VSvRlSWOIQ0EDZH1kWSwiMmRAfbM5ad/QF+14xUzs5h+K",
  "tNkX8aTrwrnql9m4njbHHkiMKcV8bLsojMrR5YpPGA+Ott6VgB3Pz3+8sHqRmuqWwRZGRl/Oc06iloQRqHlxBFwg9Y2BPDhdIIV3",
  "8odfmvzfWzcuzBMqryywXXpVAYWJkiXaxT8UJMhQA4uHcenrXCRIKSG2iBmLofZ8HtpIwPbDh0UwrkXnp3XSGKFwWcmHNiZ12Vax",
  "0d+ES/RFnNhO84oF68jxWKKd6834eMh9uEwxS602nS/26JsXg3PMIGPBN2/n/qi5/nhO5VZ4We/CcyD+aMMPy89i5X6hYB7jch04",
  "F3Oy/WRzzB6W/ZMd2xbgaqVMrkOqRRgZLpD6Rq0JI1AX4gi4QDo+g3FwNrpAunfL+oVBIOnfUNMkpm2KCkI7x2I/PMR+8CWoNSFG",
  "W/KTiepjmKCSOTovbxP01SeO51FsPtDxLE4+n2IgtEONX1Cydi4Ko0iSOi8mhDCHbcbrrQQfa4tfik/hhDgY02VpLLGjL60i+TZX",
  "wuZwWaFozLTd5sP9Uor5xe2yuqTkc2mzOpQwJy4PRWOgg/4Xu56ry6tH1SaMDBdIx6cWhRGoG3EEXCBVZjAPzkYWSF94YfUiJi5N",
  "bGgjsSGRSTJTAaHJLU909Mdfhx+W+ggqD4RxU8KNMVA0TiFJhwGLG2PqXBMvghg4BhBfMN8M9GX5oZhfMbaVYMe4+thVnyLow9fG",
  "rM/l5DEkdl7Ej22uJwUSxROu5mA+4rFGP8bWGMBimI/UoWDbTHTZuufLTeuryNzSePSJtfinMVmGluLc1E7Aju1CnebA/rUNXXX3",
  "WqpWYWS4QKpMrQojUFfiCLhAKlINB2cjCqSNPfubn929Zz5vBGYCYwmJDv1QJHGjDsm24KNtzAVFW2rHubBrneJgOUGEyBjnWXKn",
  "n8aVtvlrX8dtLm3wLwJ/E0zwiTb1R11I9OiLTbcrjpWUYOd6sh/J/AljFpddMidgQkjaqLVPP10nFCwzGGFnsfgk70ucDLFhvfF8",
  "q18plWycmcbymusNgk22DTZbB46z1rFQsB17Dh+edO+WjXVzo3C1CyPDBVKRWhZGoO7EEXCBRKrp4Gw0gfTvXc8tsgQWBVKe2MSL",
  "SQ1YkoPd2uhIX5KfDMQKPkiECZuLB4ubjUcb53IZ9Ld4ebtM1OXiKxQsG75Sqw3jwJI6qzReFFpa29y8yDjHZL0zu2HzrV0JjsMv",
  "xcRDvg5YJ9kvGl+uxmBc+rRhjMJJfVDHOLpdOgaiXxYH8ynA2Gcc+khHSN/C4zxepUrxdAy1zo39UHK+tqGzLl5HtSKMDBdIpNaF",
  "EahLcQQaXSBV48HZSALp3i2b5J27JT/UJiRKYbJTe8m4JT8k1ShEEAu12iTxYh6K+sei/mzDxnm0WRuCAMtgImYCT74AfSPOkzH4",
  "mj/HxKbjsR8egayDjsn29Kno3MxmMJbW6Gc+cSy0bX9xjDY0op/ayvxU1HAcfRtjKfqzDf+4D7Q26JfF0ZpxuIxSYMNN8/F5sbk2",
  "GNooeP7Qx1jHls037Tn8Uk3/YnatCSOj0QVSPQgjULfiCDSqQKrmg7MRBNKze7pbNh7YP0/ylmJt1ExseTJkQpUEiHZIflJDtIQ2",
  "Yc1EalcTECMlXptrdtQ5yV4ORACQBBuhp8WS9dJ1lFgSDx5s8+oL1rs4btuYitqCv1SYZ8XmyQj9zFboZ/6ImZZp8ejHfYiZNk5/",
  "+GBOJcQvxme8tO6cQx9pFjAT9pXB9bB4KY7ECCU+Z1asH2rMS98mTDGFOA/rSFPcD6Hfsbl2P1qrVWFkNKpAqhdhBOpaHIFGE0i1",
  "cHDWu0C6Z/OmhZLwsqQnGQy1Ji6zSwIMhcDGOr+CBD8kPRFFGCshjyV9W67WImgy0UMbxoDOkcJ26UdqBvs2g5iN6x4K5gWD2VHb",
  "erNPX/PP10swJ4lDH8Zkkf0SxuFCIYB2iY/atBHI/ShcpK39QgydghK3SUsBmWdztFhba9vvuTCS5RXmAh0r+KEmWDLaPKZ0X5of",
  "xmJb7Rr/4R3bWjG/1qh1YWQ0mkCqJ2EE6l4cgUYRSLV0cNazQLonvmNPiQqCA8ktJuY8ocV+QGsmPZ0Lm/pbjEQxaVOIYC7tEpMW",
  "mS99GuMymbBtuWEe+lKn5Uo8tXN91MfihH68ahH92aYP/SgEOJe1lUr9UEKnOE47txvj9GHcVEDeF5vE4piQrZ8hvmqXsPIQqlDL",
  "vi+Ms9g4/dUe6ojGMDjOlu0PwLi00sY4tgwgYwW/NM51QJ9Xmmrx15vrRRgZjSKQ6k0YgYYQR6DeBVItHpz1KJD2vPTS5Gf27JnP",
  "JAVCjWSmiQt9lkCwidAQX/WDObOlcSY/wiTNseRv4sSuxsg8HYvroT6FdsGW5jFecX3EgFqKdgski7XiXLSDUQRcqBHXYsE3+Vkf",
  "0JbGac8FWm5P/RBHxlnYNr9Q59ua9Q2uLefmdhBtOhBjSDFb5pdhN3yzjeVKUxxLfePziyJt+NuacT/ZJFu+7TvM3Xv48KSHd2yv",
  "matH9SaMjHoXSPUojEDDiCNQrwKplg/OehNI39+yaaElMdQmMCRphQYTXUheMsZ3+NEOW/axSd62ZCj90Crti4/4EVmuroPEMl+z",
  "mT3vh8K4Oalv68halxn63BbGS/HVV2yhE5CP64INxDqM6XDE5lo7bqvFDwWYD2CbyzIfrJPMlWWYr/poG4g/ahnTOGovQ2NxjpYK",
  "frQU/bCvNYD29fnXEttxTsmysljs67iOAZkjfhyrFXFUr8LIqFeBVK/CCDSUOAL1JpDq4eCsJ4H08PYdrUxMmqRKE5oVGaOfpFJN",
  "bkyQTGw5MRFqvHhVAXZrS+E4KMQQP/XBQ4atC9v0yZE50tK4sq5cpiT82E/LNl9iQgBxOC+1Q5HlFwucpC3jaOukCsShzAfNfFkg",
  "LkuXK/sw68typR18xQ5oyyn2SDG2LT+R9i99KJTKRWzerrRswHGt0Zc57Esj46Ft1S+O6l0YGfUmkOpZGIGGE0egXgRSPR2c9SKQ",
  "HsJNsJKgmOQAk540VdRkJUtssV1mY4loLI7p1SUr2ZjVsKerNixxPdQvix4mpbGydUM71Daf25ktT9uF5K21dgKcK80SaE8lORXt",
  "8UpYKDIW/OgKG+NoQ9rSpMNxSHPpmubZslCKy8ZYCbpvsB/gW/aci1NxvVFiXPHXZcq42VhMWIH4d9rUJwHfINZ37ljAfnXSKMLI",
  "qBeBVO/CCDSkOAK1LpDq8eCsdYG0oaeneX3PwXkiWLIEByyxAUluGIyYT4m5hJhsNRYTos6LE9NyLF6eNM2Wg3ggxpQ2sViCbpMl",
  "XttGg+uQxcJ4hWWLn/rCz4QbtyvzCyVtaykhrhrTcm0+xzjP5tp6gXyddDxbTxo4N10VC83wIOsj2621jZsNfqEkSuOC3I/zsRxY",
  "zc74WotPEawHP3aljzS0HefqOj1UpR+tNZowMmpdIDWCMAINK45ArQqkej44a1kgrQone9RMWHhgUtO8pSQbCxJY8ikkXvRjm30j",
  "2RCPJc4JD73Ny4nzg4MIlCymtTGWfNHg+tt2wGhjnGd9juc2W0/aQ8GDIuMSu7ykWPRLMUPRORzjOBppjo5n2yZXcqRfStESlyEd",
  "zi2dFMcNWx/zr0BJiAzE5/wCYUK+7mLS2nw5zpqYvanpoe07qk4cNaowMmpVIDWKMAINLY5ArQmkRjg4a1Ug4YSfJy1JVpIJNVFJ",
  "wrREFor1UUsbfmz3ShbPsCSe0OXFZaggKMTOfMTOGOaPwnHa2IY99YH5pXXKx6wOttCxK0P0YZH9YwWEWtaltEgMxqGvrad2BY7b",
  "OsVabID9hK5Pts1p+4nZ0xUsLeKXlmHQVqQwD/7iYDFQ0xSfo8JYbsO83E+XJ30AHy0yxnV7evceEe3VQqMLI6PWBFIjCSPQ8OII",
  "1IpAaqSDsxYF0kPbdramhGYUExXGssFASq4pqamQkL6WvC0+eRzEKI4zgRaxvsWyqxBlqCM/tuFHXqXLB3l8tjlmgqawbWjrBPFh",
  "M6BzYp3D7RIf3R74JZEF0GYpigat1WbL4UPpclJf5qDovkntUEonKXHfqF9aJsbwWLTFdVG4ruqPEh5o036JDVgkI+/Tx5Y/JF7R",
  "rAZcGBWpFYHUaMIIuDhSql0gNeLBWWsCadXubv1YLSQxS5hIUpI0S64MWMn9BNRpDpOiFvWNYzrPEqZQ6Oi4LSNblrlZ0o3LLSEl",
  "ZSw3tQvbgrb0DcZKsQ3623LMn3GAjSWfnOQHGEv6eEgDAZ2b2ayZL0umhfWOV4VCO182bLavic3BGMfjPtXtRzFSO41Ev/CQrCRv",
  "C3F9ctK6yfqKT+ozJmtjQ8+Befj9Le0OGi6MKlPtAqkRnxPg4iijWgVSox6coFYE0p6XDk/effjoJEtKpcmKV2my5KVJzWBCgx1t",
  "lvx3gXJsPKdSwq5EnCcNrhPgXCu6LhhAHRpmV2OB4rI4rzg3LQMPHOeyzS+1bby8JLLlhQGua7aMWCe/bEZFEKG4jFIwqmsdHkrj",
  "lS5P+vo88LlGbX6MZGO5T2WKds4tqWNs+kpciU37qkH+aM2F0fGpVoHUyM+Ji6MSqk0gNfLBafRVIA3mn0uIH11oQjJSglJ7Npgn",
  "xti2vtT0w8db/IgrjdlyTHxwDD6JPBnnyLwsfiVS3N7QdQgFSExdJ4NtLqcQS5y1khhm4lWcIujnxebhocSmPmjH/WO20Enrl3wM",
  "bof24Ss+5g+sH4qMB7L5ADYuQ5cpVmJtjNlvPlXC5kusQlG7LVMDJl/apS0xbIxzBvO+IxdGfaPaBFKjPycujipQLQLJTxiJvpw4",
  "/mjlyiU4EWt3QFnfc6BZmxHNXyVkSUwSF64QFZNsjiU9wDmENcYsHhOiJfFESpB5bWNYdvyIDLW0OVaktK/rMMTWKCGx1D+uE53T",
  "R1gYDzb6sW3FxjmWhkiaZ/Y0pu24DWncYsm6oFIfiVPBX5CG+kUjgM3i5WT26G+20jmhHZabI8uJPtmYxSqLqWic0vjirmO7Xzo8",
  "KB+r4eO8W3/yk2UujPpGtQgkf05cHPXKYAskPzjLOdGJAyfgP37ssUHZZ+v39zQjOVlCYltLlrwkAYpTnsgqw7naUX88SozQoqhB",
  "vPJYTPiVlhFs0Z8euRfXMa1n7Ot62PKkxkxtW5R8XWRcalD0A/m4LScalKxJv/AQ/QIcR798br4sUBhSbFu4fqHI+mtbCscsFpdP",
  "yuOlGXhkPOnGOif5pPXEfJvHaHmxOcRsxNYv+aXnpqnpx9sH57eO/ujxx5ds6OmZp90y/DxXzmALJH9OiIuj4zBYAskPzt450YkD",
  "f/T1E6tXt2t3wMjv6ZDkJFkpJb08ATIFwg+1JjWU8BATYeZvSRA2ucoUalrSmHY1RsL6XE5pTI1Lk/rkFPsWQ+bo+snc0E7LkIYO",
  "gMp+BZeMshglJV9HmArbVHE8EBthuVjv0vUNRJeAtAtz2KW/FUJ7kbyf5pXDSGF0SH6/k/lqXQieL5fbkLYlFGybkPxIaX9geGjH",
  "jtZ7Nm++Sbtl+HmudwZLIPlzknBxdAIGWiD5wXliTnTi+OzatYsG+ts5u8PymKQk3YkNSVVqVkKe1GJfEpyWMEh/jGvJAyi2DKPU",
  "pdi3ZfWOratQoV2+bmqTgk5aH7Oz3RvF9c9JcY/vk8fIl4N2XL7u20gUIr3HBileaKlrYR8psp72/NmyZF+wXbaUEANhUuE8WYjM",
  "1wFUFld8Sv1PtAUxjNRPdw/8PUfHu4r7u5dd9hE/zx2fgRZInnuKuDjqAwMlkPzg7DvYT79+4YW3a7cAPl77bGfnIu0OCLsPHQli",
  "LKUrJDFQ+pV3wH5KXuWk8bwYeTthy0bNEpO1ESZWikcyPyH1CzEUmR+D5OtbXB6hjXPoS7h+qV8Ox1MxW46IFgli9uI44Hw00rqk",
  "5aotGNJy1B9ttZtNSum+zTAfPPB+MukFUuxcTBrmFecXoD+Xqz7hgX4pFtcfDbOx3n2ce37OBPhyRG8fp904c+by9zc3L9aucxwG",
  "SiB57inHxVEfOdMCyQ/Ok+dDF13UPmfMmC7tFhjor/av2rN3PrKSJS9SngAL5AlSJ0lykxhhTMZTiYlV2uVYYrQCYIv3JtEUkb4u",
  "Q8bDA31gSxSXxrGiB9fMyL1z6IOFFGefDMUlhX5cWHlM7MdSiuuWj5f6lm9zReJzRCptuz2fxTH28GgFsK68PMRgJPPgo8wvbGta",
  "ltW9xTxTLOvl9Yfz559dcUXV/HBrLXCmBZLnnsq4ODoJzpRA8oPz1An7ruKJFu9aB/qbaylxp6TFdupLosySpbUBv+JtMdSfzdiI",
  "AsZiZPMjwSG3cElsscd57BfHOM7lGKmJeexnwwmJCVjbetHX1kJthQC6TqFVqVRCxuJgvpzyOXkfnnF/hYGyfRdJ61karzK2fQBz",
  "834luM2l4kqXKmNWcpK9fL2Sr41kc4Ppx9t3DshN2fhIu7d7jd5/3nmLJ4wYsUu7Th85UwLJc0/vuDg6SfpbIPnBeXpcN3VqR29X",
  "jwbyd48sWUmCCg1LVGJD38SMWMvp9ev8EqucUluhn4XiEs1AL/SSpXKiBRzLvXOSLd+uSnEIR9KyeotZXtI6oq/zGSSQ2aTWvgo1",
  "W3/OydeT4yCGqkRyU8oMAoUal5Uo8dUFoaq0TNlOPU5yKNCCLZ8URVXuq/dTxW0njDlwfH/LloqvO5wz/eO0U6e/BZLnnuPj4ugU",
  "6C+B5Adn//D6mTOXabPAgwP09eX1+8t/48jIUxfJLcUkBnpLYrD3OcEFR0m0sYS+JlO7EpJsxNKnJWJJxoolbHqA8vWOETQR23xb",
  "Rh7POLmknc2PkyqtR+/QT+OUTIoCRDqsxLcPwQsu2km2bL0DsBctij0XoUKLBd4WKdSFiRyTR5urDpxhbdaFqWeY3q7YvmHWrGV+",
  "1ej06C+B5LnnxLg4OkVOVyD5wdl/9CaOnhmgj9Ve7OnpVRwZluJA3hYkuWn6CoOW8KLAkJql0LakqAF59QKoXRHvoikiU+SBDvzT",
  "GFgKg+WPBMs1S7YOfSCtexYR2xnjnS4au9I6qS1fju1fm1dOL2vVyzbD20pxqu3R8nUAcU4Zva0XwFgaj89Y6XZqo3L8M8Oqbv6N",
  "wVKumzatQ5vOaXC6AslzT99wcXQanKpA8oOzf8FHa9oscLxf5e1/0te2maSkGSlNcxQ/cCsZCV1Y8Ns3mu5ibSQRlCOzJF5hOHTQ",
  "ryhAZBnSoA+K+GmcOCF4aTuadCYoW9OYoLXOxIT5VSLF7gu2jMRx5+sveReXbDNszO71MSqtJ0bpYc+hAe84o9LUCuTzhWCQJWid",
  "ooZS4lzs6t7W5zSumRgHlo0HKl9JnTNmTKc2ndPkVAWS556+4+LoNDlZgeQHZ/1SSFaalMxWkteE3q66iK9OsFTHlpZsGsdDHfwL",
  "87Q2LEopcCtxTeQTtG3LZ/INRewWQddGhUilyAxTbo+h+kK2zDTnBLOjYDse+m2wGArepXHjs6D9IjF+hQVxn1Ui+z2k0Mj9+Dzi",
  "IZRskb1FKkViScyBo7ev8Pf2JsY5NU5WIHnuOTlcHPUDEEi/f/nlJ/xdnXBgLvWDs14pSVeFrqWm0rr3FGcjTJQooRXFlNri1aVg",
  "5399yOrjIfGO70gPLKMXsBraBEXPPq0Eq764KpVdk1wprq/FZ53PLY0TZ4VGipBaBuJL0as0ObFfMmDrBHM+xL79MGVAlh3EUhiQ",
  "MXGmV45ZpMT1KK5P3nbqE+QT5BXt9ornnpPHxVE/gBsQP/bkkyf8Fsby9etvHujf33EGDktG5UmpcqrNrwAZMEkpG2MyRvqjSAol",
  "1NKnQxFJsseDC7AIGrEiHD0+5lH0PP4aFDjh+iZO6Hfc1dXZBZ/yCdFSGMJczi9dh/h8hRrNwrSKy8wJe7hkPsAseW5MBOcLFbGX",
  "GzJkDPQy7tQNyCfIK9rtFc89J4+Lo9MEwuiWBx7o6Ov9LX/82GN3+kFan5SmpCQqUlZkK09aaKd+6QjBLJMwoRWTn1nTkiLBkNvy",
  "pcQrUBpHU28cjwQDbBwtQktaQrlHOWXrOACUL7PSWpRsjTS45cUNU49QRV8lfoypdZpWCBDBfIkhz0HYw9l8NNHHfpfnRm2coMi4",
  "NgKVrmIZ9vz1Nt7f9PbTGvhba9p0+gHkEeQT7Z4Qzz0nh4uj0+BkhZHhB2n/0ttJ93R/auFkOXHy6S1JwcIxYC3xCw9Ibnkx/ySS",
  "yiPCLUWkh3lxHkd7T6kBHcrjgJjIM/IovUW0JSYqBDoBMuMkppW79mGyuGArKvmWbx0s+ZUfq/h8aacCiM4hPJfSUJETRqyvY+iq",
  "KZD8e+MEw2eU2aNHV7zxekMfvtXp9I2TFUaG556+4+LoFDlVYWT4Qdp/9PZjj5dMnLhCm2eUs/VbOIVUKgnNLJokeyWlyWKQQOjD",
  "VDSnnqbSiuTLLPcJo/Eepl7IJuVLsWRdjJra5cvK4cwTLLmPHH9JJ0t5tNK1hEe5l1jLzMmAKCmSxjARFGHfLDJWYSeVzgG5G8al",
  "r1eSon+FWGeKyyZNqvi6e2iAfnes3jlVYWR47ukbLo5OgdMVRoYfpP1Db+Lo+gH6XZW5Y/lO2fIPxUNJ4hIbUHu86hOQgWISK022",
  "MU6AbXsMSVATbay1LSF0Yj4f5P5FSj1pgWdFKph78VR7vrzePHPgX7qORu/zbbt6X5feYvZOb1drzCwxjxMWfjGEuIYZJTfF5z22",
  "EdCCsuY4nr/ULqe4B05le08VfEFFmwXu3rRpIf60iHadU+B0hZHhuefEuDg6SfpLGBl+kJ4e+Eitt68O9/bjkGcCpiBNQoU8dOKk",
  "hLkslCCVElluYTuzhCZ6SLQWAWWoDQQyb8H68E8zQokCC23aQKV1EqLZPJMpzg0xK5PZs2URjHE8t0u76NgL5U5mse0rpXwbQz9z",
  "rPRxomHbWFlwGhYvPMj/4JvvbwwBDgc0Jor4aSdVgbSs4n5W/2y82D5zvH7GjIqvO5wzP9vZecJv9TqV6S9hZHjuOT4ujk6C/hZG",
  "hh+kp07YdxW/noqbQnt7B3umiYlSE1S6kmR9S4aos4Ql2Qz9IGws0YmNWFQrpf2cOBrMMlocjt7wg6cVnRaIluhcEqJX6Me5aV+A",
  "vJ0RDKU29K0QXZeA2MMDY5fsw16QOLrfDT4P+lzY/ga504nIYkTMlscs0Is9BGEsbhd6xeetNG6odby4yvALyHqkseunDczvDOFP",
  "hNw4c+Zy7Rb47Nq1i/zq0cnT38LI8NzTOy6O+siZEkaGH6QnzydWr27v7arRQP+mxyUTxq/Mk15MVpLIkj2hCSx5CpLMsqRqiddE",
  "DmPBZvMtvtnYtlYaV2KcRC4SbDCKqnyu+ait4B/nZ2PHReMGx1Lf4jIJfSrYdbKNx7nZPqw0r7Ith9vDwrjcJ9oWH4JIKGmc84Dt",
  "25x8PIffSgve8V6wdA8Sl5Bg3DwWx80ubXmAvXwdzjQLe3n94fz5R48/7r+3cxKcKWFkeO6pjIujPnCmhZHhB2nfwX765HPP3abd",
  "AviW2kD/9e9JI0fskkRVSMrAfv1Yk1mW1OSdvfRZ8DEYk5gmOqk5Oye3MGYlLy4nYcthW5at/eRnyw2t0ESPloy4/ubLOOyUeQtx",
  "mQFblqwzivYTlWOAFKfogzi5zWLG9eoDmJPETSgWpLcYJfuPy6JvGgntYDJrKTaXYJmcmfYx48blhAez4X+iUuyibcIAf3MTH2n3",
  "9pX+ezZvvsk/XusbZ1oYGZ57ynFxdAIGShgZfpCemBOdMN5/3nmLB/qvf08cMWyXZK4AKyQ71kYSTsXEJckv+Io11JhGGywsTJDJ",
  "FhOpFIULFqRpsbQm6q/3J9ls8WOTFDqkzFRiKI2RomfrGEj7wUBft4+GXrFlVNr2NFftsMl+it3wUFx22o+AdaU4iUInA3aO5etm",
  "3nwOdBttmbIu1k+ISNaxUqJF4mnMPLb0tcR+U9Mlkwb+I+aPXnllr+exv1q16uN+njs+AyWMDM89RVwcHYeBFkaGH6S9c6ITxiUT",
  "Jqz80EUXtWt3wLhs4oSQfCx1ISmlmkkq9ApfnU9jOipt1MAEjRQ8WFtLJHSYADm/tF1KjBF9inAO7VZsnXTN5BEU4od4JFtucE3e",
  "1s7mqC/suV9fyeNJDNkmUhovX9fefHLy9UoFMfL1z+llLEzEXKKt4Fbmac9H3I/0lqLTuE75zKydFpI3OT/4DcaJHn9Lrbd7j4Cf",
  "53pnoIWR4c9JwsVRLwyWMDL8IC3nRCcMfJx2vHerZ5K5Y8d05kkJsJ8lu0yQFN7tZwkxzgomWm1O6IkfrRJDC32sTZJXkRRByWIW",
  "3ZOXxeZwYXbZEqwv6yuwtrmW6KWtLSPuj5LCsTxmwuIaSSClub2BUfO2FuabvdJsrD9ulrerO7KOukyLBArPr5ZcAJk/S0lf/dJz",
  "o30ZMz+Mp3aaB8yXNfrXnzU4f/T1z664oq23j9eAn+fKGSxhZPhzQlwcVWCwhZHhB2miLyeMP5s/v22wvqF29hj7rSNNSCFLaYqS",
  "xyKWtADHmdxQMxHGBFoynTbMDyUmTy5VWhKDhRYUesSke4pIfCmMZaTlEVlGbhAwR5toa8s43npxjONlYStSsm5xXXW52pftQJH9",
  "koD4oR09Ltv2HdeFSGxpZfEzvzhOJ9qsLesQitRF1CXOl354oCg7GuqjyY4YCv1subTbts3VHyodaPDx9h1XX73weL9W7+e5xGAL",
  "I8OfExdHZVSLMDL8IO3bCeOjV155y0D+rlEplwVRxmSVkpbVgAnXEhgeiCXTysDOcRM9pUhMjcE4xVicR5v4iq18eTEGxuKCim3O",
  "S3MZL9ltOTYnX26O9WWuzWOwVEoQUSHFlpege7LZvjK7tDFPbKlfDsfybeEcoOtYEXzl3uZmiIGxbLkANQquPkmRuaFoLXMyG/oQ",
  "Rfk6mB39FB+FY7YMY7DEEcAbljtvuKHVBdLxqRZhZDT6c+LiKKPahJHRyAdpX4XRQH91v5QJI4bvmjBsaLckJE1OTIxMVmwjmVni",
  "CrXY2ZZEJyWgWY1+ho4pxTGSCygmyKzEAf1IKBYTbmyzaDs8RD9pa9FtkHXSbTDgy5pIDX812HgBc86Q5cWCObpOhbo0Vurbvu0N",
  "iSHboX5YDlsRGRMjl1kE8zCe9ief21CsljZD5MuK7SxobMpYYaggrC0u1ynFsTbH4Gg+oRnal8o9cYOHC6TjU23CyGjk58TFkVKt",
  "wshoxIO0VoSRcRm+EaSJLE9MTFroaOIqQBv9Qi2+JXPzMbWl5FceEz5Sy6NBf7b0V7HDQ3E+fWjL7fTjctm3UXYxRlJL0XWXZpyV",
  "tcNgGqedYyz5nLTUYI/baHWaD/JZ1svnsNCWz4v2WCySjatPaJiPPa/SLiUMYZRRORfwMQce5kXicy0dPLCdBJfWYkzLEOICjjXN",
  "HTOqa6C/vVkJF0iVqVZhZDSqQHJxFKh2YWQ00kFaa8II4KZXS0+StDS5pbbaYYtj/FglXs0JDuZTpDydAlgLcbMiRoW25Gfxiuso",
  "JoHroWO53ebpnBzEsqsciI86tTkPxHYYLI4nH5CW1UsJy0KD62K+bEvJt81q2DBPKR1Dw+baNsg2hQaeo0rryBjE2nHZVmOeOQXM",
  "VnFMly1tKebHtu0vFNx/FO9BknnqHwxcNkRJ5T8EOxi4QCpS7cLIaESB1PDiqFaEkdEIB2ktCiOAjy4saVlSJKnOx5jQOALY1uRn",
  "PqG2+1KQBIHMsxIezK834pjFFBvnJdiuNMY5oY9B7UstcS2e+efLQNJmG4hN56LDtvr2UrheqdgcQJ9gU2dZB9TiR7hPDZtPX2vb",
  "fpFmVst+0DErFH9aStp2s7Stn8H9mZON6wAqWX9F+vDLbHYVTqaEBxkXYK8gkLR/SRAkYqwSXCCRWhFGRqMJpIYWR7UmjIx6Pkhr",
  "VRgBnPTzBAeYoNBKySpPXGyHEgzJjnYqOXKVwOaFGgk5jxOvQomN4gTksXL/ItrXSuZkK5DPwXLiNqmN4yDUsowEfUIJRls+7dlY",
  "VuBD32KJNvMLj6xTTJD6jMU+yf1SjGSXZaOOfuZBbPkyHodSOwqouFy2TeTCrTCWFV4FCm3zi232+ZA/x7SzXUkgHWu6buq0Qfka",
  "//FodIFUa8LIaCSB1LDiqFaFkVGPB2ktCyOAbwThN12KycwSFZNVIm+DYkJjsi31IeaT4mktC2TN5YUSYvDjoCJiMf8CIa6sP9sx",
  "dsT+HEpGiUFEjM7L1zOJGk6RMWyj2ENBHYoJr0qF80NRX4uP+YAxpaF9rcWW+6Gkfj4mhE6KzbH0vIZS1pYp0gfWB+aXb4ONCaET",
  "BZWOSZ3H1QmV5sY50laBpPPBtVUojkCjCqRaFUZGowikhhRHtS6MjHo6SGtdGBn4VeCYwGJyY5JCp5jI0GYSM7+YdCvZpCixQWzc",
  "EnABzA9FmvKY1xyLy4txzaalpA3yVUjtNAZf6zBuPg+xrLaYbAPOLy+AdXlsrp+1Ydc6GzObzGcjjvH5suVrfCCDWd/Q+QnGlLm6",
  "PSJ6NG5pjTEpQdDIOsvcQLBVIq5T2XJLScu4duqUe9VYlTSaQKp1YWQ0gkBqOHFUL8LIqIeDtF6EEbhu2jTelC3JKSU0JCv5KETb",
  "kiQliTHXsc1xEOcGW0QG6RfR+ZVIy4GPLt9scQyFMVI/lDBu68uHUtJ2cdjmMU4k9umX4udzSd6uRB6XvroOFk96FjPVwNaBcExK",
  "WIdSKl1pizCoVQKXn2KCFDvFyudYJ193aUvJ2hI3tfmcWKEfGsnH2mIO4uisqrxqlNMoAqlehJFR7wKpocRRvQkjo5YP0noSRuD1",
  "M2Yus0SZJ2ZJYrHkVO6bJ5OcJr6yfhY3DNi4JVCAvtW4QboUS77ssAJxXklyTn0bA2qTji3X1kl9xar+mR+gz4mL+RqMW7o8AH/W",
  "YgvrCeKYNGBLc1lyX/iZHe3MT+3Yz/wIMCeNSTwrMZbZMNfuCUvrIoNoS52Ic0MczIv3JukYGuyHYjFCqQVxBOpdINWbMDLqWSA1",
  "jDiqV2Fk1OJBWm/CCOD3ZC4eP34lEpMlrpgYkcAKSQw1bCHRaRskfx0XW5oXfcTGMUnGYtNvtGmM+FFRqMVecgM3wbxkk5gFG/qG",
  "2gv+6OtYeEQfjeI4i9nzKyBAtsV8DAaL2FiMaXPzWmKgh/HMF/HVxm1A3+aIMY3renCe1nFOsiMOl5PbAsFPWxIr9jAf8TRmtKHK",
  "Y9MsJf65kDiH88RfbfQNNWzSR/tY04ThI7qvqRFxBOpVINWrMDLqVSA1hDiqd2Fk1NJBWo/CyHj9rNnLLPnznhImq5i4pG8JDf1i",
  "UsuvOlgCNsriaDE/mWc+GjvHlsuO/Ndic1HS8oDFwnrJPTTia7Exls0PNRqpbw+sZDwHvrK85C/rnS8Hy5Z+OGHpmHTgK+Os2Sdl",
  "65T50Ydx0C9/fhgnlnwsGFADttGQrvpoHedwmG0WkNbFbLSDODfUObRzHvcXfRgDoG9xm5paZ8watD+nc6rUm0Cqd2Fk1KNAqntx",
  "1CjCyKiFg7SehRG4EUkJScqSmyQsS1pIYKhxNSDZ6MekJuOW9GI7XV2ypIy+NNDWkkObzontvADGiO0SZJ6uS474y7qhrfF0fZJv",
  "6psNtX0UZXOlLY8aRwptqVgM1lHQSCzU9AHRV8fTWGojpvVRIx6McS7Q2EUsBtvSFxv9UBcFZBozGD+zaby0bogRnm+dK0XtbKu/",
  "lHwcoE/7NdNq56pRTr0IpEYRRka9CaS6FkeNJoyMaj5I610YgUsmTlohX+kPbSSpPBHmya2ynTZLdrGEh9LfNELhVaYwJ9iBJeaY",
  "oFHHtrgIsOWJFBSSurZz0rKtDZIP+lwfjZXFsLjWxrgsPxuTeBo32ULBR4UyyKp0DmpZj9ApbEOZH8jXR2sZoB+M5dupdrUxho3L",
  "kBb1tb6M0Yb1Kl6hsjksFhMd7huby3Ful9riOpXb0Jd1C40FM+bU3JUjo9YFUqMJI6OeBFLdiqNGFUZGNR6kjSCMDFw9YgJjcrM2",
  "QCLL7UxsbDPh0YarB0zCZlN/HY91sCPx2tWGigJBbcDiyNUS9GU8W5b4wg7foo1Ww/wwzj6Abw7GpQ4+HNOYsWAQMdiWGn5a0jJy",
  "OybRzpr7QGKXjAmYY746Py2fc1KfPnlbvm6vPhYj+ls7j4FliCMrA10RSniuME/m4r4iPh8ioFCLD9c5j5mWxRhl+0d9F0yfvXzC",
  "8MH/e2qnQ60KpEYVRka9CKS6FEeNLoyMajpIG0kYgZ+fd8FiZC1LVpY4i8IFdtQJSY6ZTfxLfIpgzHyyWtrFpAlY61iw8zd2YGfB",
  "A9tpHmuAOhds9ONg8gGFcdQhBsa4fTBo8g9ti1/wN19tmx1EGxra53LpLzVihk6KF0p4yGNqQ9oWj/5pWTk2hz6lZDFke7B9EKsy",
  "hXNkm/XjMrXFOehLncfmPuK+Y5/zbG52vOgyWTc1vX3OvLp4HdWaQGp0YWTUg0CqO3HkwqhINRykjSaMwJwxYzsvmjBxZUp+luxZ",
  "5F1/JNksuXEe7UC+0Wa2kkRoPgAtnSGPObnQkvmow4OIlBgvRTDMxmWaP+ayb7HggzH5+E/b9OE456NtfZyATJzZMqxNzDdv2zjm",
  "FvcZKGnr8oDML10fjIWOtbE9ObSHOq63bpf4Jhvn2TakktYP+0W3K/ThZ/vR5nF7LL7Ok3ZWxzbXjVhNJowY3v26Gv5IrZRaEUgu",
  "jIrUukCqK3Hkwqgyg3mQNqIwMn5Brx5Z8koJjiBxFt/5I+Ex6aXEx3lS69xiyeZq/Bgzq2NCD36SsGVM6ziu8TSWJfC0HBunPYk9",
  "3RZbBmpr5wWOFiuUuF+kz2VyHmyppI+OQDYn2rE+JibYh5/Ngc3WDaS55hPsOg8l347ojzrOybY/s6X9A1+ZWmFMxzks6404iBeN",
  "mU8qjEHgq+smy+e4rFOI97Y6uWqUU+0CyYVRZWpZINWNOHJhdHwG4yBtZGEEcEPshGHDu5m4KESEmNBScovJXXyYKCUhSqEvH2xc",
  "Yym5X0qiJO+mZGp2LovomMRmspW4qMMA1w0Oqc2xdPWHfiwpnvpJX+eJHf4stk9kTmYvu2KmheuGIFqjGfzkqpX5ybJQ60eBWA+x",
  "qW/wsbYUHWe7pJYSxnUOQJsCsfcY5ofli6NhNgX+JNkSRT8uz9pcDkPT7+fOvXixNOqMahVILoyOT60KpLoQRy6M+sZAHqSNLowA",
  "boh93czZy0xkACayPKmlMUtuhSSu7eI82JLdrmDkFOZkNXxlOeof49i4ipG4zjYXbfhmMczOvpGP0T/OjTUeUjuPIWPSzmJISba4",
  "DWLHA/2MOCezsw790GBcnZ+th8SM49nVJg4G2M+3CWMQcOab/LmesKOGKZ/LPm0y1+x5re3y2IBtxjdh3dR01eTp984aPa6TPvVH",
  "tQkkF0Z9oxYFUs2LIxdGJ8dAHKQujBK/ev7L2rUZE5iU0DZS8sMY7aVJUfpSc0xK6Fis6GPtzCaJVArAmM6DLfgB9kk+N9pkHtfB",
  "YkThFNry8ZCOy7ZhDLXNlUI/EzOMzTawZdBP23kRn1CknRe1RZ9Kdvbj9ud29M0/68O3uD9h1xJj0g4Kz5cZQxvbW7p/LGY+h8I0",
  "W4ba4jqrn83PnwuL+546vWqUUy0CyYXRyVFrAqmmxZELo1PjTB6kLoyKzB4zrvOqKdOzv4zOZGkgCUqCQxtJLxQmOiZDjFlitfFC",
  "gpSEyn4xkVubSTsfk3VQZLnoqz3NxfpwjONMwPQxO3zMP/mJXYratG+iSLYvFqO4LTkxVrBTLIR+MKbYWTzMxXJkWcFfCvxpy5ct",
  "Y+rHddO21ly35GMx6IPl6rJzm7QNts0P/Rg7+MkVH23nftK3fRGKPH9ydSj3wfPK+5VszqxRY7teO/3surkR+3gMtkByYXRq1JJA",
  "qllx5MLo9DgTB6kLo8r88vkva48JNvQtwSGx5UIpEn0tMWtCtGLjIhTQTjFzcgEBOD8TJzEO7RZD6mwd0JZ1lXbmo3VcB50Dog9s",
  "WmS52masbAy1zMP6JWHAeCkma22HRoqX7Czo2Fg2X2yIDzgWly1j3D9RqIlfHjctK3/uRMCoWEk148u8MIHLYM19gb6Ns86Xm++T",
  "uN8xjmWpD9cZ7WNNt1zw8niVshEYLIHkwuj0qBWBNKy9vfZeTy6M+ofvb968cMKIEd3zJ09+QE2njAuj3sHVo0d3brlx84F9zTEZ",
  "SqKzRMwSkx1sOp5sbIuvzIc9jdNfY2lMG0vLK/qlccSx8TQHxGVIL++bP2rYUxyJzU65Tft5XIuBDmOxADVnBf+I9aUdKs6hhVbW",
  "WDezo5Z3hOprj/DBFrBtD6hZoZZtRB26uS/jA+lok7V1QRoK/tGOhg3w4VhwxP4S4rDuI/VNcekwc/TYrt+97NU18Y68Pzlr1KhN",
  "r5k+/Vvf3LDh5w8dOzZazQUG+jznnBg8J3PHju2CwFVT1VFzV45cGPUvf7Vq1cd/6yc/WbbnpZcmq+mk+ctVqxa7MDo+Hzz/5e2S",
  "XCWtWpLlVYBoC0WETRw3O9sUNBhDmx8vgZgnDZlbMl9teOCYXZlIMa3mFRX4WNIPbVwNKfPHQLIxgdOOvmwH6swWS24LjcKYFdhL",
  "imw35mbLteUAsefjUod3gXrFxebEsWhjbLQlTokfl5Ew8WJzWWwOSPtODUIeozeGhePCQDxKsbQM2958e35q9oUN+9rqyxWk0z3P",
  "YV5fznNO36n2K0hDjh3LXsRVDg7QN99zT6cLo/4HJ5YPXXxx+8IgYMK7rD792QEc2J9Yvbp9Q0/PPDVVpNGFkfGRn3y3Y2X3lgVo",
  "S7KWxBbQJAcojLLEGxzSt5E4ZvNsvGinGEnz1a51FDhSl84NfVmvPLYtmzZQaW5uj8k89EEcl4fkA4uNJWw8EBrHjsWeAP9sifIo",
  "bXlI0TDCLQkEo0WFDS34IXaMFduhaJAjx+y9Y7LnPvjwDMQ4UtPnaJgr7WwsVLQX4liNSGjb/JJx9bF2eIjt6aPGd33y2ne0jB8+",
  "sqb/XMjp0pc3zmfyPOecPHg+IGyr8QpSTYmjtnDgP7JzpyQX58yAg/UNs2Yte/3MmcvmjBnTmR+04eTQjBPQQzt2tOKyaF9OFi6M",
  "Eit2bW79nUe/ew+Ss4kK1HYlACQ7eminKxql88psaq8ksFAPG3KkzB+G2A6UiafM1+KA5IMCg9bWL/PHQ9HHxgQOCLndZgDa06gI",
  "DtTymNo2oyAmpJ+1tc92sMsYoDABnGt+qW0xbU5qa1/9Ia5Sn36VRQ/qkjhxnPPL/KSPqEOafvuS19zyplmNe+Uop6+fLPT3ec45",
  "dfBHur/06le39FWsDhQ1I44+29m5CJdGtevUAC6MyvntFd/peHzn5gUhp1mKE5FR/JgGtpJxrc0nFzHAxjmmYoo5ucRGH0nfoa3p",
  "W3xpL21XtmEWYsjHXNpGnOJ2wKJjEgdYTZ/YCUg/w/xthrnmXiYcSrG1yIWO1FkfPrkIsatHGBWbiRtp0ydvyxpn80vbclt2qEE+",
  "TtEU2tqXcQlYnF/qh0fUJrDgf9ao8V1LX/GeZsx2iN96UXv8UnPzHb932WWLtFsV1MQ9R/g47RPPPttQ38SodVwYVeb3Ln1VGwQE",
  "0p7UIhqY6vgtLYoA2jDObz5BkADadI7W+IhO06/OC37hQXwlps4Vf9itbXb6SrHYsW3Q15D1z2zw53qVxLJitjDO7S65hykUximd",
  "X+ynbURhLFuGCEC0Mx9+fFm+ThSLwa7+OBGmGPRHm+jc0LI4WG6ivG2+XI7NZYkfqWJ5+vxgmaXLkf0kNfYV1ovj+X77X5e8puFu",
  "wj4RfbkHyakuPtfZeSuu2Gm3KqgJcYSrRv4uoHZwYdQ7M0eP73zn2ZfegURniTQmu5AV8yTIOiRK7ef3HnFualsiTXE5hn5Kpky6",
  "qZ1iC8Fg47jSQ0I/zs/aGNd22c3OaGexWNhPYoHrmCd6aYcCcrEg22Z+4sNx+oYxExiYV/CBzfpo44SnYhPzbF3Mr1CALhv9GCPN",
  "y58PKdLGOuCBfgWCDTEBxih8tGgbccQH6x9qi8l1Djb1ge/LJ82894rJszsQzyniAqn2wH1d2qwKakIcVfMd7U4RF0Yn5v3NLe3j",
  "h+NvrqkYkiRoCV6LJsFCLW1C8cFa+mVzcpBM7epSQAZTogY2l8ka65LH5JQ8vgkMW05sm082LrXEzexhIPZDG+O2Tma3ZQCrSd7m",
  "XMzJkbjwQ2xty/rLSqJvdtYUM+qjvuhTAKUY9NF+9EVfi9ps3WVfml82bu2EtsMAl8u5IMaQ54XrgPLbl7zOz4vHwQVSbRHy/M2n",
  "863p/qbqxZHfEFc71IIwenH/geYLvvaDYwu+9+NB+/tT44aP3PU7l7y2jSIESU+TpbYlAaNtttjOEqX6MtEnEQDyWKlWMZLbQpEr",
  "KVJjuelKhyVgSfIly6Qt9aXOx8L8fBm0U5yJONE5ALUIEGnjhBT6YXlYNgwyV5cf95fOQ0nf+kNsraUwXt7nckIbfuprMeMY5uiY",
  "YDFDnZaPPuPLPtVx3GUU29LP1sH8dA73k9nDvFAD2Ij5cszm0u9Y0/vOvfr2GaMnDMoxvPulw5Ov+tZ9u1DUVLW4QKotllXRhZCq",
  "F0f4xoA2nSqmVq4Y/Xj7rnA8HWtaf+DAvC+/uGnQXoivPOvcZVdMmnkvE58mRTSEYAv2mBgtOWotidxsYudv4yDpQiyUJVQpbMek",
  "rHY+MOFGP50r9mDM7UVhpPasDWRcfWy9ZK7aCsLACnx1vYn6FAru1wm1+qf9k9bDlpW2KffTEkbEX+dxTjAKNm4x1cfaMl+LtEPs",
  "2Oe8gggLNbebc7Eutl9BYR7WE32dw/Fyzho5vut9514zaB9BLFm7btHeIy9NQlm1e2+LmqsWF0i1w92bNi3U5qBT/eJo+3YXR1VO",
  "LX2U9kAQR5JwQvL58rrBE0fgI5csaBs3fGS3JVIkYCnaLk/EOhbtYTPCQ37Pjxhhj+Pwt3HWcb7V4qdzoi1fDu22TkZcx17nBKfY",
  "t3WiPZ+DYqIht0mR+Nn6hULBZUIiWw8dF1s+LxTxsXXIfUMbvhhHzLRv0j5N+w+luC7oc1naF1+M52iMUAOJEefbPNSIzT5BXTqn",
  "qenWS24c1OP2K+s2tNk6fvnFjTXx0Z4LpNqgmn6qp+rF0TN79szXplOF1JIwwscB39u0baEl7Id27Fzw4+07B0184+bsXzj36uwK",
  "gCVFwoSIhGmJ0ZKlJnQk87I5wa7jKaGjFOMkcWFxTADAB742j7G4HC7L7OYvNrRDgQ/HidVFLA7hPPYLJTywrTHhp4UihmNxmbDJ",
  "HO3rmIxjnrQxnkhtjpVi44iWyHxlPbh/7PmwdbHngSdZ2mxM5mDMbNEeQqo9FntuQvnpOVfc8fJJcwbtJuyvvLihbeOBA3KbA9b5",
  "exvD66lGcIFUG+CnGLQ5qFS1OKqWneRUptZuvv7e5m0L8VEATuoASecfnn1+UL8h8TNzX774hrPmLWeCZGK09WMSZuEYEpIV+pl/",
  "3hYBEWpLqkLBjzEkkaOBYbXJ8tQG0vrYPPTpz/XCcnQZgThVfdlEkk8JXubrXLazq195iT4swPzFFnxku6TQxvWEHVd0eCWIgoX3",
  "U2GubWOMAaSfbGhz/7Ak8cixvM2HFKcUXE0yZC6Kzrf1tWnWxhjWnTb2m8dNW3nLea8e1N+C+ftn1sjrheve1LThQM88flRdG7hA",
  "qn72HD5cFTdlV7U4qpad5JRTa8II/N0za9stodnJ/cEdOxc8OIhXj8BvXdTaNhbfXrOEG2pL7EiMeJHCFpFkSVv+UVm6UsFa7JnN",
  "YnMf2HiYH9qW3G3fsGDZKX4+T5I6fGEvGTNfEURqk775iA2T05gsy/wLfiygzB5qxtSx0LBxbpfZ6WP7JM7TdrypW/2sTYq+sS5r",
  "a3zr6zi3KRuLPmE5aIcG2lxOth7qZ+s2btjw7g9f+IZB/Qjrrhc3tG06eGAe1ifnKzXy0ZrhAqm6qZZbaar+YzWn+qhFYYR3t3iX",
  "yx4TD0t4N/zsc4N69QjfXvvDy966UNYnJk8WJEyCPgSTfQRmH+EwmfdKiFcEM4LN7KHLxM04cfmokZjDgMWnHS34YJ6uSzZW8BWb",
  "1rCFtogFtUWxJMuiD9bFfCgsaGeffnF9rW9xQuH85Gt2ztN4OsY4WF+IkORXnJO2x6APbNYOfiZsMhvnhNp8JFbq5yW/bwwF5O2b",
  "z3/douZxZw3q35/6h9V8nch6xufmWBBNG29e33Ogpn6l2wWScyJcHDknRS0KI/DRp1Yv1qYkskg40T+8c9eCB7cP7rciL580p+OW",
  "8171ESRXYIk7JSIkJY4BazKhok9fET6BJBh0TMdZc360h5KLlhTTfEINGxrap9CAnWNxfTWWjcerLnHc5rJtdq535qM1ST4cLylZ",
  "fNvu6Cv2bDsKNcbZFn9bR7UlH9bxChPmm29oy7ajAbva8CD7Qfq0oS4+r6mtU6RgDgUwxxbMuGTpgumXDeprbtmL69s29vTMK3w7",
  "LxTbz3/25LPx9VUruEByjoeLI6fP1KowwlePn9m9Z346oYckhEQXk92xpn8c5KtH4O1z5i9GImQSxjqmZBkTaSiFBBtqJCi7EiT+",
  "Yb600dE59IVN+2Kjv9lM0LBgHHZ0tJZ5jJ/GNZHLGG1AYmNc52KMdvZFOGiJc8Un8wslCRLOkxLjmo1t7BdZVxkze9G/dN3ZTjEK",
  "tuCDmCJWNEZhfWQ89fPtwTfquGyNjfmyTmlZMa6to/lJod+8MWet/MC8BYP+N6fw68Vcb1B8LmG/e/PWmwb74+lTwQVS9VEtf4C2",
  "qsXR3DFjBu2H+pwitSqM8A21f3jmeTmxg3iPjpzo08n+4Z07F9y9efOgf/PmlubXLGoeO3VlWbK09Q1tIyVVtvPkbHPwcVFZAo7j",
  "uThJMfL5+RwIgygOSmKZeEA/xUwFcBywtj6FCIuIkcJ8s4W2FRuTOfn+wDxrW23POx4wL1ShLhWcYtNiNvhUQubBN5vLOWksFhnH",
  "8kv6oU3Qr7BPQxkzbGT3H17+ntaxw0cNarKAMMIP8co+DOsFuI5BhMt2cH1/b8UTS/B6E4cawgVSdYHnQ5uDSlWLozkujqqCWhVG",
  "4MMPr1xm31CTpKsJKCZoSai0/dWqpwb9owEkwt++9B0Lxw4dUThRyzqGdefVhrQd2IZhQ47QptsRk3EoTGY6R22cCx/zC7XFwzK0",
  "neZwnMBHmxF44WSivmKjv8S1Ijb10XiMnxe1FeYxJuxYJwN9qYMPxRPFXb6PZFziapxgK736Y2O2r8QWCmKKTXw0jvqXkscp7Gvx",
  "NX+LFWKrMBVBhr7WiIMgY4YGYfSy97aOHTa4wgh/zuGza9cs4n5P28SC5xz7mduPr/j/w+rB/fbnqeICqXqolosiVf+x2jVTptyr",
  "TWcQqGVh9PfPPt+Ob6NJB0knwhN7frJHe2PP/nmf61w76B9hTB81sfOPL393OFGP6I6JMxSuM4HdEi0GLFlRuOi2hnaaq7X4qr/0",
  "UTSZq59dXZNQ8I32RCGGjHF9mER1PBuTxG+2UOiT1s3iyTaFTuyLD69QWLwoKuLcVADjc5nmK/YSH1uGxeX65X4aA/18WaGd3xNE",
  "X4uJgo6YQq02mZPFkuVYoU/0DeUXm29cdO7YGYP+DvqTzz3Tvv/IYXlzgfUGcX2lZl/aofOva1+4Fb+FBL9awwXS4IN9Xy0XRape",
  "HF0/bZr/1elBopaF0fc2bV0Y3sXehpM3QFIC1jeYqNKJ/xPPPt1eDX/8cN646St+9cI3hyTDRBSLJlARItHO7bIxScJBFPC+F/UJ",
  "DhyjTURDqCvDvRSXFUlxxE63gNk5R67M6NxY0C+xUbSw5j1gxXGJhzrYsa5pe2jnculbJpRk3dBmje21dahIcMznprb5p+3l/uXy",
  "AczwTaS55lsaN5HiGh887623vPqslw/66+6Z3d0t/9659lb5+AzbkQtC3SbuA7QB7X/xxLOLV+3eU5O/UecCaXC57qyzqibfV704",
  "ev3Mmcu06QwgtSyMcGL+gxVPLpGkpSdynsAtuaY27XriD/W+8C75r55+vCq+eXPNlAuX/eoFb77Fkk5Ksky6tm22HSwBScKsEzoW",
  "4P7QfYM6trWEtsQPBcvEvpFafHQfml19xDcUwjbjapE+7byakz8X6qvjsr0oiGuxg3+8qqQ284/xo7/10WAfmF1ioZ375nGknfr5",
  "x3CyrTpP7ueKvjau+yq08d9ADNlm9QP5FwJgx5yb5r7q9moQRuBvwuuA64j9ALCOXGdg22JjVu89emjSzfc/1PG0CyTnJHlDFeX7",
  "qhdHOFAvmTBhpXadAaDWhdEHfvRIx56jL03CyRvEBBSKJV4giUz6OOGnRPX19S/c/MiObVXxzZvXhET5K+e/5RZJUJqoYkLW9YU9",
  "iRcW2062DfiqXfYNk3me5AoCQfqMi6QIzCa1GBjfYnJ/alvWl/0oKlAyf1leHGM7+spc9UWMrJ3m6HLEP4sb52jf/NQHdiHOA7av",
  "dB6KDGBusomfLgNt8QstLCOH28HYNmJ+FBloqy14vOqsy5e+Y85rquKena+uf6Ht0R1bFsjzLtul2yg1n1cjvXasbmraE95k3Hz/",
  "gy6QnD6DfV1NeafqxRF4/3nn1dxvaNQqtSyM8FVivGPdC2EU+nbCttSEfkykKGLnyVxKGLOE/v89taJqjjlcScBHLVjHJAS0BGPa",
  "Vk3isn1qC7UldtQg78sc+CGG9jmPNfddKBKHIozjXA+JgxLacT/rsqUdiu1TFoD59CktAD6lNoJ+wvxsuaAQX9aJPlhHacv6o4F1",
  "VnEMm66j7Buda8u3NibafPbpb+O2H+IcaWM/cTkUmLquiAU/9X3ltCuW3tz8jqq4V2fP4Zcm/+0qHP+6frqOto/yYsdjeo4Bx1wg",
  "OSdDteX5mhBHSNZzxozp0q5zhqhlYYQ/bXDzjx++BydkOzmzLiYhtpGsshO9nOCLtmf3ds//f889VTXfvHlVEEhtzW+7RbsZKdkS",
  "rr9sS0kCFrslsbgvgk8huWFMw4kP23EsFAoA2gSLhVrbYhYb4oLcJ82lTWst4gtbhRLjoKnkwofjgDW3zeZYbOtzvLxdaSyU0I5i",
  "CrZSX/PP4+g8G8fHa/IRW+b3iiCMPlAlwgh8PAijfUcOyZVX24742tDtsOchPR/6HMTXENpNTXtFIP244+7NW2rmD9TmuEAaGLB/",
  "39/c7OLoVAiJuya/AVEr1Kow2vPS4cm//9iTS/7wsSfuTCdl1BQ7OHnn7+4taaKuRDzJB/9Pr3nytmf37Kqad72vOuuKJW3nve0W",
  "Sawokni5rtxms6HObdbO/cvncj8FY2jbfkrz6c+PWPRqUGhjThQnUqzNWClGqKWPWBaP9sJzpDGTH0tpci74hZqCIxQbj/N0W+Ky",
  "Ux23EbGytsUs1KFgmznH7PQ3m1GII0VtmZ2xmpreNvt1t39g3s9UzbntJzu2tH59w9qbbd9Q+JrgSe14DGrhPtYiNvrBvufIkUm/",
  "+ciKu/7iqadr8hMAF0hnng9dfHF7tfz4ozHk2LH0oq52/nLVqsWf6+y8VbtOP1Grwgh/8uMPHntiycaeA/NwEgZyQpeTc5aswgkb",
  "UCzBh+OwxmQlY2gT2o82XTx+4srPvvotVfWxwMpdzyz8XNfyJT14d491lnXldplo4Tam7Su0S2tp8woM2rZfpC8+jI1ESbHBcZB8",
  "MG+I1PQtjuVY34RRih966ipDGYiDoWPH6F2KRpT5XCKCiUnqtBbhWZUYagvtODc8Hj3G94toc0yL+tnyabO4bEOegTQva8u8ov/7",
  "zn3nLddPbama193ew4cmv/9H31yx6UDPvKPHhqkV66zrnW27XPvSPqCPPONis+fR9ivA2CUTx6/8i/BG99KJE6rih/5Ohqd37265",
  "5YEHOvYGsacmpx+4cebM5X939dVVd2WxpsQRePd99614Zs+e+dp1TpNaFEbre3qa8S70+5u33JROvQk5fWvyBhA+ODHbaZ0Jmyd0",
  "2OyqBN8lE/gBjP3KhZff/ssXXFFVP273Ys/mlr9fvaSj58hB3l+lIoQfj6V9wG0mRR8bT3azIcWhF2NlMUGch776w4ZkyRjcb3Bi",
  "XJCej1wUSUoNc3MwYssy4GuWJDQ0VmhwLK6hCCD0EEuK+MAZbfOjzfrWhpdI5SCUOB9tWyb62RypS2yxXbQB9EcOG9O9cM5bF103",
  "9aqqet199PH7l3xz49qbud7Ydqw3BZ8cAbotsn/Vbn7S5pEgRfrBX2rtJ4Y03XT2nKV/cNlliyaMGF5VVwtOhAuk/gVftrrzFa9o",
  "rbarRqDmxBF+g+aWH/+4wwXS6VNrwgii6B9XP9e+/MUNctkf2Om3FCRrYFeEgJy2JbGzcDba4dRfsKsvisZZ+sq3XHXRhClV9W53",
  "x6FdzZ9e84VlGw5snh/XP9QmVrgN3Bdxu0rHo5+1k4+lNfRB7pPGmCYtDjzt4y7AOWihj0ZxPh7ER20J+hZbCZsBTIAwktY6AX7i",
  "G/psA47HsUBpDEvsuJKU5pmfFp1jtlxApHGrCYTRr5//y61zxsyuqmPpv7esW/iHK+69y7YDW49tx7OLtmyHFHQycaR2wKtu9LYj",
  "iP1g0X2RM37Y8O53njN3yfvPa15cS38qygVS/4CPKfFxJT62VFNVUXPiCLhAOn1qRRjhnqLvbd68cPm69W0P7dzBX7sOpHQT2pq8",
  "cVK2kzFPxbziIafw4IMTtCXxQpH5qQ/MPrTpSGg3Nc0aPbbrzlf9dMv44SOr6h1Oz5EDk//9hWVLnuh++ib8GRGsa9zGuK0nsKEd",
  "artydlw/bccrRsGGPZbf/wPojz569DNkPuqCrzQCZgut8HyhgXFaQTCEDmfwyhAQX9TaB5hDO5eIMZ7u6IOjI5+X2uyb0DGBBCvq",
  "KJhy/9CWeDrPYuexZo2evfJ/XvArrWOGja6qY2hTz97mW+7/2grchM11RrFthODhdqdn3IQQtw12tGDDc8oYyRc1LOIbxox8/PUz",
  "Zyx/48wZy/A7N7VwNckF0ulR7cII1KQ4Ai6QTp1qFkb42i+uEOF+ogd3bG99dnfx+cVJthRLsjjN4pTMkzFTFYgJXUFbCuaF/xy3",
  "1Jbm2MdtuDqCWW+dc97SP7j8NVX5xYBvb7qn/Xubv3+b7QvbPqSf1Na+taMNbfXL7blNgqY2fGT/hA6WGP2yOXA0/5QKOVdq+KCO",
  "/Rz626ONJk8mYVBYAh0E9KWIjUszH4uTREwxgXNu8LM2loWpocZHdhIH45k/7bQVhVVT09VTrln6nrPfXZXHzq0PfbNj5a7NC2Rb",
  "8ArS7bECzMb9iG0tXjlKYzByv1ofLbFLS+cEH2uT5HXtlKn3Xn/WtA7cl4QrStV6f5ILpFOjFoQRqFlxBFwgnTzVKoxe8e3v7dpz",
  "5Gg4yfBUa9gp1LBEShtHzd9OyebPJA/ymLTx20LJjlqKJn0bY4zk8/uXv/qWt8y5qCqF5Zq9a1uXdP3bskNHevRr2Lpdug1sF7dV",
  "fArjagtt7CP0kl1LcJDrAsEW9zVKiQ/t9LHlJhvn4MH69twYiJeSKMhHE7lYMaQfJmEe2oxTsqTQkRuLxcAx8Y19tVk7swHr2/LT",
  "OArHRw8b0/22We9YFMRRVR4zS5//SfvS5x+9Ld1fpUW2hTaQbFYoouKYFoPiKfW5z5IfHk1gEfjanjU/6zU1XTxx/Mq7XvPqqvu9",
  "JBdIJ0etCCOQH501B27iws1c/gvafaNahRGuFuH3UChu7JTIU2Q8rSLx5sk3FF7Z4ZxCCX4UPyDZ6U9hVPDXAhAvzilZHso/PPvA",
  "4uf2bK/KH7W7YPx5HX946f9qftnEy5bTkvafILlKtysUmrLts+3F/tH9ZyKIPngedE7pvtE+KB/jHBmLNR5K/GRE54dibamlFP1t",
  "2+BTTO3qK/F1rsTJfUI/DKR2PkZ/6+cfGZotJ9qzeIgxa9SslR++4NaWahVGP9zaufCzz/9E/v5g2TZJgXTER7Vpm+11Jbaw3eKo",
  "46V+6TiCHZiPvv5kHHVqE/NjQX/jvv3NHKsu/Gv+faeWhBGoaXEEXCD1jWr+KA2XzZe84vob544Z3WUnRJ5cebKMtZwo9cQsLSZF",
  "1tmJVv0ohtifMGx49/+48LLb/7+rX/FO2nDi1znohxr37ABJDGZXXylhnXoOH5x024pvL8PXnsW5ysD9LDc3/9LCd8x++0dCu9sS",
  "NhI89lVM9NqGKBC4Q6WKBb54HsRf+zYv1JLEwkAuChifcD7tqRTtjFEsMlcKfXI7KPdBQ/3QNluANvYZR+1S0NcxsVYCXhmZfzE2",
  "BoOnBrpx+htv/42LPtIyZeSUqrzReM2ebS1/8+T3w/kAW4f9EF4PKPq6GBpeC3yesUk8/k0YYQz9CcOGdv/NVTe88xeaL7xD/MUv",
  "2ycSO+0b7hoeh9ZP/vRN4FhivOumTL13yStfURV/zqcSLpBOTK0JI1DTH6vl+EdsvVMrN1+DT6xe3f7Ztc8vwmVqnBh5Ck0nVmBt",
  "O6EiSUkdx7OxUP/03HlLgzBqnz1mXOfGnn3N7/zB19baOE7A8LZ3yJiRBAFKaGfxrcyfMuvev7nmZ6r2hA12HtrZ/JX1/7Gkc9+a",
  "BSZgLOEkUaDbZom+1E9Gkx19JslkA1abcIJfYb/BgG6F5Uotj4D9HIxhbaxd6mEf9+gCOC42wDr/CEi+5h+6OPVxXvpoTvo6V/rR",
  "Dv9iO48NO2LMGD135cI572ubNXpu1SaBfYcPTv7dh5d1rNm3Y/6RY8Nk3bE13MfcDkoYvHcuvQ/LfIY2jRs2ovt7b3yXvEnAj6X+",
  "zaqVix/dsU3vXTJfEtuy39BHsffm6ME/tzU14a8ifOiii9pvmnt2TZy7/CO2ytSiMAJ1I46AC6RyakkY5Sxf/2Lb8nXr2h6Wb6jZ",
  "qbXC6VaTLU+wdorlifUdc89d8o6585ZAFIkx8Onnnmj/lzVPyI3L6RTO03IhmUuhMEo+aQwC4Z3nXHHH/7z4NYtkoIp5dNfDbd/a",
  "eNfiQ8cOFH4TSUrcf7DjqoHZaLc2x8vttu9Lx0BxHp+h6C81xVRuzzEf2NOMHFtC8IhJN9V2aos2SfCAtdhDQ3zFP9nzeKX2Uhvi",
  "jWga3X39tBsXL5j+U1X1e1iV+NPHvr7sga1rb5LtCMV+8NH6ECgmkMzOfRaKbb+WP7r8hlvePve8eH7Bm49/73pu0dfWdbXtPfLS",
  "JBxRwGKgFfe/3HPEPuD+HNrUOnPm8oVBEL1+5qyq+QvtfcUFUpFaFUagrsQRcIGUqFVhlIPn86Ed21sf3rGt9Znu7pb1B/Y3b+rp",
  "mSen05BYcSl/7LCR3ZdOmrQiCKLOSyZMWnHt1OkdF0+cVPHF+M4f/Ffn5gN7Zb6d4nFKTsndkrX2g32YXVUKk6I9LBcC6SOXvfGW",
  "N86+rOr38YEjPZO/vXnZ4se6H7o537a4H3T7QdoXeTsU3X7ur2xfwLHQTmPS1uXQh+TLA7Bbz3zEEuPpuDzkM0Hqp+SNTmbXQOjD",
  "J80JdWjInDzxi49eNQkFwCbX06IfjEOaLhx/5fI3zfzZRZNGTK363+r559X3Ll6+buWtto18BamAiX3dvtAXu/RFNmfbTttVk2fc",
  "+4/Xv6HiFVRcTXp4+7bWR3ZsbcUfs31kx3b5KQ7MlTqIo4smTFw5YeTwXddNmd5xSXjNXjt1Wkc1/iDgyeACidSyMAJ1J46AC6T6",
  "EEb9zQ+2vLjwD1b84K7s9MzTfEjUSAkA6Q+PTN5IG3afBVMGYGrgVSWM//lV77rxiilnd8hglbPpwPqW7266a/ELPc8tMNFi+yBu",
  "n7Zp53j8mI07rmzcbOFBxwDGs7bUYTxfljxyHj9y0XbA/An81duaMXkTiVpI6GiEflieJXWOhRISM+dhjvmzHZcjNvimufbVfNim",
  "j5y78g0z373o3LEX1cRz//1NT7Z9/Knv3sltCUdu3C7ddhSxqRAq2Cr3Mfs/X7vwvPzqrOMCqdaFEahLcQQaWSC5MKrMhx+8u2Pl",
  "rk2Fj+kAknX2fhmvipK+pBK21ZYLiHHDR3b/xdXvbj1v/PSaORF07X+u9XubvrJ466EX069rB3u83yp0zMb9QR8YaM990n6UWmzc",
  "u4yttjgOaBcvidMbEiX84xW9NFsJiVoqKdrObETXUg3SlgavBMl4MNCeYtC9OAb7+BFTu1499afbXz7phpp5jX1/0xNtf7/qW3fi",
  "I7S4LXGb8qM9PNOy7alwH5TYYr+p6S2zL1j6x1e80v8weAmNKpDqQRiBuhVHoBEFkgujyvCq0b136ft+nN5x9IvoQY+n+pAi1CbD",
  "YgtFbTaOEabVNAcC6c+uem8QSDNq6oTwePeP2+7b/vX2vYe3p48aw/agBuyjxnbm+wSjaKc5gONopDHpxvFkMx/Ctj2CNJYoHZG+",
  "PNCGZwUgmWOZKanDqGPatzFYKApsLNhimzXmThg+teuGae9ov3ziK2vq9dW5d0vLHz/6+Y79hw9NOtqE+4v4G0M8qvHnQdAfFo9o",
  "KWEcyLZHO66cJXEl47JPhzR95pVvr7o/r1MNNJpAqhdhBOpaHIFGEkgujHrnXT+4q3PzgX3z0tfQ09Ug9FDzz29oGpDEzRF8k41f",
  "UTd/2CAW2Aeom8dPX/nRq97XOm74qJq7Z2Ld/tWtP9r+1fb1B1bLfSHYHhM0SJvBQJvY2ZbUyRypfZtX2sc8oHXsG6X9hMUxSiJF",
  "xEseZInSQc3kTX+LZAkdfQokwGeXV0TUX+ONHzZNRNHLJr6q5l5bnXs3t/zJin8LwuilSbJfwjbxw2KIwSSOMEbBhB5r/khj2h+2",
  "b22/SAyJ09Q0f/Kse//h+jdV9bc3B4tGEUj1JIxA3Ysj0AgCyYVR73xmzWPtodwmp/0gaICe5ikAwv94T0045ZswKpRoS4Ion2OC",
  "4LzxZ61sb/nFIJCq6+9n9ZWtB19seWTX3Yue3vMjuXEbUBiigFCruJFx3W7zLRVGUqu/pdiiOEptiwfBYu1STOwYtiRD+pngQZ0L",
  "JKtx2ov9giCCjf3zxrUsnz/pTYvPHnNJTdxTVAqE0e0r/rVj3+HDQRhRFNnHYUnYpH2Cq0rcF5ktCqZULAZgnNAPtj9vaX3na2ec",
  "U3PfMBsI6l0g1ZswAg0hjkA9CyQXRr2zes/Olg/e/7VH0UaSxntlnMzld42yJI8i6SAKnqyIn6YBafNqE993QxhxnP5NTc0Tpq+8",
  "bf77W8fWqEACB4/un7xq94/aHt31vUV7j2zLPnLL9lfW5hUkbr/V2C8gt3EfS0Pm5aSY5UTP0LBIRr4UIH1J4IB1LgLy8bhWmvBx",
  "leiSCa9ZcunEVy+ZOPysmr3JuGvvppY/XblUhBG20u4rygUSt12PXBVBcpSXjItdx60v+zM8v9yvQ8KraZj87tF/vu5dzdX2x5mr",
  "hXoVSPUojEDDiCNQjwLJhVHv4Fesf/Ohb3es2btzvp7ig1XvL+pFBAH2MR7aYqOoog8FETzSx3A2Rj+Aj9j+z/y2mhZIxraD61qe",
  "3vPDtjV7H1m472jpvUmgpB0e833JGg86pjZD+pysFcbRKvoVZoaGLdFI3hpFknzyYyKnn9h0fPjQMd3njb12WfPYq5edN+7qmr/y",
  "8cLejS3/Nwij/YcPykdpKCZ6pIYtiB2M8GjmGPZbGuc8wrbEya4kAanVFwUfr91x3Vv847VeqDeBVK/CCDSUOAL1JJBcGB2fP1jx",
  "/WU/3PriTThtm7gBTORWgj1L5OijZfbkF4r0VQhJ31JJURzZ2LnjZq784/kfrAuBZGw79ELLM3vua+vc98jCvUcglLD9Adk3ug/j",
  "/gTl4znSp6NWxfFKaMToGvuKLT19dJYim0AaO3x615zRl3bMG3tNEEXX1M1HQRBGf/7YZ4IwOiA/wGhXjHBkYl+YuMFeELuMZzYR",
  "ULzpGphoQp8FPtm41IiTfH72nJfd8VuXXl/1P446WNSLQKpnYQQaThyBehBILoyOz989/eDiL69bdSvapR+h4YhnO6QHFTiAp3bY",
  "8j5v1EbL+pI+CjbOicIIRa9MzRs3Y+Ufzv+VuhJIxp7D25q79j+ycMOBVa2bDjzd+tLRfZNs3wHuCzRYoy9d1DCgKw75GMmGyqAn",
  "0FnhQZcUsWhM2k1NI4eO7Z45+mUds0dd1jFr9GUd00bOq7sT+gv7Nrb8xWP/3LH/JVwxsm+bUfhgP5ReFao0hn2W/qQIb9Smj/qG",
  "QtHF/U2b9sPzzFjDmn7/8lff8tY5F/r5qRdqXSDVuzACDSmOQC0LJBdGx+ebG55r+8sn77uTJ/f8hmIKFhDrgjiiyOHpXm/cVpEj",
  "7VDLmNhQ1KY+sYQY6W+1NTWdNXpC162Xf2DhueNm1+2JBOw41NWyPRTUO17qatl8YNUCE0bA9g8MsGHvcMz2r8F+bsmxUSMtIRAG",
  "0Z8yct7KKSPmrZg6snnFrFEv65hah2IoZ92+DS0fe+xTHT2H8Sc7wl4OYgZwj4ejWQQRbSZu0Oe4FrXFI1v2ZeYj4xzLhZb4StHn",
  "Itgw/nuXv8YF0nGoVYHUCMIINKw4ArUokFwYHZ9vBWH0MRVGcrqOwkhO24FQZzbAK0s6lpfop+In9EMVxBH+Ajn6KqDER0uw4c+N",
  "oGd91GOHj+r+/Sv/R+s54+bU9QmllL2HtzajbD74VOuho/sn7zy0tgX2LYeCcAr7BfB5MdSGHMtmBThj8ohzV44cMn7XlFHNK0YO",
  "GbcrCKIV44ZP75w6ormh9vGPNj/U9oW1yxaLMMpET96Wkl39sb7JesCPy+iD50GEUhREOlf7scRxzEBtY4yHK0hvmXORn696odYE",
  "UqMII9DQ4gjUkkByYXR88FHaV9Y9dStPzRQxPM2nUzbECk7zBZvYU5un+aJN0oiIIf2NI7w3VuEDREAF/5RuivMxPmbEyO5fvuh9",
  "bS3TXu5fd87Y+VJnC4QTn6njM3PU5TX5tfozxf2bH2xbsvoLd/KoDkUFEZCjriCQIHasHYoKG7xG9IgWwQSbzUfp7Ycf8WzZ1/9l",
  "KBjMj76hDmO/e/lrXSAdh1oRSI0kjEDDiyNQCwLJhVHv4Ftpf/HEfUt+tLXrJvRxaubvGaVTNR5NGLGf/FDbPClR1JQKHfThF+pc",
  "CGUx0g9GZstQH37U1tR088Xvu+WVM67359I5Lb609suL79lw762Hjw3HEWZHmooXHP04QiF4rA+fotixYt84w1fy4Y8exxiz8n1I",
  "fDVgTrRrHBaINP4a97vOufyO37j0FX6Tdi9Uu0BqNGEEXBwp1SyQXBj1znN7drT8xZP3LXl+z3Z+XT8IE1AubJJYKbWjcE6y4aRu",
  "H4+lH3tECaIr5AS0kzjiGD+eMwHGq0xJSKVf2Yb9hhnXLv3ARb/kf4/KOWl6DvdM/txzS5c8tuOJmyBG7Ntl6beI0n1FqPXIVuGi",
  "R23ZFSJcVWLNPnwwqu1QED/v0wc1RVCcK7Y8NueeP2Hayj+b/4aFs8aM9z9SW4FqFUiNKIyAi6OMahRILox6Z8maFe1Ln3/0NrTl",
  "FJwJG56Sy23iK2IlCR4ZCzZEQTqBrfyKkokcs8NmH90xDmNYiqA/7Jxj89UnzDt73NyVv3X5R1rHDB/jP5rn9In1+9a1/Ntz/7rk",
  "xX3rwzlKj8xj+nfRgiiBzeS5CRcehda3UhQysYR+nB/H2QfJxsJ1COMV4kT/WIY2jRk6svuDF17V/q5zL18sDk6BahNIjSqMgIuj",
  "EqpJILkwqsyKnZta//6ZHy9eu2f7/HAEBwsv91OY4MoMMXFiBeP4Cr5Bu4kYkHztfqXC6V3ETfrYDHOBjVmfqSSkmCCwANtp/Rif",
  "9Ziho7t/84qPtM4dd07DnXyck+PxHSsW/tvqJUsOHMFX9XlkytGlV4FiCX0KnFAXRAtFDLDx/OoQbNIONhmzeTFGJVt6lRSvLIHk",
  "h9jwtPWeP2nWvR++9JWLLpww1Y/7EqpFIDWyMAIujipQDQLJhVE5EEV3Pvdo+2O7Ni4w4WPgxAvhYmdgjPM0nJUoajjPbPDjad+E",
  "kralxngQX0HM4GO2Ygz1UxtiABmXj9eSOIJPcRkcRxu8s/k9H3nd7Df6u2mnIv/V+fnF9278/q080sLRI0KE4Mgq/UjM7isSEaQC",
  "JfniyMuETCZ04hGcxcMrwe5Jwph8VzP00QZpLuclIZRs1sZjWnZT05tnX7S07fyr2/2jtiKDLZAaXRgBF0e9MJgCyYVREXw9/5vr",
  "n2uDKEI/FygoOIJNaLCfriShzj8iE7/QFp+SOJI6xJfCBZh4MVs+p9i3ZVBI2XJkri6/OCf4ZHbw8qnzl7/vgg+2jRk+1j9mc4Sd",
  "B7c1L3n675Zt7HlxfvkVoqwt/UriiCKG46j1yCyLRbHFI5J/WoQ3YdMP5DE4D0bUxSLLC4N4FVisOKZ2rhNjIsarpp+7/C1zLl7y",
  "mhnn+jc5lcESSC6MiIuj4zAYAsmFUZN8++zRHZtb79vatfAHm19YiI8RYJfTq4gVHrM83bLNj7DkVKs12yZMAG0QJRRUNj+WTPhI",
  "Wsn6uZBhygl1HE99YMIIywZowybtYLPUku5X4rLA1FFTun7ugl9pO3/iZf6V9QbnqR2PLPyP5/55yYGjPZN403UgPNgN2FIqCib4",
  "4BtswT0TM0lc5eInjcNXFyE2OVJV/NAuryixFb6hlvnFomKLsXSelNDP1pl2GFnPGDWh67VBILVMnd3hQmngBZILo4SLoxMwUAIJ",
  "B+XvX375okYSRhBA2pSPzDYe2NP83J6dLWv27JBvnoFc9MDCU6qdZokJF/ppUbGR+9p9RNZnDV/Oxynb7IWrPbIOFivZc/FkAofC",
  "iG3YOY+CjH3WWNbQIYelTnF0W0P/1bPefMdPz3u/f/W5ATlwZP/kLz33ySWrdj16kxxtKiZAfvUIR1YSOFpEZCSf3voAfRNAqO0I",
  "lzGxhaLxicZAkTgoGjv2WQBqfvwHG2CdtgeFH7NZn+koxcAfsr1gwtQVs8dO6LxwwpQVEFHgqqkzG+bNw0AJpEsmTFgZ3py3uTAi",
  "Lo76yF+uWrX4c52d8re6+ps5Y8Z03XH11Qsb6aD8zJrH2u9cs/I2OdUFMSCVnBJZCASEnE7j6dJG0DfRwnHaom8UHMmWbqSmDUhf",
  "7XLPEmyZn6SIQj+U2JfUVebP5XAMpKtOSAOl8XqLf7Rp9phzV77rwl9rmz22vv/0hZNYtfOhhV957lNLDhzdr39Rn8KBIsM+qgr2",
  "ghgJNumbD8b1yo+2JYb64pE2xsOroCi68OqwmNlVoszHlkFf2vI5eEx2xNcrXwqWK6/n4G/rCViHOeLMuSDa9fH35U+TXNAwbyQ3",
  "9PQ0/9Yjjyw7U2/Sb5w5c/mfXXFF24QRI/wjfWVYe3u7Np3j8Zrp07913bRp9z60Y8eNew4fnqzm0+aXmpvv+OuWlvfNHTu2oW5I",
  "/ObG1W3P793RgnOenQJZQyyENgRCqNPpmKdW+MFGwWHjJTEysQFgH5ZdCUIR0RUG7AqRjOsyZRy3nQYb/GR5Mg/+qLNY2rf1zIUR",
  "6tLlMr4tw/r5uF2lamraf3jXrIe3fPfXDhzZN+WcCRc9MHzoyAMy6NQd4Tme/KU1i79w7/ov3Xa46aXRdpRYwXEGoiUcODhi8E/s",
  "ctxBREhPxnD8ilVc6MnCY58zNAIORCW2tJH305zQwjJDlxYFfemYVZcbfIdiDMvWERmDTewJtGV7xajrJy3OBTNHj+t6xVlzv6Xd",
  "ugei5b3nnvup0BzydHf3VYeOHQvHyOmDTyz+5Iorfv0jl1zy+6OGDfPzS4ZfOToFlq9f3/aJ1avbg5qfp6aT5qa5c5d+6KKL2ueM",
  "GdOQ39LAfUW3PvytDnyEhj5PfHay1TYGpGaBIY1x3PqACYJ9CA+0UOPKFD/uCuPqg2LjFGTFuewXRVC+LrkdNcQUfXAyT+LIxJKt",
  "R2yLp82nPz72S2MqknR8yqizuhae/+G25gn+5zPqjZXb7mn7ZudnFh88ekCvFgEeQXZFSI4QbdMn1HLVhW084iO2OM+KXsmRo06v",
  "9KSjmjFAjKv+qdDH+ozDOb0tywowW8FXbFgeX1Eyls3Fo9l5RQvAiscm+THJf7nhZ+Rv9DUiuNXjs52diz67du2iU/2oDZ9W4BaO",
  "9zc3L/arRZVxcXQa4LNgCKWHtm9vPdHlTij06846q+MNM2cue/2MGcv8gGxq2tSzt/mX71++okd/t0VOpyIGeGosiJFgNx+kClgt",
  "NVCUYIy+AEIDFvRFuMAusXM/82Wc7FQtNvTTx2B2RYdzaWNJN1YzHm1II4ibixyUTBzpcs3f2rJdWXwUWZfgc8nk65b/1Lm/vGjS",
  "qBn+1ecaZ/P+tS3f6fr04q69qxbIsywCwY56HCVms0JhYm05YkIfxyyPtjQO0hw7klUcldynBDgvxUQ7O9pjXBTEwazcVupjRWKI",
  "HWRj6ksb1w82I83PPoIL5fzxU1cuvvbtreOHj/SEHrD8c/emTQtPJJQgiK6bOrXj9chBoajZ6QUXR/3IQzt2xBuM8RmxXRWaG+pG",
  "vUJ0IiCQ/njld5at3YsrSDwF8nRpp80kXtCDB07hPFWGvooIaYfa2vixR/rDBrGRj7OWEuaPGz6ie8HMliXfXn//rSleUXwlUcO+",
  "ppHCuPXhQ3GEsSSq4pzMJnbZvmK8wngYM9FoMV475323XzfrZxaPHjbOk0SNgY/Q7n7hnxev3HbPzfqMSwH5fT0odq8R+zomwoJH",
  "go0VBI+KDJtj9xPRpkeQxoh2vULD+4sgoDgORg8f13311IuX/ffmx+P6AmmXrC9tHE/fsKNdmmV+aAO+wsD/3969ANdR3Xkev37q",
  "YSTL2JItW7aureC3YxswccLDYgabZIBBsEASMgGZTHZDmB1EdvLYVM1EJDupSjKZ2FuVIbWpTeydzWxNSDZmCVNbUNnI2U1CIBNb",
  "BJsAcSyBDdjGINn4IYOt7f855999rnRl63F1H93fT1Xrdp/u233tPt3n14/b10wbFOp0Mk68e0b9zi+u3thCMMpOzij97vhxc0ZN",
  "+uVVD8KXVlXt5oB8ZAhHKDi5xPbN53+55YlXX7xbd4nCvAb7RQ0E0skYDTD+dGG/F1SEBithX13z4OZxzezV229LX9NeW17T9Z86",
  "v9vxQu/+DRmfwb3fNgHRWSD9TNGZrqjTp3CbzxGO17Bk+6XMTBPM3//36fRCL9XpOOFPVzaxsnfjgj9vWzXrOp6JVQL6glD09KEd",
  "bb9+7X+1nT53wlxCM7XEC0CmloRhwq3tIQKIP6zziYYl4GitlXn6IWvgtH6Z91nMMiamrqpbu/3fLr219cjpnvQPuzraf3bomWA7",
  "jeaV+fmElNlhG3hsuR+GdIvy/63CHycDdp4TUrcuWLH1k4vfx7c3kTeEIxSNnx/pannodz/fcrjvLXsvlwkGLiSEw7a+2l2mNxyM",
  "M6+mLDNsWFGgmTZlSm/z7NXbPtDwni0SimTs/+z+afuPun/6hTD0BOx7dVcdlLt52Wmi4XBZ0gVl5knawfjgT1hupwuaimC8fj4z",
  "b2/YzDccFnZ+Og/t9P/FDp9LVU+p7b563kfaV87aSEgqUs8efaL1/x747+3H3n49qNtmLZq1F/a78GKCjJSFQUKnDcpdkLA1MnqP",
  "lplaZIKKmz4ctjVK5ug/SVsDkixHa6CdpxyE6Ptl3MTUx5fcuvnq2WtN/fJDUuZ8hMzHdeHn1U7mL1PIGSoNTXb5skyZjy2zn18s",
  "nDar894l72tbPWMu99ohrwhHKDqPv/p86z/ue6r9SN/xRt19mibACwpmOPirZUJ24/JXd/XBH/OqXeNFtZ03Nqzbsm7Wkh2Vk8vD",
  "U8zP9XQ1f/mZ7/w0nDYjkLh5BeQslN1tB2UZn8UuRy+PmaYi44xVdMZJ32PnYacJu4zlalnmNJnzcfN15dVTZ3VfNe+j7StnEpKK",
  "xZ6jj7f+4uA/BqHocKOpGS4w2LUWrlHzOjggaVCR8Vom/dmGXZkJM9Fw5hOs7VZj32ODiH4m+x67fDvs5u/KyidV9H7+3R9rXnBR",
  "ffhYiZPvnK7Z+Vpn62MHf9X2+unjjdKUyHsG/tvsjeI6Tuav87bTSKn0++FoZc3cnZvmLtu2sX4pdRkFQThC0XrmzYPNvzyyv+UX",
  "h3/f8voZDUq6S3W73jAARUHBdC5ALKuZv/M9sy7ZcUUQiGrLpw+670t28J966utdp945Nd3MN0vokctk8iqlmWd33GswLFPaJiUa",
  "r01ANE+Zyr3PvEfPitlhO400RzrP6DOY+bn3SLnM2zYp9r1C3z99Sl33e4OQtGLmJhqWAug7+1bN73t+3vJLF4qitePWnAssQtek",
  "GZ8RZLxpgtAgtUamEfrgR2Gm88JGWAtcwDG1MOgPpzVd9Bns8nX6bOP1vRNT8yvrO7902V9k/ZZY11uH1ux87ZnWZ3u6m7vfOrza",
  "vs/Nw81LROVyFktDk5iQapxW27lqRkPHxvrl2xZVzeLZXigowhFKwuHTx9J/OH5kzf63jqw5fLonffhUb9qNcrv3IBwFB54rpjd2",
  "TJtS1rPworrdK2oWXPBU/JY9/7TjN0efu9nsvk1AsU2EmeeAszaypfghxnY2yEyS5ZspdBqvqQnf48rcsJk2KIsClesGnlEKOjNt",
  "UC7ks4VNXfA+kTmtLa+eMqd7/VwJSdcTkvLkyVe3t+86/IO2vrPuIY4mmNi1omtJzpDI+rGhwa5NHSf0MlXYZZnOnmWRNR3UnrDf",
  "vV+mDd9ja5gGFNtFw/rZTLlbrtQ+U8vC9+i8J6Q2zr1y651NN5z33p8TwQGHhKW9PS81v/VOX83+tw7bQBVUX/N5zbxSqbqK6V11",
  "wQGLbKsSiqZNLuOGYRQNwhES61+PPtfyn/d870d29x9sDCagZAaYjM4EkcFl8ho95yhsvqR5Cefpl0uZjBPyEyI6L2HmZcKRsOX2",
  "cp6MyyzXZQv76spNgX0tm1Tee+/qH+fsoaUY2rEzr6W/++yH9+uadmvChAxdQzpOyKt/Kcl/tQFJpnHBJxi2a19qweAyszyzHBuO",
  "bCCS6eTnOdw32TICkgxHoSoqk/lH33yTvxqatPvsqo9fu7RmIfcAIdbs1gEkjFxO+/bzP9xmAoZ2ZtcvgUWaHB12nRmf0RR5ZdH0",
  "trmyw9LsZDY9Qblbjpb7zDTBeMu9xwUjO6yvOp2d1p+fmcZbRm3FJVyeyJPqqXO6ZpUv6pR+uy7c+nHrStefrjeh96nptEL69P1h",
  "uVmnrteVSd3w65vWHemXOOP/lqBf96Lxfmi3ndB52i8WBOXeZ5Tue/t+vMVMCMQY4QiJ9KPun7SfPmvvM7KdbQCiBzraxsA0VV6j",
  "EjYSXoNhGrhwGilzDY4rk6dbX9dw84Nyec0eg7sGLFiWaaS0C8YLOx/thO2PXgez5dp8WmWTKnpvavpSixtEHmxa+B9bXa/hrxFd",
  "p7KufX5oyaw70Xuydb73zbl+a/nEyl43GHDjw3m70OOGbV2ywz5zCdiELlseLSf6lxw4+erqxw/+gq/VI9YIR0ic10+/mX7ilV/c",
  "r42MdNIYDG7IbPiRThsbCUJZzyyFnZ1GbhQXG4NQ9Nm1X09f13Bre3UQkmQuJoBlNEraL5/DW6abRj+XKZNXU26XFU7r+qOzRkFD",
  "3fi51rJJF3EfRx7VVrxr94aGTz4g/XY9uPUk68xb57rewmnMepMzOVG5LfOHpV7pNFJPZLg/NadiQecNjR9t+8yl30hfVb9xq6mj",
  "Xj3STsjroDqcsRxX7sbLsmyokmHt+lM7Xnq8Xc6+mpkCMUQ4QuJ8+/mHt0U7etfJzt+cNdJh12h4DUfUoGQ2PgMbNFFfMa/zgVUP",
  "rr2u4Rbzy86/OfKz1uN9RxrlfULnI++1BTJsy5UNRd783eexwzoPNyzlbtliff1dDzbVXMVPBBTAmrrbtiyfuWm79Ifrx3TBsFnP",
  "0kX1J1yXwTitV+F6D6ePOg3y+r5Dp7pX7z+2t7l8UmWPhKQ/X/b5a2vKZ3bLvEx98+YRfjtSOrM8OXsp9T1L6Hfvk89hp9Fx51J9",
  "75ya/sTB/8fZI8QW4QiJ8rvePzS/cKxrQ9S4BF2WBsh2soFkKw86aVhMoJJhZRuSq+dct/WB1V9aUz9tQXi/z08OPtwehi43D6Hz",
  "ssOZZaZxdJ1p5HSce9Xl6fJ1WmmY19ffbUIZCmNj4+daZ5UvHHD/kV2/GmJtmdBXS6eP3jNg/IAQI/Xw/wT1y41OLape1nH/qr9d",
  "s2LG2kdkvLl3yIQfLxh5nczfhB9TP92r6YLxXt0MA5LrHn3piS/IWVizUCBmCEdIlCcO/rzNbxT8o2rp7D0X0kBJFzUS/lkjf3p/",
  "mvJJZb13NH1s803pOzOOqPe++euWY33yZORM5v3B8my/Gx5UZjsZI+OE/2ou37l/g5BgtKnxsxn3vaAwbluytVkDkgrXXUa9E64/",
  "LJdpXRf8iabV9+tZR1v20vG9G3r6joRBRc4i/dmSB1pubLzTXOKz4SeYdsC8ZHl2nFee8dnssD6OQs40SdiyQelc6heHfk1dQyzx",
  "VX4khhzlfvbpr+yXnbzUetsw6NG0cA1BsOMX2jDYfte4aBeW2+HyiVN7P7nyc81zvbNF6of7vrVt9+s775b3RPOQxsX2C3k1yw2n",
  "ieatnytj2HQyUfT+2vKmztuW/H1zKd1ndOzMkfSB43uapTt25lDQ/9wGNypUW5HurC6r7WqoWtHRcNGKjtrKdMl8A08eCPmD5+/v",
  "eP30/tUybNeaXYsDn16ta1zYr9175y3dtGZcxnTRNO+ZfcPWDzTePehS1543/rXl4d9/e9upc6fds5ei9wi5+GZezVf7bbmdzuv3",
  "hmUaM33wPnlUxFfXfT5dObmCe9sQK4QjJMZ/feHhbcGR7t2yi5f9u7zaIOR2/xnhZfCwmS5L2bzKeZ2tS/+yZUbZrEFP4BZffvpj",
  "Paf7T2R+M87Mx36GqLkLOm/+QsfLmSsd1jLTRAXTi3dNf98jm9KfKZkbsPce7WjddeixtiOnukxoGAn5Lbm1c27Ysnxm87aySdOK",
  "/t/rByS31nTtDQocdu0G3cBgEnQyhZRnnOfxpptdme68d+XXsj7B+pUTL6351p4vd5w+1+c9nFKWp3cw2WXb5yvZ+Ump/1tspnPD",
  "MrUtn5i6Y+GfPrBx3lV8vR+xwmU1JMLJd07V/Obob1tM+Ag6CUXm0oDs8l2Z9EfssC3TMJLZSZkEo0+s+FzzUMFIbpS1wSg68xQZ",
  "MF/3GXQaeY+M94ORfU+mFTM3br+p6YstpRCM9vU81fKdZz7Z9XjXN787mmAkjr19pHHny9u+8Z3f3tu16/BjRX9TsKwXe4ltUWe0",
  "bvU1jDlmOKwPXl3IHG/fo+x0tuzQye7Vp8+eyPoNMjmj+YkVn28un1jWq/O3l8qieqmdjTyuf+A05n1nTbndfs6lfnLwZ9yYjdgh",
  "HCERdh3d09L3Tt90N2h26irc8ftd0NpoOLHTBJ1pKKJGSoNRxeTKIUPJqye73ZG836RZ/vLsGSDt7DjzasoHkvcEgnESjErhHqO+",
  "oNF+dN9Xdzy672s/knDjisek7+yp6RKSvrf307vl8pwrLko2IG1pXjbz+u3hupVXU6eElPn9EVP3zLigG3AGUeuBfe+51GsnurKe",
  "ORJ+QIrOmPrzkuCj5d72EUwUjg/Kw+mD5cpl6TfOvNH48olXhlwuUIoIR0iEXW/saTHf2Al27nYHH1T+YFgDj9/ZhzPae5FkWvnh",
  "Wb18pQ3HxeU13RcKRiJqrGwDZt7vLVOZRs4TjbF02nC6YB7XN356cykEoyMnu9bIWZ59PU/f7IpySs5AfW/vf9gtZ6VcUVGSgCTr",
  "a03dv9lq179br65u2XUblUf1xAskwbjoywHyPvtqz/CkUl3H9zQHL0OSgHRvEJAqJpb3muWYZWd2Zrlu2Vomyxy4XDutfNZzqV8e",
  "eoobsxErhCPEnlxSe+bob82Py9oduoQi2dFLUBrw3JegPIO0IAEbqGzjUB40LK2L/7LlQsFIvHnmcFreE16qcI2OdMK8ugbKLSrg",
  "pjHlEX1f+eSK3tsv+fq1y0vgB2UlGP3ghb/pkLM8rmhcyPzlrJTcy+SKitaGhvvaNjZ+ZrMNGLaK2XXt1wExuA7Y90TlWidMeVDW",
  "9072y2o+ecTEXUvvb9H3mTopXdBv66mGIPsqw7rcqHOfW8YH7939+m95EjtihXCE2Nt99FnTEOgZI7vjj9hh11CE09l+Lddx8r7N",
  "y/59S7ZvpWWjjY2Zh2mA7PJ80WeJlqmNlZ1WO/nm1qLO2xd/o7mhanXR//DncIOR/MzJ8pnN229q+vQt96z6h4Vtlz08QTsZlvK1",
  "dX+yVW7Edm8ZktzLVAoBafnM92+7c9l/WVs2qbJXa0PWeiCdqwtaB3RKWxaR0ldP7h/W5S15FtLtTR/bnH05bt7BDP2zRf40mQHq",
  "XOrNt+XS2kEurSE2CEeIvRd69zVrwLAPwhMDdvhBJ0FGG6DMhiCabuP8P32wqXrpsIPJIXNZTd7v5umCku23yxL2Mw1mp7OWz9y4",
  "/fYlX2+urWgq+q+yDycYSSjalL5v871r/ltN8NraVHPFjuqptRk3tsuwlG+Yv7ntnnf/Q1qmv1BIKpWAJD81cs/K/5Gef9G7d7oi",
  "Q9d3tjph65ELJt5ZzqHqz/lcVnv1tstrrzT3QPn1TOtltBw7LuyCYVuH/eB0LvXMUc4eIT4IR4i9F3peaLY7ed3x6w7d9vvDNiAF",
  "tKXwLKq+ZOemhptH9OTp0+fkm2oB06BYtpEJhqXRMQ2PdkPpT107/xMPvD/96ZL4qv5wglFTzbpH7ln1UFq+ju+KhkWml5AkZ5Jc",
  "UValEpDMjdqL/775vfUffVAvr2p9zEYDiZ0uGHaXh7Ub6Q79psaPtF1cdnEQNqX2BfM0dVIDvGXqpltOeBna1V39rNI9f+zF897v",
  "BJQSwhFi7ejpN9JvnHmzUYKRXgqwl7ksv1wbh8GXEs6lKiZN7f1Q08dH3NjWlM3qNg2ONz9lG59oOGxo3PQyXD2lrvuuZQ+tvbTu",
  "1pJ4jsxwgtGG+a0P3NT0mZaxPKNIziTJWSQ3mFWpBCQhP/ci95HJ/WRaL6I6E9RHVy+VTON3yq9fw1E+ubLnrsX3t2Tcexd0mTdf",
  "2/naMCTbi92GTFiSuurq6x96Xxj0AE+gVBGOEGsHThxcY3fe3uUs19DYBkA6Ee3kMzs7ftP8W9qHepbR+dRMre2yDVjUaJn5Bsuy",
  "n0dov5ZbK2du3H7XiofW1FYW/2U0MZxgJIFmbd0NOQl6chYpTgFJ7iP72Mp/SjdUrfIus9k6kll/hK0zwq+38tzqkaqf1rj7yjmb",
  "tkb3EUn4GRyQtI7qci0pC6Zz9fbAiQPcd4RYIBwh1kw4CnbgeqQbNSQ2LA0uj8abSwlB+cLqS3ZeXb9pVA26bGC2ObFNmk8buXCZ",
  "roEpn1TZ+/70pza/P/1XJfPE6+EGo5FeRruQuAUkWd+362W2LGwdicKJrceR2ZWLRhWkr5t/a7v+kr/UxbDWhgcQcknN1lHpoiBl",
  "af09SDhCTBCOEGsvHnvR3G8k5BJauNOXYVcuA1GDYOlOX1zfcMuof+G+plzOHMnyvC5s4Ozn8FVNqe3+4OKvNq+cuanov6avChWM",
  "VNwCknjv3Lvab1/8tWvLJ03rlWFbPzPZ+iSvNsTLcPnk0V2qlB+qvW7erVnruSzDP6tkOrc87ex0/amjfUf5lX7EAuEIsXbynZM1",
  "ducdhREbSDJ37ELLo2n7U5fVXrl90Qi+nTaQvawWLUPZZQn7mURdxaLOzSseWlNXIpfRRKGDkYpjQJpftbrjjsV/1yz3ncmwf5bI",
  "1l1h65YGpDlj+FFe+fbawuol4SU9mb9ZzoRguWZhdpvQ+mxftcyGpxd7uSkb8UA4Qqy9cuLAanPvRHik6x0ByxmcYKc/6KjYjLM7",
  "/00NLaM+ayRmVy40jZXMyzRkskzHNm6iX6br/NCSrzSXwg+pqmIJRiqOAUnuN5P7zmZVLOyMworWIftq65H9O72sbsT3xfk2Ntza",
  "LttIeLlZlhd0eg+SH5DC+/bctmU/T+ZlPqBUEY4Qa/5NpRndkOWuC3by8gyY0dyE7ZNwJPMV9icetBGxnTRpdZWLgmD01SAYlcb9",
  "RaLYgpGKY0CSevGhJX/XLAEpDCdhQBJalyRkj+6eI7WwelnH3Mr5wXKszHuQbDjT5Q0k4/Yf4xtriAfCEWLrxV77fCNtOMLOBCN3",
  "FO6VDfzKvVxmMDMag5rgSH7qRPl6tjYu2sBYdZULOz/MGaOcinNAsvcguboUhm1brxZUrch4mORoXVn//i16I7a/7YTfYAuWaw86",
  "bHAy41y52Y6AGCAcIbb8ABTtvKOwlPnqHyWnUnMr5neO5V4j35zgaF6Xq8uS5ZRPrOy9pemvx/S8n3wr9mCk4hqQ7lj8NXNPj9ZT",
  "31jPGqlLa6/ZVhHUTXNpWSqrofVXthO73ZiQ5J1Zsv1APBCOEHMagKIGxe7Ao5BiQpM3jRwRXzn3+pw9dDFdvTJryLrlkr9umV42",
  "e0yX7fKpVIKRimNAkpv15WnpbtCwdbdfbujP2Y38l9ZdtU3CjmW3FaHbh30NlusCkgQmf1sDSh3hCLFmd+C6U9edd9Rvz+gIf1wq",
  "tWLGZTtMcQ4sqF41KBxdPvvmrQuq3p2TM1P5UGrBSMUxIF1Wd8uW+eZBkVH9lbq7oGpwPRutS2s3BOvR20a8AwifHmjodmMvxQGl",
  "j3CE+JJQ5Hbq/tFu2JmGJRp2bwmC0dpH5GcVTEEONFbZM0e2IUmlyiZW9l419yNj+hZcPpVqMFJxDEgfSP9Vq9YnqcfyfKxcnoWs",
  "r2zcPcP85ppsG1p33eVpb5sx25VsY+F2NjhAAaWIcIQY08AT7bgzd+Z6OcAy44Py5Rfn7qyRaqxabo/0g27dnJu3lMp9RqUejFTc",
  "AlL11NldK2ZeZ35RXzRWr875WcilM67YYedv661829L0DwhCNjxJuWxbpggoeYQjxJrdicvRrgxk7tjtzt3eM2GDlO3k68xBT075",
  "l9Aun90Smx+RLYVgpOIWkOTymutNXTLjvTkP9MtnXL4jOlOkr67zziCZwBR2XFZDPBCOEFuVkyp77A474EKR6XU7cu03AckFJ/mW",
  "2oyy2pzfJH1JzfodC6pW7rxy7p0PlsJZo7gFIxWngCQ3Z6+YuXG71KvxuH9tYfXyYJ7RpTQbgoR91QMN/caablNAHEzo76dCI74+",
  "/ct7+vU31fydd7gzzwhNqdT75ly/9YbGj7aZgoSKazDySfiREOQGsyr1f2MufPe5Bzv2H3/OPNixv99uNXbrCSOSjArGyd8JqSkT",
  "K3u/eMW3akwhUMI4c4RYk6Nb82r+2t26f+o/s7zf3IjqihIpCcFIxOkM0nhKVy/vsFHIbitRLNJo5M4amQ2pP9VwUbK3H8QH4Qix",
  "Vl/R0GnDkN2hC93J2+Bkd/JWEI6mJXfnnpRgpAhIF1ZvfsjWbTtyltWdaY2CkXBlsj1NOGtKgFJHOEKsXVw+y/wqvp4t0p24/ZkD",
  "KRfyaruknjlKWjBSBKTzk1/597cRkXlQoeX2talK7lMCSh/hCLE2b9oC88Ov5kjXfNU42rH7O3Xp6qctCH9wM0mSGowUAWloNebL",
  "CXZ7EXabUZnl0o31h5qBYkE4QqzVVy4IzwTpjtyyO3P/d6LKJuXuwY+lIunBSBGQhjansrFTw094MGHOvvoHF1aSL0sjXghHiLW5",
  "srP2duTR145VdCQ819xfkRwEo0wEpOzKw4OGaLvRsGS3K2HHJf0LDYgPwhFiTU7z15TN7JYdeeaPY0Y7d9MF/bn8yZBiRzDKjoA0",
  "WPlkeS6XbCMaijKfa6QBKV29ZKfpAWKAcITYe1fVUvd1ZH8Hb3foItzJm7/xRzA6PwJSJvnGmt1uBj/9WoOSPChyUfUKbsZGbBCO",
  "EHv6pF8NSEp/AsH0B6/25tN4IxgNDwEpk/l2Z5CQZDvRzpSbzvYvm3F5zn/CBCgUwhFib/nFl+/wzwpFl9LcsNu510yNdzgiGI0M",
  "AcnK2E7cJTRhtxvbVUys6JWv/ZsRQAwQjhB7ckPp7Ar7NX29P0J27NHOXehrPBGMRoeAJPRskd1uzO8Qmu0lKls6Yx1njRArhCMk",
  "wpX1H9jiByNlj4rtTj6uCEZjQ0BS0YGEvSQdbUtLLyYcIV4IR0iEZRfb+yF0Zx4d+RKMNsxvfYBgdH4EpMHMwUbQTS+r7V464wrC",
  "EWKFcIREKJ80rWfNzGu2Dw5F0XD38WebTVFMDCcYNdWse2Rt3Q1b3CDOQwLS+vrbH3SDWcU1INntxr4OPJhYO4tgjfghHCExLq3d",
  "YHbiuqO3wcgNu0tucTGcYFQ2qaJ3U/q+xJzpyIX1c+9or55S2+0Gs4pbQOp753iNvPrbje23r6tnXUs4QuwQjpAY6eoVHfanEIQG",
  "I/tn4NFwKRtOMBJr627cUjZJHvCHkdiwoLXN9Q4pTgHptdP712gw8l9tMGreXlNWx++pIXYIR0iU9XPkEpLbwcu3bqRzw71nDqdN",
  "TwkbbjASa2dzOW00mmqu2HGhs0ciLgFJGwndTuQneIQNR3/EWSPEEuEIibJmVvM2uYHUhiJhd/jy2nu6tMPRSIKR3GvEWaPRaxrm",
  "V9fjEJDMdmEuO0cHEtK/4KIVOxurVvJUbMQS4QiJc+28O9ozg5H15pnXSjYcjSQYCTn74XoxCiP5/yv1gNT79qFG2V4meNeepfea",
  "hg+32yEgfghHSBy5gbQxOOp1g+ZoWLpjZ15vdEUlZaTBSFTH/Gng462hamS/I1aqAenQyT+siQ4k7GVoOYu0atYfbeesEeKMcIRE",
  "2tBwhznqjS4TWIdO7l/jekvCaIKRqOWnHvKuFANS39kT7ptqkakTK3uvmctZI8Qb4QiJJEe976m7cav024Bkzx719JXOfUejDUaC",
  "+40Ko9QC0kvHf9scnjUK/so28p45N2+ZzjfUEHOEIyTWNQ0fbJ86saJX+vXI+PDJP5TEmaOxBCOhZwSQf6UUkA6f0Mtqoj9VW9nY",
  "eTVnjZAAhCMkljw1+4OLP9/iBgP9qa5jxf+U7LEGIyHzcL0ogFIJSIdO/j6oJ/as0dSJ03pvTH+q5O6bAkaDcIREk8trV9TdsFUb",
  "gJffenaDHVOcchGMxJFThKOxOHB8z5hDdLEHpN6+Q+njbx9xX1LoT10z78722ZWLuFcNiUA4QuJtbPx42+zKhZ1u0HxDx/UWlVwF",
  "I5GLxj3J9vU85Z1xHL1iDkgvH3/G3G8kBw0rZ/7x9stn38xDQ5EYhCMg8GdL/7Z56qSKXvma8ktF+AO0uQxGYl/P0zdz39Ho7Xvz",
  "6ZyEI1GsAenQKXuQUBccOFy34N9d8CdTgDiZ1N7OvXXA5IlTTzdNv/R/z5u25FeX1n3gW664KOQ6GKnJE6b0jfR5PUilJMjsfaPj",
  "bjeYE0FYbakuq+supkcszLto2ZPTpsw49MdBMOLbjUiaCf39mc95AVA8xisYCflV/ntWPZSm4RuZ7zzzya5j4b04ubUpfd/m5TOb",
  "+b0yoMC4rAYUqfEMRkLm+3jXN2mIR+DJV77fPl7BSJTKt9iAuOOyGlCExjsYqTdPv7I0eJnA5bULk9Cy88C2b7jBcVOMl9iApOHM",
  "EVBk8hWM1JOvPvwFzlacn/z/yFkdNzjuOIMEFBbhCCgi+Q5GisZ4aPkORop1AhQO4QgoEoUKRorGeLBCBSPFOgEKg3AEFIFCByNF",
  "YxwpdDBSrBMg/whHQIEVSzBSNMbFE4wU6wTIL8IRUEDFFoxUkhvjYgtGioAE5A/hCCiQYg1GKomNcbEGI0VAAvKDcAQUQLEHI5Wk",
  "xrjYg5EiIAHjj3AE5FmpBCOVhMa4VIKRIiAB44twBORRqQUjFefGuNSCkSIgAeOHcATkSakGIxXHxrhUg5EiIAHjg3AE5EGpByMV",
  "p8a41IORIiABuUc4AsZZXIKRikNjHJdgpAhIQG4RjoBxFLdgpEq5MY5bMFIEJCB3CEfAOIlrMFKl2BjHNRgpAhKQG4QjYBzEPRip",
  "UmqM4x6MFAEJGDvCEZBjSQlGqhQa46QEI0VAAsaGcATkUNKCkSrmxjhpwUgRkIDRIxwBOZLUYKSKsTFOajBSBCRgdAhHQA4kPRip",
  "YmqMkx6MFAEJGDnCETBGBKNMxdAYE4wyEZCAkSEcAWNAMMqukI0xwSg7AhIwfIQjYJQIRudXiMaYYHR+BCRgeAhHwCgQjIYnn40x",
  "wWh4CEjAhRGOgBEiGI1MPhpjgtHIEJCA8yMcASNAMBqd8WyMCUajQ0AChkY4AoaJYDQ249EYE4zGhoAEZEc4AoaBYJQbuWyMCUa5",
  "QUACBiMcARdAMMqtXDTGBKPcIiABmQhHwHn0nT1RQzDKvbE0xgSj8bHz5e9skQMBNwgkGuEIOI9H931lB8FofIwmIBGMxo/U80d/",
  "/9Wgvp+ocUVAYhGOgCHsOvxY24Hjz21wgxgHIwlIBKPxd+ztI41PvvL9djcIJBbhCMhCjp6ffOWfaSTyYDgBiWCUP7sO/8v9x84c",
  "SbtBIJEIR0AWuw491sbltPw5X0AiGOUfZ4+QdIQjIItdh3/c5nqRJ9kCEsGoMIL/97s5e4QkIxwBA+zreaqFs0aF4QckglFhyXbg",
  "eoHEIRwBA+zreZpGoYAkEAXdNoJRYe3r+RXbARKLcAQMwLNeCk8u67heFAjf1ESSEY6AAY6c6lrteoFEO3B8T7PrBRKFcAR4aAwA",
  "AIQjAEBWHCwgqQhHAAAAHsIRAACAh3AEAMiqbPK0HtcLJArhCPBUl9V1uV4g8Wor0rtdL5AohCPAUz21lnBUBNbX3/5g2aSKXjeI",
  "AuFgAUlFOAIGaKhattP1ogA2pe/bvH7uHe23Lf5iMwGpcOT/noMFJBXhCBig4aKVHa4XeSbBaPnM5m3SX1uZ3k1AKpyGKrYDJBfh",
  "CBigqeaKHa4XeeQHI0VAKhy2AyQZ4QgYQBrk2op0pxtEHmQLRoqAlH/yfz3U+gCSgHAEZLF29g1bXC/G2fmCkSIg5dfauhup/0g0",
  "whGQhTTW1VNqu90gxslwgpEiIOWH/P9ycICkIxwBQ9i08L5W14txMJJgpAhI42/93A+2l03i4Y9INsIRMISGqhUda+v+ZKsbRA6N",
  "JhgpAtL4aapZ98jaOs4aAYQj4Dw2zN/cxs3ZuTWWYKQISLkn9TxYN5wtBQKEI+ACblvS3kxAyo1cBCNFQMod+T+UYMTlNMAiHAEX",
  "IA0GAWnschmMFAFp7OT/Tv4P5f/SFQGJRzgChoGANDbjEYwUAWn0CEZAdoQjYJgISKMznsFIEZBGjmAEDI1wBIwAAWlk8hGMFAFp",
  "+AhGwPkRjoARIiANTz6DkSIgXRjBCLgwwhEwCgSk8ytEMFIEpKERjIDhIRwBo0RAyq6QwUgRkAYjGAHDRzgCxoCAlKkYgpEiIEUI",
  "RsDIEI6AMSIgWcUUjBQBiWAEjAbhCMiBpAekYgxGKskBiWAEjA7hCMiRpAakYg5GKokBiWAEjB7hCMihpAWkUghGKkkBiWAEjA3h",
  "CMixpASkUgpGKgkBiWAEjB3hCBgHcQ9IpRiMVJwDEsEIyA3CETBO4hqQSjkYqTgGJIIRkDuEI2AcxS0gxSEYqTgFJIIRkFuEI2Cc",
  "xSUgxSkYqTgEJIIRkHuEIyAPSj0gxTEYqVIOSAQjYHwQjoA8KdWAFOdgpEoxIBGMgPFDOALyqNQCUhKCkSqlgEQwAsYX4QjIs1IJ",
  "SEkKRqoUAhLBCBh/hCOgAIo9ICUxGKliDkgEIyA/CEdAgRRrQEpyMFLFGJAIRkD+EI6AAiq2gEQwihRTQCIYAflFOAIKrFgCEsFo",
  "sGIISAQjIP8IR0ARKHRAIhgNrZABiWAEFAbhCCgShQpIBKMLK0RAIhgBhTOhv7/f9QIoBn1nT9T84Pn2jiOnula7onEhje+m9F+0",
  "NtVcscMV4QKOnOxa84MX/qaj7+yp6a5oXEhADkJrK8EIKAzCEVCkdr783S27Dv/L/W4wp2h8R0/C66P7vrLjwPHnNriinGqqWfeI",
  "rBs5k+iKAOQZ4QgoYgeO72l+fP83tx17+0ijKxqz9fW3P7h29g1baHzHZtfhx9qefOWf23N1FknO5G2Yf08blziBwiMcASVg79GO",
  "1icPfr99LCEpaHS3r597R3v11NouV4QxkrNIuw491rbr8I/bRhuSqqfUdi+f1byNwAoUD8IRUELknpe9R3/aeuD43uYL3ZMkZyIa",
  "qlZ2yD1FTTXrdtDwji8JsHKm78CxPc0XCrESiBqqVwTrZl2wbrjnCyg2hCOghElj7HozVJfVdXGGqHDkjJIEWTeYQe7zIqgCxY1w",
  "BAAA4OE5RwAAAB7CEQAAgIdwBAAA4CEcAQAAeAhHAAAAHsIRAACAh3AEAADgIRwBAAB4CEcAAAAewhEAAICHcAQAAOAhHAEAAHgI",
  "RwAAAB7CEQAAgIdwBAAA4CEcAQAAeAhHAAAAHsIRAACAh3AEAADgIRwBAAB4CEcAAAAewhEAAICHcAQAAOAhHAEAAHgIRwAAAB7C",
  "EQAAgIdwBAAA4CEcAQAAeAhHAAAAHsIRAACAh3AEAADgIRwBAAB4CEcAAAAewhEAAICHcAQAAOAhHAEAAHgIRwAAAB7CEQAAgIdw",
  "BAAA4CEcAQAAeAhHAAAAHsIRAACAh3AEAADgIRwBAAB4CEcAAAAewhEAAICHcAQAAOAhHAEAAHgIRwAAAB7CEQAAgIdwBAAA4CEc",
  "AQAAeAhHAAAAHsIRAACAh3AEAADgIRwBAACEUqn/DzyBtkpMZvHHAAAAAElFTkSuQmCC"
)

ui <- page_sidebar(
  title = tags$div(
    style = "display: flex; align-items: center; gap: 10px;",
    tags$img(src = paste0("data:image/png;base64,", icon_base64), height = "64px"),
    # tags$img(src = "icon.png", height = "64px"),
    tags$span("LMF WP1 Selection Index Dashboard", style = "font-weight: 600; font-size: 2.0rem; color: #444;"),
    tags$span("v0.2.0 (Beta)", style = "font-size: 1.0rem; color: #666; margin-left: 4px;")
  ),
  theme = bs_theme(
    version = 5, bootswatch = "sandstone",
    "navbar-bg" = "#f0f4f8"
  ),
  shinyjs::useShinyjs(),
  # Disable hover effect on header title
  tags$head(tags$style(HTML("
    .navbar .navbar-brand:hover { text-decoration: none; color: inherit; }
    .navbar { background-color: #f0f4f8 !important; border-bottom: 1px solid #dee2e6; }
  "))),

  sidebar = sidebar(
    width = 350,

    # Tighten spacing in sidebar
    tags$style(HTML("
      .sidebar .form-group { margin-bottom: 8px; }
      .sidebar .row { margin-bottom: 0; }
      .sidebar hr { margin-top: 8px; margin-bottom: 8px; }
    ")),

    # === File Upload Section ===
    tags$h5("Data Upload"),
    fileInput("file_upload", "Upload Data File",
              accept = c(".csv", ".tsv", ".xlsx", ".xls")),
    tags$hr(),

    # === Column Mapping Section (shown after file upload, collapsible) ===
    conditionalPanel(
      condition = "output.file_uploaded",
      tags$div(
        id = "mapping_section",
        tags$h5(
          tags$a(
            tags$span(id = "mapping_icon", class = "me-1", "\u25BC"),
            "Column Mapping",
            href = "#",
            onclick = "Shiny.setInputValue('toggle_mapping', Math.random())",
            style = "text-decoration: none; color: inherit; cursor: pointer;"
          )
        ),
        tags$div(
          id = "mapping_panel",
          selectInput("accession_col", "Accession ID Column", choices = NULL),
          selectInput("trial_col", "Trial/Run ID Column (optional)", choices = NULL),
          selectInput("ch4_col_select", "CH4 Intensity Column", choices = NULL),
          selectInput("tddm_col_select", "TDDM Column", choices = NULL),
          selectInput("ch4_8h_col_select", "CH4 8h Column (optional)",
                      choices = c("(none)" = "")),
          selectInput("ch4_24h_col_select", "CH4 24h Column (optional)",
                      choices = c("(none)" = "")),
          selectizeInput("group_cols", "Grouping Columns (categorical)",
                         choices = NULL, multiple = TRUE),
          selectizeInput("aux_cols", "Auxiliary Columns (numeric, for viz only)",
                         choices = NULL, multiple = TRUE),
          actionButton("confirm_mapping", "Confirm Mapping",
                       class = "btn-info", width = "100%")
        )
      ),
      tags$hr()
    ),

    # === Action Buttons (right below column mapping) ===
    
    # Aggregation Method
    tags$strong("Aggregation Method"),
    radioButtons("agg_method", NULL,
                 choices = c("Arithmetic Mean" = "mean", "BLUEs (mixed model)" = "blues"),
                 selected = "blues", inline = TRUE),

    actionButton("run_analysis", "Run Analysis",
                 class = "btn-primary", width = "100%"),
    shinyjs::hidden(
      tags$div(id = "download_div", style = "margin-top: 6px;",
        downloadButton("download_results", "Download Excel",
                       class = "btn-success", style = "width: 100%;")
      )
    ),

    tags$hr(),

    # === Configuration Section (collapsible) ===
    tags$h5(
      tags$a(
        tags$span(id = "config_icon", class = "me-1", "\u25B6"),
        "Configuration",
        href = "#",
        onclick = "Shiny.setInputValue('toggle_config', Math.random())",
        style = "text-decoration: none; color: inherit; cursor: pointer;"
      )
    ),
    tags$div(
      id = "config_panel",
      style = "display: none;",

      # CH4 Thresholds
      tags$strong("CH4 Intensity Thresholds"),
      numericInput("ch4_low_threshold", "CH4 Low Threshold (%)",
                   value = 35, min = 0.1, max = 99.9, step = 0.1),
      numericInput("ch4_medium_threshold", "CH4 Medium Threshold (%)",
                   value = 20, min = 0.1, max = 99.9, step = 0.1),

      # TDDM Cutoff
      tags$strong("TDDM Classification"),
      numericInput("tddm_high_cutoff", "TDDM High Cutoff (mg/g)",
                   value = 60, min = 1, max = 999, step = 1),

      # Reference Baseline
      tags$strong("Reference Settings"),
      numericInput("reference_baseline_pct", "Reference Baseline (%)",
                   value = 10, min = 1, max = 100, step = 1),
      selectizeInput("reference_control_id", "Reference Control ID",
                choices = NULL, multiple = FALSE,
                options = list(placeholder = "Select after mapping columns")),

      # Computed values display
      tags$div(
        style = "background-color: #f8f9fa; padding: 8px; border-radius: 4px; margin-bottom: 10px;",
        tags$small(tags$strong("Computed Values:")),
        textOutput("computed_baseline_avg"),
        textOutput("computed_ch4_cutoffs")
      ),

      tags$hr(),

      # Weights Section
      tags$strong("Score Weights (per approach)"),

      # Category 1a weights
      tags$div(style = "margin-top: 6px; margin-bottom: 2px;",
        tags$em(tags$small("Category 1a (Low CH4 & High TDDM)"))
      ),
      fluidRow(
        column(6, numericInput("w1_cat1a", "W1 (CH4)", value = 2, min = 0, max = 10, step = 1)),
        column(6, numericInput("w2_cat1a", "W2 (TDDM)", value = 1, min = 0, max = 10, step = 1))
      ),

      # Category 1b weights
      tags$div(style = "margin-bottom: 2px;",
        tags$em(tags$small("Category 1b (Medium CH4 & High TDDM)"))
      ),
      fluidRow(
        column(6, numericInput("w1_cat1b", "W1 (CH4)", value = 2, min = 0, max = 10, step = 1)),
        column(6, numericInput("w2_cat1b", "W2 (TDDM)", value = 1, min = 0, max = 10, step = 1))
      ),

      # Category 2 weights
      tags$div(style = "margin-bottom: 2px;",
        tags$em(tags$small("Category 2 (Not High CH4 & Not High TDDM)"))
      ),
      fluidRow(
        column(6, numericInput("w1_cat2", "W1 (CH4)", value = 1, min = 0, max = 10, step = 1)),
        column(6, numericInput("w2_cat2", "W2 (TDDM)", value = 0, min = 0, max = 10, step = 1))
      ),

      # Category 3 weights
      tags$div(style = "margin-bottom: 2px;",
        tags$em(tags$small("Category 3 (High CH4 & High TDDM)"))
      ),
      fluidRow(
        column(6, numericInput("w1_cat3", "W1 (CH4)", value = 1, min = 0, max = 10, step = 1)),
        column(6, numericInput("w2_cat3", "W2 (TDDM)", value = 2, min = 0, max = 10, step = 1))
      ),

      # Category 4 weights
      tags$div(style = "margin-bottom: 2px;",
        tags$em(tags$small("Category 4 (High CH4 & Not High TDDM)"))
      ),
      fluidRow(
        column(6, numericInput("w1_cat4", "W1 (CH4)", value = 1, min = 0, max = 10, step = 1)),
        column(6, numericInput("w2_cat4", "W2 (TDDM)", value = 1, min = 0, max = 10, step = 1))
      )
    )
  ),

  # === Main Panel Content (tabbed layout) ===
  navset_card_pill(
    id = "main_tabs",

    # --- Data Preview Tab ---
    nav_panel(
      "Data Preview",
      card_body(
        textOutput("upload_status"),
        DT::dataTableOutput("data_preview")
      )
    ),

    # --- Selection Results Tab ---
    nav_panel(
      "Selection Results",
      navset_card_tab(
        nav_panel(
          "Category 1a",
          textOutput("count_cat1a"),
          DT::dataTableOutput("table_cat1a")
        ),
        nav_panel(
          "Category 1b",
          textOutput("count_cat1b"),
          DT::dataTableOutput("table_cat1b")
        ),
        nav_panel(
          "Category 2",
          textOutput("count_cat2"),
          DT::dataTableOutput("table_cat2")
        ),
        nav_panel(
          "Category 3",
          textOutput("count_cat3"),
          DT::dataTableOutput("table_cat3")
        ),
        nav_panel(
          "Category 4",
          textOutput("count_cat4"),
          DT::dataTableOutput("table_cat4")
        )
      )
    ),

    # --- Scatter Plot Tab ---
    nav_panel(
      "Scatter Plot",
      card_body(
        fluidRow(
          column(4, selectInput("colour_var", "Colour Variable",
                                choices = c("(none)" = ""))),
          column(4, selectInput("size_var", "Size Variable",
                                choices = c("(none)" = ""))),
          column(4, tags$div(style = "margin-top: 25px;",
            downloadButton("download_plot", "Download Plot",
                           class = "btn-outline-primary", style = "width: 100%;")
          ))
        ),
        plotly::plotlyOutput("scatter_interactive", height = "600px")
      )
    ),

    # --- Diagnostics Tab ---
    nav_panel(
      "Diagnostics",
      card_body(
        uiOutput("diagnostics_panel")
      )
    )
  )
)

# --- Server -------------------------------------------------------------------

server <- function(input, output, session) {

  # Flag to indicate whether a file has been uploaded (used by conditionalPanel)
  output$file_uploaded <- reactive({
    !is.null(input$file_upload)
  })
  outputOptions(output, "file_uploaded", suspendWhenHidden = FALSE)

  # --- File Upload Reactive and Preview (Task 12.1) ---------------------------


  # ReactiveVal to store parsed data.frame or NULL
  raw_data <- reactiveVal(NULL)
  upload_message <- reactiveVal("")

  # Observe file input change, parse the uploaded file

  observeEvent(input$file_upload, {
    req(input$file_upload)
    file_info <- input$file_upload
    result <- parse_upload(file_info$datapath, file_info$name)

    if (is.list(result) && !is.null(result$error)) {
      raw_data(NULL)
      upload_message(result$error)
    } else {
      raw_data(result)
      # Build success message
      ext <- tolower(tools::file_ext(file_info$name))
      msg <- paste0("Successfully loaded: ", file_info$name,
                    " (", nrow(result), " rows, ", ncol(result), " columns)")
      if (ext %in% c("xlsx", "xls")) {
        msg <- paste0(msg, " \u2014 Sheet: ", readxl::excel_sheets(file_info$datapath)[1])
      }
      upload_message(msg)
    }
  })

  # Render upload status message
  output$upload_status <- renderText({
    upload_message()
  })

  # Render data preview table (first 10 rows)
  output$data_preview <- DT::renderDataTable({
    req(raw_data())
    DT::datatable(raw_data(),
                  options = list(scrollX = TRUE, pageLength = 10),
                  rownames = FALSE)
  })

  # Update column mapping dropdowns when raw_data changes
  observeEvent(raw_data(), {
    req(raw_data())
    cols <- names(raw_data())
    # Auto-detect columns by name pattern matching
    acc_default <- grep("accession|genotype|sample|id_lab|gene.?bank", cols, ignore.case = TRUE, value = TRUE)[1]
    trial_default <- grep("trial|run|batch|rep", cols, ignore.case = TRUE, value = TRUE)[1]
    
    updateSelectInput(session, "accession_col",
                      choices = c("-- Select --" = "", cols),
                      selected = if (!is.na(acc_default)) acc_default else "")
    updateSelectInput(session, "trial_col",
                      choices = c("-- Select --" = "", cols),
                      selected = if (!is.na(trial_default)) trial_default else "")
    updateSelectInput(session, "ch4_col_select",
                      choices = c("-- Select --" = "", cols),
                      selected = grep("ch4.*int|ch4_int", cols, ignore.case = TRUE, value = TRUE)[1])
    updateSelectInput(session, "tddm_col_select",
                      choices = c("-- Select --" = "", cols),
                      selected = grep("tddm|tdm", cols, ignore.case = TRUE, value = TRUE)[1])
    updateSelectInput(session, "ch4_8h_col_select",
                      choices = c("-- Select --" = "", cols),
                      selected = grep("ch4.*8h|8h", cols, ignore.case = TRUE, value = TRUE)[1])
    updateSelectInput(session, "ch4_24h_col_select",
                      choices = c("-- Select --" = "", cols),
                      selected = grep("ch4.*24h|24h", cols, ignore.case = TRUE, value = TRUE)[1])
    updateSelectizeInput(session, "group_cols", choices = cols)
    updateSelectizeInput(session, "aux_cols", choices = cols)
  })

  # --- Column Mapping Reactive with Validation (Task 12.2) --------------------

  # ReactiveVal to store confirmed column mapping or NULL
  column_mapping <- reactiveVal(NULL)
  mapping_message <- reactiveVal("")

  # Observe "Confirm Mapping" button: validate and store the mapping
  observeEvent(input$confirm_mapping, {
    req(raw_data())

    # Get selected columns
    acc_col <- input$accession_col
    trial_col <- input$trial_col
    ch4_col <- input$ch4_col_select
    tddm_col <- input$tddm_col_select
    ch4_8h_col <- input$ch4_8h_col_select
    ch4_24h_col <- input$ch4_24h_col_select
    group_cols <- input$group_cols
    aux_cols <- input$aux_cols

    # Build trait_cols from the explicit selectors
    trait_cols <- c(ch4_col, tddm_col)
    if (!is.null(ch4_8h_col) && ch4_8h_col != "") trait_cols <- c(trait_cols, ch4_8h_col)
    if (!is.null(ch4_24h_col) && ch4_24h_col != "") trait_cols <- c(trait_cols, ch4_24h_col)

    # Validation: accession ID required
    if (is.null(acc_col) || acc_col == "") {
      mapping_message("Please map exactly one column as the Accession ID.")
      column_mapping(NULL)
      return()
    }

    # Trial ID is optional — if not selected, assume single trial
    no_trial_col <- is.null(trial_col) || trial_col == ""

    # Validation: CH4 and TDDM required
    if (is.null(ch4_col) || ch4_col == "") {
      mapping_message("Please select a CH4 Intensity column.")
      column_mapping(NULL)
      return()
    }
    if (is.null(tddm_col) || tddm_col == "") {
      mapping_message("Please select a TDDM column.")
      column_mapping(NULL)
      return()
    }

    # Validation: no duplicate assignments
    all_mapped <- c(acc_col, if (!no_trial_col) trial_col, trait_cols, group_cols, aux_cols)
    all_mapped <- all_mapped[all_mapped != ""]
    if (any(duplicated(all_mapped))) {
      dup_col <- all_mapped[duplicated(all_mapped)][1]
      mapping_message(paste0("Column '", dup_col, "' is already assigned to another role."))
      column_mapping(NULL)
      return()
    }

    # Validation: numeric proportion >= 50% for trait columns
    rejected_traits <- character(0)
    valid_traits <- character(0)
    for (trait in trait_cols) {
      if (validate_numeric_column(raw_data()[[trait]])) {
        valid_traits <- c(valid_traits, trait)
      } else {
        rejected_traits <- c(rejected_traits, trait)
      }
    }

    # Also validate auxiliary columns for numeric proportion
    valid_aux <- character(0)
    rejected_aux <- character(0)
    if (!is.null(aux_cols) && length(aux_cols) > 0) {
      for (acol in aux_cols) {
        if (validate_numeric_column(raw_data()[[acol]])) {
          valid_aux <- c(valid_aux, acol)
        } else {
          rejected_aux <- c(rejected_aux, acol)
        }
      }
    }

    # Build warning messages for rejected columns
    warnings <- character(0)
    if (length(rejected_traits) > 0) {
      for (rt in rejected_traits) {
        warnings <- c(warnings, paste0("Column '", rt, "' contains more than 50% non-numeric values and cannot be used as a trait."))
      }
    }
    if (length(rejected_aux) > 0) {
      for (ra in rejected_aux) {
        warnings <- c(warnings, paste0("Column '", ra, "' contains more than 50% non-numeric values and cannot be used as auxiliary."))
      }
    }

    # Check that at least CH4 and TDDM are valid
    if (!(ch4_col %in% valid_traits) || !(tddm_col %in% valid_traits)) {
      mapping_message(paste(c("CH4 Intensity and TDDM columns must contain valid numeric data.", warnings), collapse = "\n"))
      column_mapping(NULL)
      return()
    }

    # Store confirmed mapping
    column_mapping(list(
      accession_col = acc_col,
      trial_col = if (no_trial_col) NULL else trial_col,
      no_trial_col = no_trial_col,
      trait_cols = valid_traits,
      group_cols = if (!is.null(group_cols) && length(group_cols) > 0) group_cols else character(0),
      aux_cols = valid_aux
    ))

    # Populate Reference Control ID dropdown with unique accession IDs
    accession_ids <- sort(unique(raw_data()[[acc_col]]))
    default_ctrl <- if ("ABC-18447-1" %in% accession_ids) "ABC-18447-1" else accession_ids[1]
    updateSelectizeInput(session, "reference_control_id",
                         choices = accession_ids,
                         selected = default_ctrl)

    # Success message (with warnings if any)
    msg <- paste0("Column mapping confirmed. ", length(valid_traits), " trait(s), ",
                  length(group_cols), " grouping, ", length(valid_aux), " auxiliary columns mapped.")
    if (length(warnings) > 0) {
      msg <- paste(c(msg, "Warnings:", warnings), collapse = "\n")
    }
    mapping_message(msg)

    # Collapse the mapping panel after successful confirmation
    shinyjs::hide("mapping_panel")
    shinyjs::runjs("document.getElementById('mapping_icon').textContent = '\u25B6';")
  })

  # Toggle mapping panel visibility on header click
  observeEvent(input$toggle_mapping, {
    shinyjs::toggle("mapping_panel")
    shinyjs::runjs("
      var icon = document.getElementById('mapping_icon');
      icon.textContent = icon.textContent === '\u25B6' ? '\u25BC' : '\u25B6';
    ")
  })

  # Toggle configuration panel visibility on header click
  observeEvent(input$toggle_config, {
    shinyjs::toggle("config_panel")
    shinyjs::runjs("
      var icon = document.getElementById('config_icon');
      icon.textContent = icon.textContent === '\u25B6' ? '\u25BC' : '\u25B6';
    ")
  })

  # Display mapping validation results as notification
  observe({
    req(mapping_message())
    msg <- mapping_message()
    if (nzchar(msg)) {
      showNotification(msg, type = if (is.null(column_mapping())) "error" else "message", duration = 8)
    }
  })

  # --- Analysis Trigger and Calculation Pipeline (Tasks 12.3, 12.4) -----------

  # Reactive values to store analysis results
  accession_estimates <- reactiveVal(NULL)

  selection_results <- reactiveVal(NULL)
  diagnostics_data <- reactiveVal(NULL)
  blues_diagnostics <- reactiveVal(NULL)
  cv_diagnostics <- reactiveVal(NULL)
  analysis_done <- reactiveVal(FALSE)

  # Helper: build config list from current inputs
  build_config <- reactive({
    mapping <- column_mapping()
    req(mapping)

    list(
      ch4_col = input$ch4_col_select,
      tddm_col = input$tddm_col_select,
      accession_col = mapping$accession_col,
      ch4_low_threshold = input$ch4_low_threshold,
      ch4_medium_threshold = input$ch4_medium_threshold,
      tddm_high_cutoff = input$tddm_high_cutoff,
      reference_baseline_pct = input$reference_baseline_pct,
      reference_control_id = input$reference_control_id,
      weights = list(
        cat_1a = list(w1 = input$w1_cat1a, w2 = input$w2_cat1a),
        cat_1b = list(w1 = input$w1_cat1b, w2 = input$w2_cat1b),
        cat_2  = list(w1 = input$w1_cat2, w2 = input$w2_cat2),
        cat_3  = list(w1 = input$w1_cat3, w2 = input$w2_cat3),
        cat_4  = list(w1 = input$w1_cat4, w2 = input$w2_cat4)
      ),
      ch4_8h_col = if (!is.null(input$ch4_8h_col_select) && input$ch4_8h_col_select != "") input$ch4_8h_col_select else NULL,
      ch4_24h_col = if (!is.null(input$ch4_24h_col_select) && input$ch4_24h_col_select != "") input$ch4_24h_col_select else NULL
    )
  })

  # Run analysis pipeline
  run_analysis <- function() {
    mapping <- column_mapping()
    data <- raw_data()
    req(mapping, data)

    # Build rename mapping: user column name -> standard name
    config <- build_config()
    rename_map <- c()
    rename_map[config$ch4_col] <- "CH4_Intensity"
    rename_map[config$tddm_col] <- "TDDM"
    if (!is.null(config$ch4_8h_col)) rename_map[config$ch4_8h_col] <- "CH4_8h"
    if (!is.null(config$ch4_24h_col)) rename_map[config$ch4_24h_col] <- "CH4_24h"
    rename_map[mapping$accession_col] <- "Accession_ID"
    if (!isTRUE(mapping$no_trial_col)) {
      rename_map[mapping$trial_col] <- "Trial_ID"
    }

    # Rename columns in raw data before aggregation
    data_renamed <- data
    for (old_name in names(rename_map)) {
      if (old_name %in% names(data_renamed)) {
        names(data_renamed)[names(data_renamed) == old_name] <- rename_map[[old_name]]
      }
    }

    # If no trial column was mapped, add a synthetic Trial_ID column
    if (isTRUE(mapping$no_trial_col)) {
      data_renamed$Trial_ID <- "1"
    }

    # Update mapping and config to use standard names
    std_mapping <- mapping
    std_mapping$accession_col <- "Accession_ID"
    std_mapping$trial_col <- "Trial_ID"
    std_mapping$trait_cols <- vapply(mapping$trait_cols, function(col) {
      if (col %in% names(rename_map)) rename_map[[col]] else col
    }, character(1), USE.NAMES = FALSE)

    std_config <- config
    std_config$ch4_col <- "CH4_Intensity"
    std_config$tddm_col <- "TDDM"
    std_config$accession_col <- "Accession_ID"
    if (!is.null(config$ch4_8h_col)) std_config$ch4_8h_col <- "CH4_8h"
    if (!is.null(config$ch4_24h_col)) std_config$ch4_24h_col <- "CH4_24h"

    # Step 1: Aggregate accessions (method depends on user selection)
    agg_method <- input$agg_method

    if (agg_method == "blues") {
      # Use BLUEs from mixed model
      showNotification("Computing BLUEs via mixed models... this may take a moment.", type = "message", duration = 3)
      blues_result <- compute_blues(
        raw_data = data_renamed,
        trait_cols = std_mapping$trait_cols,
        accession_col = std_mapping$accession_col,
        trial_col = std_mapping$trial_col
      )

      if (nrow(blues_result$blues) == 0) {
        showNotification("BLUEs computation failed for all traits. Falling back to arithmetic mean.", type = "warning")
        agg_method <- "mean"
      } else {
        # Build estimates from BLUEs (keep only trait columns without _SE)
        estimates <- blues_result$blues
        se_cols <- grep("_SE$", names(estimates), value = TRUE)
        estimates_clean <- estimates[, !(names(estimates) %in% se_cols), drop = FALSE]

        # Add grouping columns from arithmetic mean aggregation
        agg_result <- aggregate_accessions(
          raw_data = data_renamed,
          accession_col = std_mapping$accession_col,
          trial_col = std_mapping$trial_col,
          trait_cols = std_mapping$trait_cols,
          group_cols = std_mapping$group_cols
        )
        # Merge grouping columns into BLUE estimates
        if (length(std_mapping$group_cols) > 0) {
          group_df <- agg_result$estimates[, c(std_mapping$accession_col, std_mapping$group_cols), drop = FALSE]
          estimates_clean <- merge(estimates_clean, group_df, by = std_mapping$accession_col, all.x = TRUE)
        }

        accession_estimates(estimates_clean)

        # Store BLUE-specific diagnostics
        blues_diagnostics(blues_result)

        if (length(blues_result$errors) > 0) {
          showNotification(
            paste0("BLUEs warnings: ", paste(blues_result$errors, collapse = "; ")),
            type = "warning", duration = 8
          )
        }
      }
    }

    if (agg_method == "mean") {
      # Use arithmetic mean
      agg_result <- aggregate_accessions(
        raw_data = data_renamed,
        accession_col = std_mapping$accession_col,
        trial_col = std_mapping$trial_col,
        trait_cols = std_mapping$trait_cols,
        group_cols = std_mapping$group_cols
      )
      accession_estimates(agg_result$estimates)
      blues_diagnostics(NULL)
    }

    # Step 1b: Compute CV% (always, for diagnostics)
    n_trials <- length(unique(data_renamed[[std_mapping$trial_col]]))
    if (n_trials > 1) {
      cv_result <- calculate_trait_cv(
        raw_data = data_renamed,
        trait_cols = std_mapping$trait_cols,
        accession_col = std_mapping$accession_col,
        trial_col = std_mapping$trial_col
      )
      cv_diagnostics(cv_result)
    } else {
      cv_diagnostics(NULL)
    }

    # Step 2: Calculate selection index
    if (is.null(std_config$tddm_col)) {
      showNotification("At least 2 trait columns needed (CH4 Intensity and TDDM).", type = "error")
      return()
    }

    sel_result <- calculate_selection_index(accession_estimates(), std_config)
    selection_results(sel_result)

    # Step 3: Compute diagnostics
    diag_result <- compute_diagnostics(
      raw_data = data_renamed,
      estimates = accession_estimates(),
      mapping = std_mapping,
      config = std_config
    )
    diagnostics_data(diag_result)

    # Mark analysis as done and show download button
    analysis_done(TRUE)
    shinyjs::show("download_div")

    showNotification("Analysis complete!", type = "message", duration = 5)
  }

  # Trigger analysis on button click
  observeEvent(input$run_analysis, {
    req(column_mapping(), raw_data())
    run_analysis()
  })

  # Recalculate on configuration changes (after initial analysis)
  observeEvent(list(
    input$ch4_col_select,
    input$tddm_col_select,
    input$ch4_8h_col_select,
    input$ch4_24h_col_select,
    input$ch4_low_threshold,
    input$ch4_medium_threshold,
    input$tddm_high_cutoff,
    input$reference_baseline_pct,
    input$reference_control_id,
    input$w1_cat1a, input$w2_cat1a,
    input$w1_cat1b, input$w2_cat1b,
    input$w1_cat2, input$w2_cat2,
    input$w1_cat3, input$w2_cat3,
    input$w1_cat4, input$w2_cat4
  ), {
    # Only recalculate if analysis has been done before
    if (isTRUE(analysis_done())) {
      run_analysis()
    }
  }, ignoreInit = TRUE)

  # Display computed reference baseline average
  output$computed_baseline_avg <- renderText({
    res <- selection_results()
    if (!is.null(res)) {
      paste0("Reference Baseline Avg: ", round(res$reference_baseline_avg, 2))
    } else {
      "Run analysis to compute"
    }
  })

  # Display computed CH4 absolute cutoffs
  output$computed_ch4_cutoffs <- renderText({
    res <- selection_results()
    if (!is.null(res)) {
      low_cutoff <- res$reference_baseline_avg * (1 - input$ch4_low_threshold / 100)
      med_cutoff <- res$reference_baseline_avg * (1 - input$ch4_medium_threshold / 100)
      paste0("Low cutoff: ", round(low_cutoff, 2), " | Medium cutoff: ", round(med_cutoff, 2))
    } else {
      ""
    }
  })

  # --- Results Tables (Task 12.5) ---------------------------------------------

  # Helper: reorder columns to match Excel dashboard layout
  reorder_result_columns <- function(app_df, mapping) {
    # Since columns are now standardized, use fixed standard names
    # Grouping columns keep their original names (not renamed)
    group_cols <- mapping$group_cols
    
    # Desired order with standard names:
    desired_order <- c(
      "Accession_ID",
      group_cols,
      "CH4_Intensity",
      "TDDM",
      "CH4_8h",
      "CH4_24h",
      "CH4_Decrease_Pct",
      "Benchmark_vs_Control",
      "CH4_Category",
      "TDDM_Category",
      "Z_Score_CH4",
      "Z_Score_TDDM",
      "Composite_Score",
      "Overall_Rank",
      "CH4_8h_Reduction_Pct",
      "CH4_24h_Reduction_Pct"
    )
    
    # Keep only columns that exist in app_df, in the desired order
    ordered_cols <- desired_order[desired_order %in% names(app_df)]
    # Append any remaining columns not in the desired list
    remaining <- setdiff(names(app_df), ordered_cols)
    final_order <- c(ordered_cols, remaining)
    
    app_df[, final_order, drop = FALSE]
  }

  # Helper to render an approach table
  render_approach_table <- function(app_name) {
    DT::renderDataTable({
      res <- selection_results()
      mapping <- column_mapping()
      req(res, mapping)
      app_df <- res$approach_results[[app_name]]
      
      if (is.null(app_df) || nrow(app_df) == 0) {
        return(DT::datatable(
          data.frame(Message = "No accessions matched the selection criteria for this approach."),
          options = list(dom = "t"), rownames = FALSE
        ))
      }
      
      # Remove intermediate per-approach columns (Composite_cat_*, Rank_cat_*)
      drop_pattern <- "^(Composite_cat_|Rank_cat_|Z_CH4_cat_|Z_TDDM_cat_)"
      drop_cols <- grep(drop_pattern, names(app_df), value = TRUE)
      if (length(drop_cols) > 0) {
        app_df <- app_df[, !(names(app_df) %in% drop_cols), drop = FALSE]
      }
      
      # Reorder columns to match Excel dashboard layout
      app_df <- reorder_result_columns(app_df, mapping)
      
      # Round numeric columns to 2 decimal places
      numeric_cols <- sapply(app_df, is.numeric)
      app_df[numeric_cols] <- lapply(app_df[numeric_cols], round, digits = 2)
      
      DT::datatable(app_df,
        options = list(
          order = list(list(which(names(app_df) == "Overall_Rank") - 1, "asc")),
          pageLength = 10,
          scrollX = TRUE
        ),
        rownames = FALSE
      )
    })
  }

  output$table_cat1a <- render_approach_table("cat_1a")
  output$table_cat1b <- render_approach_table("cat_1b")
  output$table_cat2 <- render_approach_table("cat_2")
  output$table_cat3 <- render_approach_table("cat_3")
  output$table_cat4 <- render_approach_table("cat_4")

  # Render accession counts per approach
  output$count_cat1a <- renderText({
    res <- selection_results()
    if (!is.null(res)) paste0("Selected accessions: ", nrow(res$approach_results$cat_1a)) else ""
  })
  output$count_cat1b <- renderText({
    res <- selection_results()
    if (!is.null(res)) paste0("Selected accessions: ", nrow(res$approach_results$cat_1b)) else ""
  })
  output$count_cat2 <- renderText({
    res <- selection_results()
    if (!is.null(res)) paste0("Selected accessions: ", nrow(res$approach_results$cat_2)) else ""
  })
  output$count_cat3 <- renderText({
    res <- selection_results()
    if (!is.null(res)) paste0("Selected accessions: ", nrow(res$approach_results$cat_3)) else ""
  })
  output$count_cat4 <- renderText({
    res <- selection_results()
    if (!is.null(res)) paste0("Selected accessions: ", nrow(res$approach_results$cat_4)) else ""
  })

  # --- Scatter Plot (Task 12.6) -----------------------------------------------

  # Update colour/size variable selectors after analysis
  observe({
    mapping <- column_mapping()
    estimates <- accession_estimates()
    req(mapping, estimates)
    
    # Available variables for colour: all categorical + all numeric traits + aux
    all_vars <- c(mapping$group_cols, mapping$trait_cols, mapping$aux_cols)
    
    # Default colour to none (so user sees the option clearly)
    updateSelectInput(session, "colour_var", 
                      choices = c("None" = "", all_vars),
                      selected = "")
    updateSelectInput(session, "size_var",
                      choices = c("None" = "", mapping$trait_cols, mapping$aux_cols),
                      selected = "")
  })

  # Render interactive scatter plot (plotly with hover tooltips)
  output$scatter_interactive <- plotly::renderPlotly({
    res <- selection_results()
    estimates <- accession_estimates()
    req(res, estimates)
    
    config <- build_config()
    config$reference_baseline_avg <- res$reference_baseline_avg
    
    colour <- if (!is.null(input$colour_var) && input$colour_var != "") input$colour_var else NULL
    size <- if (!is.null(input$size_var) && input$size_var != "") input$size_var else NULL
    
    plot_result <- plot_scatter_with_thresholds(estimates, config, colour, size)
    plot_result$plotly_scatter
  })

  # Download scatter plot as PNG (static version with marginal density)
  output$download_plot <- downloadHandler(
    filename = function() {
      paste0("LMF_Scatter_Plot_", format(Sys.Date(), "%Y%m%d"), ".png")
    },
    content = function(file) {
      res <- selection_results()
      estimates <- accession_estimates()
      req(res, estimates)
      
      config <- build_config()
      config$reference_baseline_avg <- res$reference_baseline_avg
      
      colour <- if (!is.null(input$colour_var) && input$colour_var != "") input$colour_var else NULL
      size <- if (!is.null(input$size_var) && input$size_var != "") input$size_var else NULL
      
      plot_result <- plot_scatter_with_thresholds(estimates, config, colour, size)
      
      png(file, width = 10, height = 8, units = "in", res = 300)
      print(plot_result$static_plot)
      dev.off()
    }
  )

  # --- Diagnostics Panel (Task 12.7) ------------------------------------------

  output$diagnostics_panel <- renderUI({
    diag <- diagnostics_data()
    req(diag)
    
    cv_data <- cv_diagnostics()
    blues_data <- blues_diagnostics()
    
    # Build diagnostics display
    tagList(
      tags$h6("Dataset Summary"),
      tags$ul(
        tags$li(paste0("Total records: ", diag$n_records)),
        tags$li(paste0("Unique accessions: ", diag$n_accessions)),
        tags$li(paste0("Unique trials/runs: ", diag$n_trials)),
        tags$li(paste0("Observations per accession \u2014 Min: ", diag$obs_per_accession$min,
                       ", Median: ", diag$obs_per_accession$median,
                       ", Max: ", diag$obs_per_accession$max))
      ),
      
      tags$h6("Missing Values per Trait"),
      tags$ul(
        lapply(names(diag$missing_per_trait), function(trait) {
          tags$li(paste0(trait, ": ", diag$missing_per_trait[[trait]]))
        })
      ),
      
      tags$h6("Standard Deviation per Trait (across estimates)"),
      tags$ul(
        lapply(names(diag$sd_per_trait), function(trait) {
          tags$li(paste0(trait, ": ", round(diag$sd_per_trait[[trait]], 4)))
        })
      ),
      
      # CV% section
      if (!is.null(cv_data) && nrow(cv_data) > 0) {
        tagList(
          tags$hr(),
          tags$h6("Technical-Replicate CV% by Trait"),
          DT::renderDataTable(
            DT::datatable(cv_data, options = list(dom = "t", pageLength = 20, scrollX = TRUE), rownames = FALSE)
          )
        )
      },
      
      # Variance components and LSD (from BLUEs)
      if (!is.null(blues_data)) {
        tagList(
          tags$hr(),
          tags$h6("Variance Components (from mixed model)"),
          if (nrow(blues_data$variance_components) > 0) {
            # Simple text summary: Trait (Accession: X%, Trial: Y%, Residual: Z%)
            vc_df <- blues_data$variance_components
            traits_in_vc <- unique(vc_df$Trait)
            tagList(
              tags$ul(
                lapply(traits_in_vc, function(tr) {
                  tr_data <- vc_df[vc_df$Trait == tr, ]
                  parts <- paste0(tr_data$Source, ": ", tr_data$Pct_of_Total, "%")
                  tags$li(paste0(tr, " (", paste(parts, collapse = ", "), ")"))
                })
              ),
              # 100% stacked column chart (vertical)
              renderPlot({
                vc_plot_df <- vc_df
                ggplot(vc_plot_df, aes(x = Trait, y = Pct_of_Total, fill = Source)) +
                  geom_col(position = "stack", width = 0.6) +
                  scale_fill_brewer(palette = "Set2") +
                  labs(x = NULL, y = "% of Total Variance", fill = "Source") +
                  theme_minimal() +
                  theme(legend.position = "bottom",
                        axis.text.x = element_text(angle = 45, hjust = 1))
              }, height = 350)
            )
          },
          tags$h6("Average LSD per Trait"),
          tags$ul(
            lapply(names(blues_data$avg_lsd), function(trait) {
              tags$li(paste0(trait, ": ", blues_data$avg_lsd[[trait]]))
            })
          ),
          if (length(blues_data$errors) > 0) {
            tags$div(class = "alert alert-warning",
              tags$strong("Model fitting warnings:"),
              tags$ul(lapply(blues_data$errors, tags$li))
            )
          },
          # Residual diagnostic plots (per trait)
          if (!is.null(blues_data$residual_diagnostics) && nrow(blues_data$residual_diagnostics) > 0) {
            resid_df <- blues_data$residual_diagnostics
            traits_with_resid <- unique(resid_df$Trait)
            tagList(
              tags$h6("Residual Diagnostics (BLUEs Model)"),
              # Tabbed display: one tab per trait
              do.call(tabsetPanel, c(
                list(id = "resid_tabs"),
                lapply(traits_with_resid, function(tr) {
                  tr_data <- resid_df[resid_df$Trait == tr, ]
                  tabPanel(tr,
                    renderPlot({
                      par(mfrow = c(1, 2), mar = c(4, 4, 2, 1))
                      # 1. Residual histogram
                      hist(tr_data$Std_Residual, breaks = 20, main = "Residual Histogram",
                           xlab = "Standardized Residual", col = "steelblue", border = "white")
                      abline(v = c(-3, 3), col = "red", lty = 2, lwd = 1.5)
                      # 2. Residuals vs Fitted
                      plot(tr_data$Fitted, tr_data$Std_Residual,
                           main = "Residuals vs Fitted", xlab = "Fitted Values",
                           ylab = "Std. Residual", pch = 16, col = "steelblue", cex = 0.7)
                      abline(h = c(-3, 0, 3), col = c("red", "grey40", "red"), lty = c(2, 1, 2))
                    }, height = 250)
                  )
                })
              ))
            )
          },

          # Outlier table with export button
          if (!is.null(blues_data$outliers) && nrow(blues_data$outliers) > 0) {
            tagList(
              tags$h6(paste0("Outliers Detected (|std. residual| > 3): ",
                             nrow(blues_data$outliers), " observations")),
              DT::renderDataTable(
                DT::datatable(blues_data$outliers,
                              extensions = "Buttons",
                              options = list(
                                dom = "Btp",
                                buttons = list(
                                  list(extend = "excel", text = "Export to Excel",
                                       title = "Outliers",
                                       exportOptions = list(modifier = list(page = "all")))
                                ),
                                pageLength = 10, scrollX = TRUE
                              ),
                              rownames = FALSE),
                server = FALSE
              )
            )
          } else {
            tags$div(class = "alert alert-success",
              "No outliers detected (all standardized residuals within \u00B13).")
          }
        )
      },
      
      tags$hr(),
      tags$h6("Reference Control Verification"),
      if (!is.null(diag$control_error)) {
        tags$div(class = "alert alert-danger", diag$control_error)
      } else if (!is.null(diag$control_missing_trials) && length(diag$control_missing_trials) > 0) {
        tags$div(class = "alert alert-warning",
          paste0("Reference control missing from trials: ",
                 paste(diag$control_missing_trials, collapse = ", "))
        )
      } else {
        tags$div(class = "alert alert-success", "Reference control present in all trials.")
      },
      
      tags$h6("Replication"),
      tags$p(paste0("Accessions with < 2 observations: ", diag$low_replication_count)),
      
      # Trial Connectivity
      if (!is.null(diag$trial_connectivity)) {
        tc <- diag$trial_connectivity
        tagList(
          tags$hr(),
          tags$h6("Trial Connectivity"),
          if (tc$all_connected) {
            tags$div(class = "alert alert-success",
              paste0("All trials are connected (share at least one common accession).")
            )
          } else {
            tags$div(class = "alert alert-warning",
              paste0(tc$disconnected_pairs, " of ", tc$total_pairs, " trial pairs are disconnected (no shared accessions).")
            )
          },
          tags$ul(
            tags$li(paste0("Shared accessions per trial pair — Min: ", tc$min_shared,
                           ", Mean: ", tc$mean_shared, ", Max: ", tc$max_shared)),
            tags$li(paste0("Total trial pairs: ", tc$total_pairs))
          ),
          # Connectivity heatmap
          if (nrow(tc$matrix) <= 20) {
            renderPlot({
              mat_df <- as.data.frame(as.table(tc$matrix))
              names(mat_df) <- c("Trial_1", "Trial_2", "Shared_Accessions")
              ggplot(mat_df, aes(x = Trial_1, y = Trial_2, fill = Shared_Accessions)) +
                geom_tile(colour = "white") +
                geom_text(aes(label = Shared_Accessions), size = 3) +
                scale_fill_gradient(low = "white", high = "steelblue") +
                labs(x = NULL, y = NULL, fill = "Shared\nAccessions") +
                theme_minimal() +
                theme(axis.text.x = element_text(angle = 45, hjust = 1))
            }, height = 300)
          }
        )
      }
    )
  })

  # --- Excel Download Handler (Task 12.8) -------------------------------------

  output$download_results <- downloadHandler(
    filename = function() {
      paste0("LMF_Selection_Results_", format(Sys.Date(), "%Y%m%d"), ".xlsx")
    },
    content = function(file) {
      res <- selection_results()
      diag <- diagnostics_data()
      
      if (is.null(res) || is.null(diag)) {
        showNotification("Please run the analysis before exporting results.", type = "error")
        return(NULL)
      }
      
      config <- build_config()
      config$reference_baseline_avg <- res$reference_baseline_avg
      
      # Generate workbook
      wb_path <- export_workbook(
        approach_results = res$approach_results,
        all_estimates = res$all_estimates,
        config = config,
        diagnostics = diag,
        mapping = column_mapping()
      )
      
      # Copy temp file to the download location
      file.copy(wb_path, file)
      unlink(wb_path)
    }
  )

}

# --- Launch Application -------------------------------------------------------

# shinyApp(ui, server, options = list(launch.browser = TRUE))
shinyApp(ui, server)