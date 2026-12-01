# ==============================================================================
# TALETRECTINIB PBPK ANALYSIS SCRIPT
# ==============================================================================
# Purpose
#   Analyze digitized observed mean concentration-time profiles and GastroPlus
#   simulated population-mean profiles for dog and human taletrectinib PBPK
#   datasets.
#
# Main outputs
#   - Literature-reported observed Cmax and AUC values
#   - Simulated Cmax and AUC values derived from simulated population-mean profiles
#   - Simulated/Observed (S/O) ratios for Cmax and AUC
#   - R2, RMSE, and MAE for concentration-time goodness-of-fit
#   - Linear and semilog concentration-time plots
#   - Species-specific concentration GOF plots
#   - Species-specific combined Cmax/AUC GOF plots
#   - Excel workbook and CSV summary
#
# PK parameter definitions
#   Observed Cmax and AUC values used for S/O calculations are taken directly
#   from the source publications whenever reported. Digitized observed mean
#   concentration-time profiles are used for concentration-time GOF analyses,
#   not to re-calculate the observed PK parameters used in Tables 3 and 4.
#
# Required input columns: obs_time, obs_mean, sim_time, sim_mean,
#   sim_l90, sim_u90. Optional columns: obs_sd, obs_cv
# Time is in hours, concentration in ug/mL, and obs_cv in percent
#
# Observed SD is used only for concentration-time error bars when available.
# Simulated L90/U90 are used only for the GastroPlus population prediction
# interval ribbons on concentration-time plots.
# ==============================================================================

# ==============================================================================
# 1. SET WORKING DIRECTORY
# ==============================================================================

# If the script is saved and opened in RStudio, use the script folder.
# Otherwise, retain the current working directory
if (interactive() && requireNamespace("rstudioapi", quietly = TRUE)) {
  script_path <- rstudioapi::getActiveDocumentContext()$path
  if (!is.null(script_path) && nzchar(script_path)) {
    setwd(dirname(script_path))
  }
}

cat("Working directory:\n", getwd(), "\n\n")


# ==============================================================================
# 2. LOAD REQUIRED PACKAGES
# ==============================================================================

required_packages <- c(
  "readxl",
  "dplyr",
  "purrr",
  "tidyr",
  "ggplot2",
  "openxlsx",
  "stringr"
)

missing_packages <- required_packages[
  !vapply(
    required_packages,
    requireNamespace,
    quietly = TRUE,
    FUN.VALUE = logical(1)
  )
]

if (length(missing_packages) > 0) {
  stop(
    "The following packages are missing:\n",
    paste(missing_packages, collapse = ", "),
    "\n\nInstall them using:\ninstall.packages(c(",
    paste(sprintf('"%s"', missing_packages), collapse = ", "),
    "))"
  )
}

library(readxl)
library(dplyr)
library(purrr)
library(tidyr)
library(ggplot2)
library(openxlsx)
library(stringr)


# ==============================================================================
# 3. USER SETTINGS
# ==============================================================================

# Choose:
#   "excel" = one workbook with multiple worksheets
#   "csv"   = multiple CSV files in the selected folder
input_type <- "excel"

# Set the input workbook or CSV directory to your own path
excel_file <- "Taletrectinib_PBPK_data.xlsx"
csv_folder <- "."

excluded_sheets <- c(
  "README",
  "Instructions",
  "Manuscript_Summary",
  "Results_Summary",
  "PK_Summary",
  "Manuscript_Table",
  "GOF_Concentrations",
  "GOF_PK_Parameters",
  "Notes"
)

# AUC intervals used for the simulated profiles.
# Dog IV: 0.083-48 h is used to avoid the instantaneous IV-bolus concentration
# at time 0, which is not directly comparable with the first observed sample.
# Dog PO: 0-48 h is used because the simulated predose concentration is zero.
# Human single-dose profiles use 0-24 h.
# Human steady-state profiles use 336-360 h (one 24-h dosing interval).
auc_start_times <- c(
  Dog_IV = 0.083,
  Dog_PO = 0,
  Human_Fasted = 0,
  Human_Fed = 0,
  Human_SS400 = 336,
  Human_SS600 = 336,
  Human_SS800 = 336
)

auc_end_times <- c(
  Dog_IV = 48,
  Dog_PO = 48,
  Human_Fasted = 24,
  Human_Fed = 24,
  Human_SS400 = 360,
  Human_SS600 = 360,
  Human_SS800 = 360
)

auc_parameter_labels <- c(
  Dog_IV = "AUC0.083-48",
  Dog_PO = "AUC0-48",
  Human_Fasted = "AUC0-24",
  Human_Fed = "AUC0-24",
  Human_SS400 = "AUCtau,ss",
  Human_SS600 = "AUCtau,ss",
  Human_SS800 = "AUCtau,ss"
)

# Output paths are relative to the analysis working directory
analysis_base_dir <- getwd()

results_folder <- file.path(analysis_base_dir, "Results")
figures_folder <- file.path(results_folder, "Figures")
output_excel <- file.path(results_folder, "PBPK_Analysis_Results.xlsx")
output_csv <- file.path(results_folder, "PBPK_PK_Summary.csv")

figure_width <- 7
figure_height <- 5
figure_dpi <- 300

create_semilog_plots <- TRUE
create_concentration_gof_plots <- TRUE
create_pk_parameter_gof_plot <- TRUE

gof_inner_fold <- 1.25
gof_outer_fold <- 2

concentration_label_text <- "Concentration (μg/mL)"
time_label <- "Time (h)"


# ==============================================================================
# 4. DATASET METADATA
# ==============================================================================

dataset_metadata <- data.frame(
  dataset_key = c(
    "Dog_IV",
    "Dog_PO",
    "Human_Fasted",
    "Human_Fed",
    "Human_SS400",
    "Human_SS600",
    "Human_SS800"
  ),
  species = c(
    "Dog",
    "Dog",
    "Human",
    "Human",
    "Human",
    "Human",
    "Human"
  ),
  legend_label = c(
    "1 mg/kg IV (10 mg; Zhu et al., 2024)",
    "5 mg/kg PO (50 mg; Zhu et al., 2024)",
    "400 mg, fasted, single dose (Papadopoulos et al., 2020)",
    "400 mg, fed, single dose (Papadopoulos et al., 2020)",
    "400 mg, QD, Day 15 (Fujiwara et al., 2018)",
    "600 mg, QD, Day 15 (Fujiwara et al., 2018)",
    "800 mg, QD, Day 15 (Fujiwara et al., 2018)"
  ),
  color = c(
    "#0072B2",
    "#D55E00",
    "#009E73",
    "#CC79A7",
    "#E69F00",
    "#56B4E9",
    "#000000"
  ),
  shape = c(
    16,
    17,
    15,
    3,
    7,
    8,
    18
  ),
  stringsAsFactors = FALSE
)

# ==============================================================================
# 5. LITERATURE-REPORTED OBSERVED PK PARAMETERS
# ==============================================================================

# Observed Cmax and AUC values used for model-performance comparisons are taken
# directly from the source publications. Units are standardized to:
#   Cmax = ug/mL
#   AUC  = ug*h/mL
#
# Sources:
#   Dog IV/PO: Zhu et al. (2024), Table 4
#   Human fasted/fed: Papadopoulos et al. (2020), food-effect PK results
#   Human steady state: Fujiwara et al. (2018), Supplementary Table 1
#
# Dog IV Cmax is intentionally set to NA for S/O comparison. The source-reported
# IV Cmax is based on post-dose sampling, whereas the GastroPlus IV-bolus
# simulation contains an instantaneous concentration at time 0.

reported_observed_pk <- data.frame(
  dataset_key = c(
    "Dog_IV",
    "Dog_PO",
    "Human_Fasted",
    "Human_Fed",
    "Human_SS400",
    "Human_SS600",
    "Human_SS800"
  ),
  
  observed_cmax = c(
    NA_real_,
    0.1120,
    0.1232,
    0.1789,
    0.4690,
    0.6700,
    0.8860
  ),
  
  observed_auc = c(
    0.3012,
    1.3533,
    1.8100,
    2.2350,
    8.7700,
    13.0000,
    17.5000
  ),
  
  observed_auc_parameter = c(
    "AUC0-t",
    "AUC0-t",
    "AUC0-24",
    "AUC0-24",
    "AUCtau,ss",
    "AUCtau,ss",
    "AUCtau,ss"
  ),
  
  observed_pk_summary = c(
    "Mean",
    "Mean",
    "Geometric mean",
    "Geometric mean",
    "Geometric mean",
    "Geometric mean",
    "Geometric mean"
  ),
  
  observed_pk_source = c(
    "Zhu et al. (2024)",
    "Zhu et al. (2024)",
    "Papadopoulos et al. (2020)",
    "Papadopoulos et al. (2020)",
    "Fujiwara et al. (2018)",
    "Fujiwara et al. (2018)",
    "Fujiwara et al. (2018)"
  ),
  
  stringsAsFactors = FALSE
)

canonical_dataset_key <- function(dataset_name) {
  
  normalized_name <- dataset_name |>
    tolower() |>
    str_replace_all("[^a-z0-9]", "")
  
  dplyr::case_when(
    normalized_name == "dogiv" ~ "Dog_IV",
    normalized_name == "dogpo" ~ "Dog_PO",
    normalized_name == "humanfasted" ~ "Human_Fasted",
    normalized_name == "humanfed" ~ "Human_Fed",
    normalized_name %in% c("humanss400", "humanss400mg") ~ "Human_SS400",
    normalized_name %in% c("humanss600", "humanss600mg") ~ "Human_SS600",
    normalized_name %in% c("humanss800", "humanss800mg") ~ "Human_SS800",
    TRUE ~ dataset_name
  )
}

attach_dataset_metadata <- function(data) {
  
  data |>
    mutate(
      dataset_key = vapply(
        dataset,
        canonical_dataset_key,
        FUN.VALUE = character(1)
      )
    ) |>
    left_join(
      dataset_metadata,
      by = "dataset_key"
    ) |>
    mutate(
      species = ifelse(is.na(species), "Unclassified", species),
      legend_label = ifelse(is.na(legend_label), dataset, legend_label),
      legend_label = factor(
        legend_label,
        levels = dataset_metadata$legend_label
      )
    )
}

dataset_color_values <- setNames(
  dataset_metadata$color,
  dataset_metadata$legend_label
)

dataset_shape_values <- setNames(
  dataset_metadata$shape,
  dataset_metadata$legend_label
)


# ==============================================================================
# 6. CREATE OUTPUT FOLDERS
# ==============================================================================

if (!dir.exists(results_folder)) {
  dir.create(
    results_folder,
    recursive = TRUE,
    showWarnings = FALSE
  )
}

if (!dir.exists(figures_folder)) {
  dir.create(
    figures_folder,
    recursive = TRUE,
    showWarnings = FALSE
  )
}

if (!dir.exists(results_folder)) {
  stop(
    "Could not create the Results folder:\n",
    results_folder
  )
}

if (!dir.exists(figures_folder)) {
  stop(
    "Could not create the Figures folder:\n",
    figures_folder
  )
}

cat("Results folder:\n", normalizePath(
  results_folder,
  winslash = "/",
  mustWork = FALSE
), "\n\n")

cat("Figures folder:\n", normalizePath(
  figures_folder,
  winslash = "/",
  mustWork = FALSE
), "\n\n")


# ==============================================================================
# 7. HELPER FUNCTIONS
# ==============================================================================

# Save PNG figures, with a base graphics fallback and file validation
save_plot_png <- function(
    plot_object,
    filename,
    width,
    height,
    dpi = 300
) {
  
  output_directory <- dirname(filename)
  
  if (!dir.exists(output_directory)) {
    dir.create(
      output_directory,
      recursive = TRUE,
      showWarnings = FALSE
    )
  }
  
  if (!dir.exists(output_directory)) {
    stop(
      "Could not create figure output directory:\n",
      output_directory
    )
  }
  
  output_file <- normalizePath(
    filename,
    winslash = "/",
    mustWork = FALSE
  )
  
  ggsave_error <- NULL
  
  ggsave_success <- tryCatch(
    {
      ggplot2::ggsave(
        filename = output_file,
        plot = plot_object,
        device = "png",
        width = width,
        height = height,
        units = "in",
        dpi = dpi,
        bg = "white",
        limitsize = FALSE
      )
      TRUE
    },
    error = function(e) {
      ggsave_error <<- conditionMessage(e)
      FALSE
    }
  )
  
  if (!ggsave_success) {
    
    message(
      "ggsave() failed for:\n",
      output_file,
      "\nTrying grDevices::png() fallback.\n",
      "Original error: ",
      ggsave_error
    )
    
    fallback_success <- tryCatch(
      {
        grDevices::png(
          filename = output_file,
          width = round(width * dpi),
          height = round(height * dpi),
          units = "px",
          res = dpi
        )
        
        print(plot_object)
        grDevices::dev.off()
        
        TRUE
      },
      error = function(e) {
        
        # Close an open graphics device if the fallback failed after opening it.
        if (grDevices::dev.cur() > 1) {
          try(grDevices::dev.off(), silent = TRUE)
        }
        
        message(
          "PNG fallback also failed for:\n",
          output_file,
          "\nFallback error: ",
          conditionMessage(e)
        )
        
        FALSE
      }
    )
    
    if (!fallback_success) {
      stop(
        "Figure could not be saved:\n",
        output_file
      )
    }
  }
  
  if (
    !file.exists(output_file) ||
    is.na(file.info(output_file)$size) ||
    file.info(output_file)$size <= 0
  ) {
    stop(
      "The plotting command completed, but the PNG file was not created correctly:\n",
      output_file
    )
  }
  
  cat(
    "Saved figure:",
    output_file,
    "\n"
  )
  
  invisible(output_file)
}


standardize_column_names <- function(data) {
  
  names(data) <- names(data) |>
    trimws() |>
    tolower() |>
    str_replace_all("[^a-z0-9]+", "_") |>
    str_replace_all("^_+|_+$", "")
  
  data
}

safe_numeric <- function(x) {
  suppressWarnings(as.numeric(x))
}

safe_max <- function(x) {
  x <- x[is.finite(x)]
  if (length(x) == 0) return(NA_real_)
  max(x)
}

safe_tmax <- function(time, concentration) {
  
  valid <- is.finite(time) & is.finite(concentration)
  
  if (!any(valid)) {
    return(NA_real_)
  }
  
  valid_time <- time[valid]
  valid_concentration <- concentration[valid]
  
  valid_time[which.max(valid_concentration)][1]
}

interpolate_at_time <- function(time, concentration, target_time) {
  
  data <- data.frame(
    time = safe_numeric(time),
    concentration = safe_numeric(concentration)
  ) |>
    filter(
      is.finite(time),
      is.finite(concentration)
    ) |>
    arrange(time) |>
    distinct(time, .keep_all = TRUE)
  
  if (nrow(data) < 2) {
    return(NA_real_)
  }
  
  if (
    target_time < min(data$time) ||
    target_time > max(data$time)
  ) {
    return(NA_real_)
  }
  
  approx(
    x = data$time,
    y = data$concentration,
    xout = target_time,
    method = "linear",
    rule = 1,
    ties = "ordered"
  )$y
}

add_boundary_by_interpolation <- function(
    data,
    boundary_time,
    value_column = "concentration"
) {
  
  if (nrow(data) < 2) {
    return(data)
  }
  
  if (
    boundary_time < min(data$time) ||
    boundary_time > max(data$time)
  ) {
    return(data[0, , drop = FALSE])
  }
  
  boundary_exists <- any(abs(data$time - boundary_time) < 1e-10)
  
  if (!boundary_exists) {
    
    boundary_value <- interpolate_at_time(
      time = data$time,
      concentration = data[[value_column]],
      target_time = boundary_time
    )
    
    boundary_row <- data.frame(
      time = boundary_time,
      concentration = boundary_value
    )
    
    names(boundary_row)[2] <- value_column
    
    data <- bind_rows(data, boundary_row)
  }
  
  data |>
    arrange(time) |>
    distinct(time, .keep_all = TRUE)
}

calculate_linear_auc <- function(
    time,
    concentration,
    start_time,
    end_time
) {
  
  data <- data.frame(
    time = safe_numeric(time),
    concentration = safe_numeric(concentration)
  ) |>
    filter(
      is.finite(time),
      is.finite(concentration)
    ) |>
    arrange(time) |>
    distinct(time, .keep_all = TRUE)
  
  if (nrow(data) < 2) {
    return(NA_real_)
  }
  
  if (
    !is.finite(start_time) ||
    !is.finite(end_time) ||
    end_time <= start_time
  ) {
    return(NA_real_)
  }
  
  data <- add_boundary_by_interpolation(
    data = data,
    boundary_time = start_time,
    value_column = "concentration"
  )
  
  if (nrow(data) < 2) {
    return(NA_real_)
  }
  
  data <- add_boundary_by_interpolation(
    data = data,
    boundary_time = end_time,
    value_column = "concentration"
  )
  
  data <- data |>
    filter(
      time >= start_time,
      time <= end_time
    ) |>
    arrange(time)
  
  if (nrow(data) < 2) {
    return(NA_real_)
  }
  
  delta_time <- diff(data$time)
  mean_interval_concentration <- (
    head(data$concentration, -1) +
      tail(data$concentration, -1)
  ) / 2
  
  sum(delta_time * mean_interval_concentration)
}

get_auc_interval <- function(
    dataset_key,
    simulated
) {
  
  if (!dataset_key %in% names(auc_start_times)) {
    stop("No AUC start time was specified for dataset: ", dataset_key)
  }
  
  if (!dataset_key %in% names(auc_end_times)) {
    stop("No AUC end time was specified for dataset: ", dataset_key)
  }
  
  requested_start <- unname(auc_start_times[[dataset_key]])
  requested_end <- unname(auc_end_times[[dataset_key]])
  
  simulated_start <- min(simulated$time, na.rm = TRUE)
  simulated_end <- max(simulated$time, na.rm = TRUE)
  
  if (
    requested_start < simulated_start ||
    requested_end > simulated_end
  ) {
    stop(
      "Requested simulated AUC interval for '",
      dataset_key,
      "' (",
      requested_start,
      "-",
      requested_end,
      " h) is outside the simulated profile range (",
      simulated_start,
      "-",
      simulated_end,
      " h)."
    )
  }
  
  if (requested_end <= requested_start) {
    stop(
      "Invalid AUC interval for '",
      dataset_key,
      "': ",
      requested_start,
      "-",
      requested_end,
      " h."
    )
  }
  
  list(
    start = requested_start,
    end = requested_end,
    tau = requested_end - requested_start
  )
}

validate_dataset <- function(
    dataset_name,
    observed,
    simulated
) {
  
  problems <- character(0)
  
  if (nrow(observed) < 2) {
    problems <- c(problems, "Fewer than two valid observed time points")
  }
  
  if (nrow(simulated) < 2) {
    problems <- c(problems, "Fewer than two valid simulated time points")
  }
  
  if (any(diff(observed$time) <= 0)) {
    problems <- c(problems, "Observed times are duplicated or not strictly increasing")
  }
  
  if (any(diff(simulated$time) <= 0)) {
    problems <- c(problems, "Simulated times are duplicated or not strictly increasing")
  }
  
  if (any(observed$mean < 0, na.rm = TRUE)) {
    problems <- c(problems, "Observed mean concentrations contain negative values")
  }
  
  if (any(simulated$mean < 0, na.rm = TRUE)) {
    problems <- c(problems, "Simulated mean concentrations contain negative values")
  }
  
  if (length(problems) == 0) {
    status <- "PASS"
    message_text <- "No major input problems detected"
  } else {
    status <- "CHECK"
    message_text <- paste(problems, collapse = "; ")
  }
  
  data.frame(
    dataset = dataset_name,
    status = status,
    message = message_text,
    stringsAsFactors = FALSE
  )
}


# ==============================================================================
# 8. READ INPUT DATA
# ==============================================================================

read_excel_datasets <- function(file, excluded) {
  
  if (!file.exists(file)) {
    stop(
      "Excel file was not found:\n",
      normalizePath(file, winslash = "/", mustWork = FALSE)
    )
  }
  
  worksheet_names <- excel_sheets(file)
  dataset_sheets <- setdiff(worksheet_names, excluded)
  
  if (length(dataset_sheets) == 0) {
    stop("No dataset worksheets were found in the Excel workbook.")
  }
  
  datasets <- map(
    dataset_sheets,
    function(sheet_name) {
      read_excel(
        path = file,
        sheet = sheet_name,
        guess_max = 10000
      )
    }
  )
  
  names(datasets) <- dataset_sheets
  datasets
}

read_csv_datasets <- function(folder) {
  
  csv_files <- list.files(
    path = folder,
    pattern = "\\.csv$",
    full.names = TRUE,
    ignore.case = TRUE
  )
  
  csv_files <- csv_files[
    basename(csv_files) != basename(output_csv)
  ]
  
  if (length(csv_files) == 0) {
    stop(
      "No CSV files were found in:\n",
      normalizePath(folder, winslash = "/", mustWork = FALSE)
    )
  }
  
  datasets <- map(
    csv_files,
    function(file_name) {
      read.csv(
        file = file_name,
        check.names = FALSE,
        stringsAsFactors = FALSE
      )
    }
  )
  
  names(datasets) <- tools::file_path_sans_ext(basename(csv_files))
  datasets
}

if (tolower(input_type) == "excel") {
  
  datasets <- read_excel_datasets(
    file = excel_file,
    excluded = excluded_sheets
  )
  
} else if (tolower(input_type) == "csv") {
  
  datasets <- read_csv_datasets(
    folder = csv_folder
  )
  
} else {
  
  stop("input_type must be either 'excel' or 'csv'.")
}


# ==============================================================================
# 9. ANALYZE ONE DATASET
# ==============================================================================

analyze_one_dataset <- function(raw_data, dataset_name) {
  
  dataset_key <- canonical_dataset_key(dataset_name)
  data <- standardize_column_names(raw_data)
  
  required_columns <- c(
    "obs_time",
    "obs_mean",
    "sim_time",
    "sim_mean",
    "sim_l90",
    "sim_u90"
  )
  
  missing_columns <- setdiff(required_columns, names(data))
  
  if (length(missing_columns) > 0) {
    stop(
      "Dataset '",
      dataset_name,
      "' is missing required columns: ",
      paste(missing_columns, collapse = ", ")
    )
  }
  
  if (!"obs_sd" %in% names(data)) {
    data$obs_sd <- NA_real_
  }
  
  if (!"obs_cv" %in% names(data)) {
    data$obs_cv <- NA_real_
  }
  
  numeric_columns <- c(
    "obs_time",
    "obs_mean",
    "obs_sd",
    "obs_cv",
    "sim_time",
    "sim_mean",
    "sim_l90",
    "sim_u90"
  )
  
  data[numeric_columns] <- lapply(data[numeric_columns], safe_numeric)
  
  # Observed SD/CV are retained only for concentration-time error bars.
  # Values <= 0 are treated as unavailable rather than as true zero variability.
  observed <- data |>
    transmute(
      time = obs_time,
      mean = obs_mean,
      entered_sd = obs_sd,
      entered_cv_percent = obs_cv
    ) |>
    filter(
      is.finite(time),
      is.finite(mean)
    ) |>
    arrange(time) |>
    distinct(time, .keep_all = TRUE) |>
    mutate(
      sd_used = case_when(
        is.finite(entered_sd) & entered_sd > 0 ~ entered_sd,
        is.finite(entered_cv_percent) & entered_cv_percent > 0 ~
          mean * entered_cv_percent / 100,
        TRUE ~ NA_real_
      )
    )
  
  simulated <- data |>
    transmute(
      time = sim_time,
      mean = sim_mean,
      lower90 = sim_l90,
      upper90 = sim_u90
    ) |>
    filter(
      is.finite(time),
      is.finite(mean)
    ) |>
    arrange(time) |>
    distinct(time, .keep_all = TRUE)
  
  validation <- validate_dataset(
    dataset_name = dataset_name,
    observed = observed,
    simulated = simulated
  )
  
  if (nrow(observed) < 2 || nrow(simulated) < 2) {
    stop("Dataset '", dataset_name, "' does not contain enough valid data.")
  }
  
  # ---------------------------------------------------------------------------
  # Literature-reported observed PK parameters
  # ---------------------------------------------------------------------------
  
  reported_pk <- reported_observed_pk[
    reported_observed_pk$dataset_key == dataset_key,
    ,
    drop = FALSE
  ]
  
  if (nrow(reported_pk) != 1) {
    stop(
      "Exactly one literature-reported PK record must be available for dataset '",
      dataset_key,
      "'."
    )
  }
  
  observed_cmax <- reported_pk$observed_cmax[[1]]
  observed_auc <- reported_pk$observed_auc[[1]]
  observed_auc_parameter <- reported_pk$observed_auc_parameter[[1]]
  observed_pk_summary <- reported_pk$observed_pk_summary[[1]]
  observed_pk_source <- reported_pk$observed_pk_source[[1]]
  
  # ---------------------------------------------------------------------------
  # Simulated PK evaluation interval
  # ---------------------------------------------------------------------------
  
  auc_interval <- get_auc_interval(
    dataset_key = dataset_key,
    simulated = simulated
  )
  
  auc_start <- auc_interval$start
  auc_end <- auc_interval$end
  tau_h <- auc_interval$tau
  
  simulated_pk_profile <- simulated |>
    filter(
      time >= auc_start,
      time <= auc_end
    )
  
  observed_profile_for_tmax <- observed |>
    filter(
      time >= max(auc_start, min(observed$time, na.rm = TRUE)),
      time <= min(auc_end, max(observed$time, na.rm = TRUE))
    )
  
  # ---------------------------------------------------------------------------
  # Simulated Cmax
  # ---------------------------------------------------------------------------
  
  # Dog IV Cmax is intentionally excluded from the S/O comparison because the
  # source-reported IV Cmax is based on post-dose sampling, whereas the IV-bolus
  # simulation contains an instantaneous concentration at time 0.
  if (dataset_key == "Dog_IV") {
    
    simulated_cmax <- NA_real_
    simulated_tmax <- NA_real_
    
  } else {
    
    simulated_cmax <- safe_max(simulated_pk_profile$mean)
    simulated_tmax <- safe_tmax(
      simulated_pk_profile$time,
      simulated_pk_profile$mean
    )
  }
  
  # Tmax from the digitized observed mean profile is retained only as a
  # descriptive profile-derived quantity; it is not used for S/O calculations.
  observed_profile_tmax <- safe_tmax(
    observed_profile_for_tmax$time,
    observed_profile_for_tmax$mean
  )
  
  # ---------------------------------------------------------------------------
  # Simulated AUC
  # ---------------------------------------------------------------------------
  
  simulated_auc <- calculate_linear_auc(
    time = simulated$time,
    concentration = simulated$mean,
    start_time = auc_start,
    end_time = auc_end
  )
  
  # ---------------------------------------------------------------------------
  # Simulated-to-observed (S/O) ratios
  # ---------------------------------------------------------------------------
  
  so_cmax <- if (
    is.finite(observed_cmax) &&
    observed_cmax > 0 &&
    is.finite(simulated_cmax)
  ) {
    simulated_cmax / observed_cmax
  } else {
    NA_real_
  }
  
  so_auc <- if (
    is.finite(observed_auc) &&
    observed_auc > 0 &&
    is.finite(simulated_auc)
  ) {
    simulated_auc / observed_auc
  } else {
    NA_real_
  }
  
  # ---------------------------------------------------------------------------
  # Interpolate simulated concentrations to observed sampling times
  # ---------------------------------------------------------------------------
  
  comparison <- observed |>
    select(
      time,
      observed_concentration = mean
    ) |>
    mutate(
      simulated_concentration = map_dbl(
        time,
        function(target_time) {
          interpolate_at_time(
            time = simulated$time,
            concentration = simulated$mean,
            target_time = target_time
          )
        }
      )
    ) |>
    filter(
      is.finite(observed_concentration),
      is.finite(simulated_concentration)
    ) |>
    mutate(
      dataset = dataset_name,
      residual = simulated_concentration - observed_concentration,
      absolute_error = abs(residual),
      squared_error = residual^2
    )
  
  # ---------------------------------------------------------------------------
  # R2, RMSE, and MAE for concentration-time GOF
  # ---------------------------------------------------------------------------
  
  if (nrow(comparison) >= 2) {
    
    correlation <- cor(
      comparison$observed_concentration,
      comparison$simulated_concentration,
      use = "complete.obs"
    )
    
    r_squared <- correlation^2
    
    rmse <- sqrt(
      mean(
        comparison$squared_error,
        na.rm = TRUE
      )
    )
    
    mae <- mean(
      comparison$absolute_error,
      na.rm = TRUE
    )
    
  } else {
    
    r_squared <- NA_real_
    rmse <- NA_real_
    mae <- NA_real_
  }
  
  summary <- data.frame(
    dataset = dataset_name,
    dataset_key = dataset_key,
    
    observed_pk_source = observed_pk_source,
    observed_pk_summary = observed_pk_summary,
    observed_auc_parameter = observed_auc_parameter,
    
    simulated_auc_start_time_h = auc_start,
    simulated_auc_end_time_h = auc_end,
    simulated_tau_h = tau_h,
    
    observed_cmax = observed_cmax,
    simulated_cmax = simulated_cmax,
    so_cmax = so_cmax,
    
    observed_auc = observed_auc,
    simulated_auc = simulated_auc,
    so_auc = so_auc,
    
    observed_profile_tmax_h = observed_profile_tmax,
    simulated_tmax_h = simulated_tmax,
    
    r_squared = r_squared,
    rmse = rmse,
    mae = mae,
    
    concentration_unit = "ug/mL",
    auc_unit = "ug*h/mL",
    
    input_status = validation$status,
    input_message = validation$message,
    
    stringsAsFactors = FALSE
  )
  
  list(
    summary = summary,
    observed = observed,
    simulated = simulated,
    comparison = comparison,
    validation = validation
  )
}


# ==============================================================================
# 10. RUN ANALYSIS FOR ALL DATASETS
# ==============================================================================

analysis_results <- imap(
  datasets,
  function(dataset_data, dataset_name) {
    
    cat("Analyzing:", dataset_name, "\n")
    
    analyze_one_dataset(
      raw_data = dataset_data,
      dataset_name = dataset_name
    )
  }
)

summary_table <- map_dfr(
  analysis_results,
  "summary"
)

# Confirm that all seven expected datasets are present.
detected_dataset_keys <- unique(summary_table$dataset_key)

missing_expected_datasets <- setdiff(
  dataset_metadata$dataset_key,
  detected_dataset_keys
)

if (length(missing_expected_datasets) > 0) {
  stop(
    "The following expected datasets were not found: ",
    paste(missing_expected_datasets, collapse = ", "),
    ". Check worksheet/CSV names."
  )
}

summary_table_rounded <- summary_table |>
  mutate(
    across(
      where(is.numeric),
      ~ round(.x, 4)
    )
  )

print(summary_table_rounded)


# ==============================================================================
# 11. CREATE DATASET CONCENTRATION-TIME PLOTS
# ==============================================================================

create_dataset_plots <- function(result, dataset_name) {
  
  observed_plot_data <- result$observed
  simulated_plot_data <- result$simulated
  
  safe_dataset_name <- str_replace_all(
    dataset_name,
    "[^A-Za-z0-9_-]+",
    "_"
  )
  
  linear_plot <- ggplot() +
    geom_ribbon(
      data = simulated_plot_data,
      aes(
        x = time,
        ymin = lower90,
        ymax = upper90
      ),
      alpha = 0.20,
      na.rm = TRUE
    ) +
    geom_line(
      data = simulated_plot_data,
      aes(
        x = time,
        y = mean,
        linetype = "Simulated mean"
      ),
      linewidth = 0.8,
      na.rm = TRUE
    ) +
    geom_errorbar(
      data = observed_plot_data |>
        filter(is.finite(sd_used), sd_used > 0),
      aes(
        x = time,
        ymin = pmax(0, mean - sd_used),
        ymax = mean + sd_used
      ),
      width = 0,
      na.rm = TRUE
    ) +
    geom_point(
      data = observed_plot_data,
      aes(
        x = time,
        y = mean,
        shape = "Observed mean"
      ),
      size = 2.3,
      na.rm = TRUE
    ) +
    labs(
      title = dataset_name,
      x = time_label,
      y = concentration_label_text,
      linetype = NULL,
      shape = NULL
    ) +
    theme_classic() +
    theme(
      legend.position = "bottom",
      plot.title = element_text(
        hjust = 0.5,
        face = "bold"
      )
    )
  
  save_plot_png(
    plot_object = linear_plot,
    filename = file.path(
      figures_folder,
      paste0(safe_dataset_name, "_linear.png")
    ),
    width = figure_width,
    height = figure_height,
    dpi = figure_dpi
  )
  
  if (isTRUE(create_semilog_plots)) {
    
    positive_observed <- observed_plot_data |>
      filter(mean > 0)
    
    positive_simulated <- simulated_plot_data |>
      filter(mean > 0)
    
    semilog_plot <- ggplot() +
      geom_ribbon(
        data = positive_simulated |>
          filter(
            is.finite(lower90),
            is.finite(upper90),
            lower90 > 0,
            upper90 > 0
          ),
        aes(
          x = time,
          ymin = lower90,
          ymax = upper90
        ),
        alpha = 0.20,
        na.rm = TRUE
      ) +
      geom_line(
        data = positive_simulated,
        aes(
          x = time,
          y = mean,
          linetype = "Simulated mean"
        ),
        linewidth = 0.8,
        na.rm = TRUE
      ) +
      geom_errorbar(
        data = positive_observed |>
          filter(is.finite(sd_used), sd_used > 0) |>
          mutate(
            lower_sd = pmax(
              .Machine$double.eps,
              mean - sd_used
            ),
            upper_sd = mean + sd_used
          ),
        aes(
          x = time,
          ymin = lower_sd,
          ymax = upper_sd
        ),
        width = 0,
        na.rm = TRUE
      ) +
      geom_point(
        data = positive_observed,
        aes(
          x = time,
          y = mean,
          shape = "Observed mean"
        ),
        size = 2.3,
        na.rm = TRUE
      ) +
      scale_y_log10() +
      labs(
        title = paste0(dataset_name, " (Semilog)"),
        x = time_label,
        y = concentration_label_text,
        linetype = NULL,
        shape = NULL
      ) +
      theme_classic() +
      theme(
        legend.position = "bottom",
        plot.title = element_text(
          hjust = 0.5,
          face = "bold"
        )
      )
    
    save_plot_png(
      plot_object = semilog_plot,
      filename = file.path(
        figures_folder,
        paste0(safe_dataset_name, "_semilog.png")
      ),
      width = figure_width,
      height = figure_height,
      dpi = figure_dpi
    )
  }
}

# Create and save concentration-time figures explicitly for every dataset.
for (dataset_name in names(analysis_results)) {
  
  cat(
    "\nCreating concentration-time figures for:",
    dataset_name,
    "\n"
  )
  
  create_dataset_plots(
    result = analysis_results[[dataset_name]],
    dataset_name = dataset_name
  )
}


# ==============================================================================
# 12. GOODNESS-OF-FIT REFERENCE LINES
# ==============================================================================

make_fold_reference_data <- function(
    lower_limit,
    upper_limit,
    inner_fold = 1.25,
    outer_fold = 2,
    number_of_points = 300
) {
  
  x_values <- 10^seq(
    log10(lower_limit),
    log10(upper_limit),
    length.out = number_of_points
  )
  
  bind_rows(
    data.frame(
      x = x_values,
      y = x_values,
      reference_line = "Identity",
      reference_id = "identity"
    ),
    data.frame(
      x = x_values,
      y = inner_fold * x_values,
      reference_line = paste0(inner_fold, "-fold"),
      reference_id = "inner_upper"
    ),
    data.frame(
      x = x_values,
      y = x_values / inner_fold,
      reference_line = paste0(inner_fold, "-fold"),
      reference_id = "inner_lower"
    ),
    data.frame(
      x = x_values,
      y = outer_fold * x_values,
      reference_line = paste0(outer_fold, "-fold"),
      reference_id = "outer_upper"
    ),
    data.frame(
      x = x_values,
      y = x_values / outer_fold,
      reference_line = paste0(outer_fold, "-fold"),
      reference_id = "outer_lower"
    )
  ) |>
    mutate(
      reference_line = factor(
        reference_line,
        levels = c(
          "Identity",
          paste0(inner_fold, "-fold"),
          paste0(outer_fold, "-fold")
        )
      )
    )
}

get_log_plot_limits <- function(observed_values, simulated_values) {
  
  positive_values <- c(observed_values, simulated_values)
  
  positive_values <- positive_values[
    is.finite(positive_values) & positive_values > 0
  ]
  
  if (length(positive_values) == 0) {
    return(NULL)
  }
  
  lower_limit <- 10^floor(log10(min(positive_values)))
  upper_limit <- 10^ceiling(log10(max(positive_values)))
  
  if (lower_limit == upper_limit) {
    lower_limit <- lower_limit / 10
    upper_limit <- upper_limit * 10
  }
  
  c(
    lower = lower_limit,
    upper = upper_limit
  )
}

add_parallel_reference_lines <- function(
    plot_object,
    lower_limit,
    upper_limit
) {
  
  reference_data <- make_fold_reference_data(
    lower_limit = lower_limit,
    upper_limit = upper_limit,
    inner_fold = gof_inner_fold,
    outer_fold = gof_outer_fold
  )
  
  plot_object +
    geom_line(
      data = reference_data,
      aes(
        x = x,
        y = y,
        linetype = reference_line,
        group = reference_id
      ),
      inherit.aes = FALSE,
      linewidth = 0.65,
      color = "black",
      lineend = "butt"
    ) +
    scale_linetype_manual(
      name = "Reference lines",
      values = setNames(
        c("solid", "dashed", "dotted"),
        c(
          "Identity",
          paste0(gof_inner_fold, "-fold"),
          paste0(gof_outer_fold, "-fold")
        )
      ),
      drop = FALSE
    ) +
    scale_x_log10(
      limits = c(lower_limit, upper_limit),
      expand = expansion(mult = c(0, 0))
    ) +
    scale_y_log10(
      limits = c(lower_limit, upper_limit),
      expand = expansion(mult = c(0, 0))
    ) +
    coord_fixed(
      ratio = 1,
      clip = "on"
    )
}


# ==============================================================================
# 13. CONCENTRATION GOODNESS-OF-FIT PLOTS
# ==============================================================================

create_concentration_gof_plot <- function(
    comparison_data,
    species_name,
    plot_title,
    output_filename
) {
  
  plot_data <- comparison_data |>
    attach_dataset_metadata() |>
    filter(
      species == species_name,
      is.finite(observed_concentration),
      is.finite(simulated_concentration),
      observed_concentration > 0,
      simulated_concentration > 0
    )
  
  if (nrow(plot_data) < 2) {
    warning(
      "The GOF plot '",
      plot_title,
      "' was not created because fewer than two positive matched pairs were available."
    )
    return(invisible(NULL))
  }
  
  plot_limits <- get_log_plot_limits(
    observed_values = plot_data$observed_concentration,
    simulated_values = plot_data$simulated_concentration
  )
  
  gof_plot <- ggplot(
    plot_data,
    aes(
      x = observed_concentration,
      y = simulated_concentration,
      color = legend_label,
      shape = legend_label
    )
  ) +
    geom_point(
      size = 2.6,
      alpha = 0.9
    ) +
    scale_color_manual(
      name = "Dataset",
      values = dataset_color_values,
      drop = TRUE
    ) +
    scale_shape_manual(
      name = "Dataset",
      values = dataset_shape_values,
      drop = TRUE
    ) +
    labs(
      title = plot_title,
      x = "Observed Concentration (μg/mL)",
      y = "Simulated Concentration (μg/mL)"
    ) +
    theme_classic() +
    theme(
      legend.position = "right",
      legend.title = element_text(face = "bold"),
      plot.title = element_text(hjust = 0.5, face = "bold")
    )
  
  gof_plot <- add_parallel_reference_lines(
    plot_object = gof_plot,
    lower_limit = plot_limits[["lower"]],
    upper_limit = plot_limits[["upper"]]
  )
  
  save_plot_png(
    plot_object = gof_plot,
    filename = output_filename,
    width = 9,
    height = 6,
    dpi = figure_dpi
  )
  
  invisible(gof_plot)
}

all_comparison_data <- map_dfr(
  analysis_results,
  "comparison"
)

if (isTRUE(create_concentration_gof_plots)) {
  
  create_concentration_gof_plot(
    comparison_data = all_comparison_data,
    species_name = "Dog",
    plot_title = "Dog Concentration Goodness-of-Fit Plot",
    output_filename = file.path(
      figures_folder,
      "GOF_Dog_Concentration.png"
    )
  )
  
  create_concentration_gof_plot(
    comparison_data = all_comparison_data,
    species_name = "Human",
    plot_title = "Human Concentration Goodness-of-Fit Plot",
    output_filename = file.path(
      figures_folder,
      "GOF_Human_Concentration.png"
    )
  )
}


# ==============================================================================
# 14. Cmax/AUC GOODNESS-OF-FIT PLOTS
# ==============================================================================

make_combined_pk_parameter_gof_plot <- function(
    summary_data,
    species_name,
    plot_title,
    output_filename
) {
  
  cmax_data <- summary_data |>
    transmute(
      dataset = dataset,
      metric = "Cmax",
      observed = observed_cmax,
      simulated = simulated_cmax
    )
  
  auc_data <- summary_data |>
    transmute(
      dataset = dataset,
      metric = "AUC",
      observed = observed_auc,
      simulated = simulated_auc
    )
  
  plot_data <- bind_rows(cmax_data, auc_data) |>
    mutate(
      so_ratio = ifelse(
        is.finite(observed) & observed != 0,
        simulated / observed,
        NA_real_
      )
    ) |>
    attach_dataset_metadata() |>
    filter(
      species == species_name,
      is.finite(observed),
      is.finite(simulated),
      observed > 0,
      simulated > 0
    ) |>
    mutate(
      metric = factor(metric, levels = c("Cmax", "AUC"))
    )
  
  if (nrow(plot_data) == 0) {
    warning(
      "The combined ",
      species_name,
      " Cmax/AUC GOF plot was not created because no valid positive pairs were available."
    )
    return(invisible(NULL))
  }
  
  plot_limits <- get_log_plot_limits(
    observed_values = plot_data$observed,
    simulated_values = plot_data$simulated
  )
  
  combined_plot <- ggplot(
    plot_data,
    aes(
      x = observed,
      y = simulated,
      color = legend_label,
      shape = metric
    )
  ) +
    geom_point(
      size = 3.2,
      alpha = 0.95
    ) +
    scale_color_manual(
      name = "Dataset",
      values = dataset_color_values,
      drop = TRUE
    ) +
    scale_shape_manual(
      name = "PK metric",
      values = c("Cmax" = 15, "AUC" = 17),
      drop = FALSE
    ) +
    labs(
      title = plot_title,
      x = "Observed PK Parameter Value",
      y = "Simulated PK Parameter Value"
    ) +
    theme_classic() +
    theme(
      legend.position = "right",
      legend.box = "vertical",
      legend.title = element_text(face = "bold"),
      plot.title = element_text(hjust = 0.5, face = "bold")
    ) +
    guides(
      color = guide_legend(
        order = 1,
        override.aes = list(shape = 16, size = 3)
      ),
      shape = guide_legend(
        order = 2,
        override.aes = list(color = "black", size = 3)
      ),
      linetype = guide_legend(order = 3)
    )
  
  combined_plot <- add_parallel_reference_lines(
    plot_object = combined_plot,
    lower_limit = plot_limits[["lower"]],
    upper_limit = plot_limits[["upper"]]
  )
  
  save_plot_png(
    plot_object = combined_plot,
    filename = output_filename,
    width = 9,
    height = 6,
    dpi = figure_dpi
  )
  
  invisible(list(
    plot = combined_plot,
    data = plot_data
  ))
}

pk_gof_results <- list()

if (isTRUE(create_pk_parameter_gof_plot)) {
  
  pk_gof_results$Dog_Combined <- make_combined_pk_parameter_gof_plot(
    summary_data = summary_table,
    species_name = "Dog",
    plot_title = "Dog Cmax and AUC Goodness-of-Fit Plot",
    output_filename = file.path(
      figures_folder,
      "GOF_Dog_Cmax_AUC_Combined.png"
    )
  )
  
  pk_gof_results$Human_Combined <- make_combined_pk_parameter_gof_plot(
    summary_data = summary_table,
    species_name = "Human",
    plot_title = "Human Cmax and AUC Goodness-of-Fit Plot",
    output_filename = file.path(
      figures_folder,
      "GOF_Human_Cmax_AUC_Combined.png"
    )
  )
}

pk_parameter_gof_data <- map_dfr(
  pk_gof_results,
  function(result_object) {
    
    if (is.null(result_object)) {
      return(data.frame())
    }
    
    result_object$data |>
      select(
        dataset,
        dataset_key,
        species,
        legend_label,
        metric,
        observed,
        simulated,
        so_ratio
      )
  }
)


# ==============================================================================
# 15. EXPORT SUMMARY CSV
# ==============================================================================

write.csv(
  summary_table_rounded,
  file = output_csv,
  row.names = FALSE,
  na = ""
)


# ==============================================================================
# 16. EXPORT EXCEL WORKBOOK
# ==============================================================================

workbook <- createWorkbook()

header_style <- createStyle(
  fontColour = "#FFFFFF",
  fgFill = "#1F4E78",
  textDecoration = "bold",
  halign = "center",
  valign = "center",
  wrapText = TRUE,
  border = "Bottom"
)

subheader_style <- createStyle(
  fgFill = "#D9EAF7",
  textDecoration = "bold",
  halign = "center",
  valign = "center",
  wrapText = TRUE
)

numeric_style <- createStyle(
  numFmt = "0.0000"
)

# Full PK summary
addWorksheet(workbook, "PK_Summary")

writeData(
  workbook,
  sheet = "PK_Summary",
  x = summary_table_rounded,
  headerStyle = header_style
)

freezePane(
  workbook,
  sheet = "PK_Summary",
  firstRow = TRUE
)

setColWidths(
  workbook,
  sheet = "PK_Summary",
  cols = 1:ncol(summary_table_rounded),
  widths = "auto"
)

addStyle(
  workbook,
  sheet = "PK_Summary",
  style = numeric_style,
  rows = 2:(nrow(summary_table_rounded) + 1),
  cols = which(
    vapply(
      summary_table_rounded,
      is.numeric,
      FUN.VALUE = logical(1)
    )
  ),
  gridExpand = TRUE
)

# Manuscript-focused summary table
manuscript_table <- summary_table_rounded |>
  select(
    dataset,
    observed_pk_source,
    observed_pk_summary,
    observed_auc_parameter,
    observed_cmax,
    simulated_cmax,
    so_cmax,
    observed_auc,
    simulated_auc,
    so_auc,
    r_squared,
    rmse,
    mae
  )

addWorksheet(workbook, "Manuscript_Table")

writeData(
  workbook,
  sheet = "Manuscript_Table",
  x = manuscript_table,
  headerStyle = header_style
)

freezePane(
  workbook,
  sheet = "Manuscript_Table",
  firstRow = TRUE
)

setColWidths(
  workbook,
  sheet = "Manuscript_Table",
  cols = 1:ncol(manuscript_table),
  widths = "auto"
)

# Concentration GOF matched data
addWorksheet(workbook, "GOF_Concentrations")

writeData(
  workbook,
  sheet = "GOF_Concentrations",
  x = all_comparison_data,
  headerStyle = header_style
)

freezePane(
  workbook,
  sheet = "GOF_Concentrations",
  firstRow = TRUE
)

setColWidths(
  workbook,
  sheet = "GOF_Concentrations",
  cols = 1:ncol(all_comparison_data),
  widths = "auto"
)

# Cmax/AUC GOF data
addWorksheet(workbook, "GOF_PK_Parameters")

writeData(
  workbook,
  sheet = "GOF_PK_Parameters",
  x = pk_parameter_gof_data,
  headerStyle = header_style
)

freezePane(
  workbook,
  sheet = "GOF_PK_Parameters",
  firstRow = TRUE
)

setColWidths(
  workbook,
  sheet = "GOF_PK_Parameters",
  cols = 1:ncol(pk_parameter_gof_data),
  widths = "auto"
)

# Notes
notes <- data.frame(
  Item = c(
    "Observed concentration data",
    "Observed variability",
    "Simulated variability",
    "Observed Cmax/AUC",
    "Simulated Cmax/AUC",
    "Dog IV Cmax",
    "Dog IV simulated AUC",
    "Dog PO simulated AUC",
    "Human single-dose simulated AUC",
    "Human steady-state simulated AUC",
    "S/O ratio",
    "R2",
    "RMSE and MAE",
    "GOF reference lines"
  ),
  Definition = c(
    "Digitized observed mean concentration-time profiles are read from the input workbook and are used for concentration-time comparisons and GOF statistics.",
    "Observed SD is used only for concentration-time error bars when available. Zero or missing SD values are treated as unavailable.",
    "Simulated L90 and U90 are used only for the GastroPlus population prediction interval ribbons on concentration-time plots.",
    "Observed Cmax and AUC values used for S/O calculations are taken directly from the source publications: Zhu et al. (2024), Papadopoulos et al. (2020), and Fujiwara et al. (2018).",
    "Simulated Cmax is obtained from the simulated population-mean profile, and simulated AUC is calculated from the simulated population-mean profile using the linear trapezoidal method.",
    "Dog IV Cmax is excluded from S/O comparison because the source-reported IV Cmax is based on post-dose sampling and is not directly comparable with the instantaneous IV-bolus concentration at time 0 in the simulation.",
    "Dog IV simulated AUC is integrated from 0.083 to 48 h to avoid the instantaneous IV-bolus concentration at time 0.",
    "Dog PO simulated AUC is integrated from 0 to 48 h.",
    "Human fasted and fed single-dose simulated AUC is integrated from 0 to 24 h.",
    "Human steady-state simulated AUC is integrated from 336 to 360 h and is compared with the literature-reported 24-h steady-state AUC.",
    "Calculated as simulated PK parameter divided by the corresponding literature-reported observed PK parameter.",
    "Calculated as the squared Pearson correlation between digitized observed concentrations and simulated concentrations interpolated to the observed sampling times.",
    "Calculated using digitized observed concentrations and simulated concentrations interpolated to the observed sampling times.",
    "Identity, 1.25-fold, and 2-fold limits are displayed on log-log GOF axes."
  ),
  stringsAsFactors = FALSE
)


addWorksheet(workbook, "Notes")

writeData(
  workbook,
  sheet = "Notes",
  x = notes,
  headerStyle = header_style
)

setColWidths(
  workbook,
  sheet = "Notes",
  cols = 1,
  widths = 28
)

setColWidths(
  workbook,
  sheet = "Notes",
  cols = 2,
  widths = 100
)

wrap_style <- createStyle(
  wrapText = TRUE,
  valign = "top"
)

addStyle(
  workbook,
  sheet = "Notes",
  style = wrap_style,
  rows = 2:(nrow(notes) + 1),
  cols = 1:2,
  gridExpand = TRUE
)

# Dataset-specific observed, simulated, and GOF sheets
for (dataset_name in names(analysis_results)) {
  
  result <- analysis_results[[dataset_name]]
  
  safe_sheet_prefix <- str_sub(
    str_replace_all(
      dataset_name,
      "[:\\\\/?*\\[\\]]",
      "_"
    ),
    1,
    20
  )
  
  comparison_sheet <- paste0(safe_sheet_prefix, "_GOF")
  observed_sheet <- paste0(safe_sheet_prefix, "_Obs")
  simulated_sheet <- paste0(safe_sheet_prefix, "_Sim")
  
  addWorksheet(workbook, comparison_sheet)
  writeData(
    workbook,
    sheet = comparison_sheet,
    x = result$comparison,
    headerStyle = subheader_style
  )
  setColWidths(
    workbook,
    sheet = comparison_sheet,
    cols = 1:ncol(result$comparison),
    widths = "auto"
  )
  
  addWorksheet(workbook, observed_sheet)
  writeData(
    workbook,
    sheet = observed_sheet,
    x = result$observed,
    headerStyle = subheader_style
  )
  setColWidths(
    workbook,
    sheet = observed_sheet,
    cols = 1:ncol(result$observed),
    widths = "auto"
  )
  
  addWorksheet(workbook, simulated_sheet)
  writeData(
    workbook,
    sheet = simulated_sheet,
    x = result$simulated,
    headerStyle = subheader_style
  )
  setColWidths(
    workbook,
    sheet = simulated_sheet,
    cols = 1:ncol(result$simulated),
    widths = "auto"
  )
}

saveWorkbook(
  workbook,
  file = output_excel,
  overwrite = TRUE
)


# ==============================================================================
# 17. VERIFY FIGURE OUTPUTS
# ==============================================================================

saved_figure_files <- list.files(
  path = figures_folder,
  pattern = "\\.png$",
  full.names = TRUE,
  ignore.case = TRUE
)

cat(
  "\nNumber of PNG figures saved:",
  length(saved_figure_files),
  "\n"
)

if (length(saved_figure_files) == 0) {
  stop(
    "The analysis completed, but no PNG figures were found in:\n",
    figures_folder,
    "\nCheck the plotting messages above for the first save failure."
  )
}

cat(
  "Saved PNG files:\n",
  paste(
    normalizePath(
      saved_figure_files,
      winslash = "/",
      mustWork = FALSE
    ),
    collapse = "\n"
  ),
  "\n\n"
)


# ==============================================================================
# 18. COMPLETION MESSAGE
# ==============================================================================

cat("\n============================================================\n")
cat("PBPK analysis completed successfully.\n")
cat("============================================================\n")
cat("Summary CSV:\n", normalizePath(output_csv, winslash = "/"), "\n\n")
cat("Results Excel:\n", normalizePath(output_excel, winslash = "/"), "\n\n")
cat("Figures folder:\n", normalizePath(figures_folder, winslash = "/"), "\n")
cat("============================================================\n")
