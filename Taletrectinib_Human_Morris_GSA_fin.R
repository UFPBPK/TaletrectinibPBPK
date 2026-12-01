# ==============================================================================
# TALETRECTINIB PBPK MORRIS GLOBAL SENSITIVITY ANALYSIS
# ==============================================================================
# Purpose
#   Perform Morris global sensitivity analysis (GSA) for the human
#   taletrectinib PBPK model following a single oral dose of 400 mg
#   under fasted conditions using GastroPlus 10.2 through its R API.
#
# Reference
#   This script is adapted from the tutorial provided by
#   Simulations Plus, Inc.
#   URL: https://gastroplus.slp-software.com/orchestrator/working-version/perform-global-sensitivity-analysis-using-morris-m
#
# Main outputs
#   - Morris design matrix
#   - Mean of elementary effects (mu)
#   - Mean of absolute elementary effects (mu.star)
#   - Standard deviation of elementary effects (sigma)
#   - Standard error of mu.star
#   - Morris sensitivity analysis plots for AUC0-t and Cmax
#   - CSV summaries of sensitivity analysis results
#
# Analysis settings
#   Input parameters:
#     1. Solubility
#     2. Effective permeability (Peff)
#     3. Fraction unbound in plasma (fup)
#     4. Blood-to-plasma concentration ratio (B/P)
#
#   Number of trajectories: 20
#   Number of grid levels: 25
#   Number of simulations: 100
#
#   Input parameters are scaled to [0, 1] when calculating
#   elementary effects. Tissue partition coefficients are
#   recalculated during the sensitivity analysis.
#
#   Output variables:
#     total_exposure: AUC0-t
#     cmax: Cmax
#
# Model information
#   The Morris analysis is performed in GastroPlus 10.2, whereas
#   the PBPK models presented in the manuscript were developed
#   in GastroPlus 9.9. The sensitivity analysis is used to assess
#   the relative influence of input parameters on systemic exposure.
#
# Required inputs
#   - Human taletrectinib GastroPlus project file (.gpproject)
#   - GastroPlus 10.2 and its R API (gastroPlusAPI)
#
# Particle radius and CYP3A4 kinetic scaling ratios are evaluated
# separately using one-at-a-time sensitivity analysis.
# ==============================================================================


# 1. Configure required packages
library(tidyverse)
library(gastroPlusAPI)

library(plotly)
library(corrplot)
library(sensitivity)

# 2. Set working directory

if (rstudioapi::isAvailable()) {
  current_working_directory <- dirname(
    rstudioapi::getSourceEditorContext()$path
  )

  setwd(current_working_directory)
}

getwd()


# 3. Start GPX service

try(gpx_service$kill(), silent = TRUE)
gpx_service <- start_service(verbose = FALSE)
gpx_service$is_alive()


# 4.1 Set input information
# Replace with the path to your GastroPlus project file (.gpproject)
project_path <- "path/to/Taletrectinib Human PBPK GSA.gpproject"
simulation_name <- "Papadopoulos et al. 2020 PO 400 fasted Simulation"
run_name <- "Taletrectinib_Human_Morris_GSA"

open_project(project_path)

# Create the PSA run
create_run(run_name, RunType$ParameterSensitivityAnalysis)

# Add the simulation
add_simulations_to_run(run_name, c(simulation_name))

# Confirm the assigned simulation
get_simulations_in_run(run_name)


# 4.2 Input Parameter Selection
#
# Retrieve solubility and Peff values, units and full paths from the API
# For fup and B/P, use model baselines and resolve the physiology-specific
# paths for the Papadopoulos simulation

query_row <- function(nm) {
  vi <- get_variable_information(
    run_name = run_name,
    simulation_name = simulation_name,
    variable_names = nm
  ) %>% unnest(cols = variable_value)
  vi[1, ]
}

segment_containing <- function(path, needle) {
  segs <- strsplit(path, "|", fixed = TRUE)[[1]]
  hit <- grep(needle, segs, value = TRUE, fixed = TRUE)
  if (length(hit) == 0) NA_character_ else hit[1]
}

row_sol <- query_row("Solubility")
row_peff <- query_row("Source Permeability | Human")
row_bp <- query_row("Blood Plasma Concentration Ratio")
row_efup <- query_row("Experimental Fraction Unbound Plasma")
row_si <- query_row("Small Intestine Length")

fuji_name <- sub(
  "^pharma::PhysiologicalProperties-", "",
  segment_containing(row_bp$variable_name, "Fujiwara")
)
papa_name <- sub(
  "^AnimalName-", "",
  segment_containing(row_si$variable_name, "AnimalName-")
)
stopifnot(!is.na(fuji_name), !is.na(papa_name))

path_bp <- gsub(fuji_name, papa_name, row_bp$variable_name, fixed = TRUE)
path_efup <- gsub(fuji_name, papa_name, row_efup$variable_name, fixed = TRUE)

psa_parameters_df <- tibble(
  variable_name = c(
    "Solubility",
    "Source Permeability | Human",
    "Fraction Unbound",
    "Blood Plasma Concentration Ratio"
  ),
  full_path = c(
    row_sol$variable_name,
    row_peff$variable_name,
    path_efup,
    path_bp
  ),
  baseline_value = c(
    row_sol$value,
    row_peff$value,
    0.05,
    1.4
  ),
  unit = c(
    row_sol$unit,
    row_peff$unit,
    "",
    ""
  ),
  scalar_type = c(
    row_sol$scalar_type,
    row_peff$scalar_type,
    "Unitless",
    "Unitless"
  )
) %>%
  mutate(
    lower_bound = case_when(
      variable_name == "Solubility" ~ 0.5 * baseline_value,
      variable_name == "Source Permeability | Human" ~ 0.5 * baseline_value,
      variable_name == "Fraction Unbound" ~ 0.04,
      variable_name == "Blood Plasma Concentration Ratio" ~ 1.3
    ),
    upper_bound = case_when(
      variable_name == "Solubility" ~ 2 * baseline_value,
      variable_name == "Source Permeability | Human" ~ 2 * baseline_value,
      variable_name == "Fraction Unbound" ~ 0.07,
      variable_name == "Blood Plasma Concentration Ratio" ~ 1.4
    )
  )

# Export input parameter settings.
write.csv(
  psa_parameters_df,
  "Morris_Input_Parameters.csv",
  row.names = FALSE
)

# Check that parameter paths, baseline values and bounds are available
stopifnot(
  !any(is.na(psa_parameters_df$full_path)),
  !any(is.na(psa_parameters_df$baseline_value)),
  !any(is.na(psa_parameters_df$lower_bound)),
  !any(is.na(psa_parameters_df$upper_bound))
)

print(psa_parameters_df %>%
        select(variable_name, baseline_value, lower_bound, upper_bound,
               unit, scalar_type))

# A variable_information-shaped table: short factor labels in
# input_variable_name, full paths in variable_name
variable_information <- psa_parameters_df %>%
  transmute(
    input_variable_name = variable_name,
    variable_name = full_path,
    value = baseline_value,
    unit = unit,
    scalar_type = scalar_type
  )

# Morris design settings

# Number of trajectories; each provides one elementary effect per parameter
num_of_repetition_per_factor <- 20

# Number of grid levels between each parameter's lower and upper bounds
num_of_levels <- 25


# 4.3 Output Selection

# Select outputs for sensitivity analysis.
output_variables <- c(
  "total_exposure",  # AUC0-t
  "cmax"             # Cmax
)

cli::cli_alert_info("Specified input information is as follows")

glimpse(variable_information)


# 5. Generate Morris Design Matrix

# Morris method will generate the design matrix
morris_results <- morris(
  model = NULL,  # Generate inputs only; GPX will evaluate the model
  factors = psa_parameters_df$variable_name,
  r = num_of_repetition_per_factor,  # of trajectories
  design = list(
    type = "oat",
    levels = num_of_levels,
    grid.jump = floor(num_of_levels / 2)  # Grid intervals crossed per parameter change
  ),
  binf = psa_parameters_df$lower_bound,  # Lower bound for each parameter
  bsup = psa_parameters_df$upper_bound,  # Upper bound for each parameter
  scale = TRUE  # Scale inputs to [0, 1] when computing elementary effects
)

# Extract the design in original parameter units.
design_matrix <- as_tibble(morris_results$X)

# Save the Morris design for reproducibility.
write.csv(
  design_matrix,
  "Morris_Design_Matrix.csv",
  row.names = FALSE
)

saveRDS(
  morris_results,
  "Morris_Design.rds"
)

# Determine the number of user-defined simulations.
number_of_user_defined_simulations <- nrow(design_matrix)

cli::cli_alert_info(
  "{number_of_user_defined_simulations} simulations will be executed as part of the PSA run in GPX to determine the elementary effects of input variables on output variable"
)


# 6. Run the simulations in GPX

#Setup PSA Parameters List
psa_parameter_list <- list()
count = 1

# Build one PSA parameter object for each selected input
# variable_name is the FULL path.
for (i in seq_len(nrow(psa_parameters_df))) {

  input_info <- psa_parameters_df[i, ]
  var <- input_info$variable_name

  scalar_values_list <- list()

  # Extract this parameter's values in Morris design row order
  design_matrix_variable_values <- design_matrix %>%
    pull(var)

  # Attach the parameter unit to each sampled value
  j = 1

  for (value in design_matrix_variable_values) {
    scalar_value <- ScalarValue$new(value, input_info$unit)
    scalar_values_list[[j]] <- scalar_value
    j = j + 1
  }

  psa_parameter_list[[count]] <- PSAParameter$new(
    variable_name = input_info$full_path,
    baseline_value = input_info$baseline_value,
    unit = input_info$unit,
    scalar_type = input_info$scalar_type,
    number_of_tests = number_of_user_defined_simulations,
    user_defined_values = scalar_values_list
  )

  count = count + 1
}


# Configure PSA settings
# update_Kp = TRUE so fup and B/P (Kp-mediated) are live.
psa_setting <- PSASetting$new(
  analysis_mode = ParameterSensitivityAnalysisMode$UserDefined,
  simulate_baseline = FALSE,  # Do not add a separate baseline simulation.
  update_Kp = TRUE,           # Recompute tissue partition coefficients.
  number_of_user_defined_simulations = number_of_user_defined_simulations
)


# Create PSA configuration
PSA_configuration <- PSAConfiguration$new(
  PSA_Setting = psa_setting,
  PSA_Parameters = psa_parameter_list
)


# Create run configuration
run_configuration <- RunConfiguration$new(
  PSA_Configuration = PSA_configuration
)


# Configure the run using full variable paths
configure_run(
  run_name,
  run_configuration,
  use_full_variable_name = TRUE
)


# Execute the run
if (!isTRUE(rstudioapi::showQuestion(
  "Run GPX simulations", "Start simulations now?", "Run", "Cancel"
))) stop("Simulation cancelled.", call. = FALSE)

execute_run(run_name)


# 7. Compile Run Output for analysis
# Retrieve summary output for each iteration. Exclude incomplete trajectories
# before calculating elementary effects

simulation_keys <- get_simulation_keys(run_name)
keys <- unlist(simulation_keys$simulation_iteration_key_name)

# Per-key output check: which iterations produced summary output?
has_output <- logical(length(keys))
for (i in seq_along(keys)) {
  has_output[i] <- tryCatch(
    {
      get_summary_output(run_name, keys[i])
      TRUE
    },
    error = function(e) FALSE
  )
}
cat("Iterations with summary output:", sum(has_output), "of", length(keys), "\n")
if (sum(has_output) == 0) {
  stop("No iteration produced summary output; do not continue to ",
       "Section 8. Report this line and the run name.", call. = FALSE)
}

good_keys <- keys[has_output]

summary_list <- list()
for (i in seq_along(good_keys)) {
  s <- get_summary_output(run_name, good_keys[i])
  s$simulation_iteration_key <- good_keys[i]
  summary_list[[i]] <- s
}
summary_output <- bind_rows(summary_list)

summary_output_variable_names <- colnames(summary_output)

# GPX 10.2 may return empty iteration records for full variable paths
# Recover sampled parameter values from simulation iteration keys
num_pat <- "([0-9]+\\.?[0-9]*(?:[eE][+-]?[0-9]+)?)"
grab <- function(keys, label_pattern) {
  m <- stringr::str_match(keys, label_pattern)
  as.numeric(m[, 2])
}
labels <- psa_parameters_df$variable_name
parsed_values <- tibble(
  simulation_iteration_key = good_keys,
  `Solubility value` = grab(
    good_keys, paste0("Solubility: ", num_pat)),
  `Source Permeability | Human value` = grab(
    good_keys, paste0("\\| Human: ", num_pat)),
  `Fraction Unbound value` = grab(
    good_keys, paste0("Experimental Fraction Unbound Plasma: ", num_pat)),
  `Blood Plasma Concentration Ratio value` = grab(
    good_keys, paste0("Blood Plasma Concentration Ratio: ", num_pat))
)
if (anyNA(parsed_values)) {
  stop("Key parsing failed for at least one iteration; report this ",
       "and one full key string.", call. = FALSE)
}

#Merge the parsed values with the summary output
input_output_merged <- dplyr::full_join(
  parsed_values,
  summary_output,
  by = "simulation_iteration_key"
) %>%
  unnest(
    cols = all_of(summary_output_variable_names),
    names_sep = " "
  )

glimpse(input_output_merged)

# Create the folder for result tables and plots.
output_directory <- file.path("results", run_name)
dir.create(output_directory, recursive = TRUE, showWarnings = FALSE)

# 8. Get Morris sensitivity analysis results

# Drop the Morris trajectories that contain a failed iteration. Key
# order from get_simulation_keys matches design order (as in the
# official tutorial), so the FALSE positions in has_output are the
# failed design rows. Each trajectory has k + 1 = 5 consecutive rows
k <- nrow(psa_parameters_df)
block <- k + 1

failed_rows <- which(!has_output)
bad_traj <- unique(ceiling(failed_rows / block))
keep_traj <- setdiff(seq_len(nrow(design_matrix) / block), bad_traj)
keep_design_rows <- which(ceiling(seq_len(nrow(design_matrix)) / block) %in% keep_traj)
good_design_rows <- setdiff(seq_len(nrow(design_matrix)), failed_rows)

# input_output_merged rows are the good iterations in design order;
# keep only the rows that belong to complete trajectories
merged_keep <- input_output_merged[good_design_rows %in% keep_design_rows, ]

# Sanity check: the sampled values in merged_keep must match the design
# values at the kept positions (this validates the key-order assumption)
value_cols <- paste0(psa_parameters_df$variable_name, " value")
design_vals <- as.matrix(design_matrix[keep_design_rows, ])
merged_vals <- as.matrix(merged_keep %>% select(all_of(value_cols)))
colnames(merged_vals) <- colnames(design_vals)
max_rel_diff <- max(abs(design_vals - merged_vals) / abs(design_vals))
if (!is.finite(max_rel_diff) || max_rel_diff > 0.01) {
  stop("Sampled values do not match the Morris design within 1%.",
       call. = FALSE)
}

# Restrict the Morris design to complete trajectories
morris_base <- morris_results
morris_base$X <- design_vals
morris_base$r <- length(keep_traj)

# Store results for both outputs
morris_summary <- list()
morris_plots <- list()

# Analyze each output using the same simulation results
for (output_variable in output_variables) {

  # Extract the output values from merged_keep (complete trajectories only)
  if (output_variable %in% colnames(merged_keep)) {
    output_values <- merged_keep %>%
      pull(output_variable)
  } else {
    column_of_interest <- paste(output_variable, "value", sep = " ")

    output_values <- merged_keep %>%
      pull(column_of_interest)
  }

  if (
    !is.numeric(output_values) ||
    length(output_values) != nrow(merged_keep) ||
    any(!is.finite(output_values))
  ) stop("Output values are incomplete or invalid.", call. = FALSE)

  # Calculate elementary effects without rerunning GPX
  # Use a separate Morris object for each output
  morris_told <- tell(morris_base, output_values)

  mu <- apply(morris_told$ee, 2, mean)
  mu.star <- apply(morris_told$ee, 2, function(x) mean(abs(x)))
  sigma <- apply(morris_told$ee, 2, sd)

  # Estimate the SE of mu.star across trajectories; no bootstrap is performed
  mu.star.se <- apply(
    morris_told$ee, 2,
    function(x) sd(abs(x)) / sqrt(length(x))
  )

  df <- data.frame(
    mu.star = mu.star,
    sigma = sigma,
    mu = mu,
    mu.star.se = mu.star.se,
    factors = colnames(morris_told$ee)
  )

  morris_summary[[output_variable]] <- df

  # Determine annotation coordinates
  x_range <- range(df$mu.star, na.rm = TRUE)
  y_range <- range(df$sigma, na.rm = TRUE)
  max_coord <- max(c(x_range[2], y_range[2]))

  # Reference-line settings
  ratio_slopes <- c(0.1, 0.5, 1)
  ratio_colors <- c("grey60", "grey50", "grey40")
  ratio_linetypes <- c("dotted", "dashed", "solid")
  ratio_sizes <- c(0.8, 0.8, 0.9)

  # Generate Morris plot
  morris_plots[[output_variable]] <-
    ggplot(df, aes(x = mu.star, y = sigma)) +
    geom_point(
      aes(fill = factors),
      shape = 21,
      size = 4,
      alpha = 0.8,
      stroke = 0.8,
      color = "white"
    ) +

    # Error bars
    # Horizontal bars show mu.star +/- one standard error
    geom_errorbarh(
      aes(
        xmin = pmax(0, mu.star - mu.star.se),
        xmax = mu.star + mu.star.se
      ),
      height = max(df$sigma) * 0.015,
      color = "grey30",
      alpha = 7 / 10,
      size = 0.5
    ) +

    # Add reference lines
    imap(
      ratio_slopes,
      ~ geom_abline(
        slope = .x,
        intercept = 0,
        color = ratio_colors[.y],
        linetype = ratio_linetypes[.y],
        size = ratio_sizes[.y],
        alpha = 0.8
      )
    ) +

    scale_fill_discrete(name = "Variable name") +
    {
      x_positions <- max_coord * c(0.85, 0.75, 0.65)
      y_positions <- x_positions * ratio_slopes +
        max_coord * c(0.02, 0.03, 0.04)

      angles <- c(atan(0.1) * 180 / pi, atan(0.5) * 180 / pi, 45)
      labels <- paste0("σ/μ* = ", ratio_slopes)

      imap(
        ratio_slopes,
        ~ annotate(
          "text",
          x = x_positions[.y],
          y = y_positions[.y],
          label = labels[.y],
          color = ratio_colors[.y],
          fontface = "bold",
          size = 3.2,
          angle = angles[.y],
          hjust = 0.5
        )
      )
    } +

    # Labels and styling
    labs(
      title = paste("Morris Sensitivity Analysis:", output_variable),
      subtitle = "Reference lines show σ/μ* ratios • Higher ratios indicate nonlinearity and/or interactions",
      x = "μ* (Mean of |Elementary Effects|)",
      y = "σ (Standard Deviation of Elementary Effects)",
      caption = "Dotted: σ/μ* = 0.1 • Dashed: σ/μ* = 0.5 • Solid: σ/μ* = 1"
    ) +
    theme_minimal() +
    theme(
      plot.title = element_text(size = 16, face = "bold", hjust = 0.5),
      plot.subtitle = element_text(size = 11, hjust = 0.5, color = "grey40"),
      plot.caption = element_text(size = 9, hjust = 0.5, color = "grey50"),
      axis.title = element_text(size = 12, face = "bold"),
      axis.text = element_text(size = 10),
      panel.grid.minor = element_blank(),
      panel.grid.major = element_line(color = "grey90", size = 0.3),
      legend.position = "right",
      legend.title = element_text(size = 10, face = "bold"),
      legend.text = element_text(size = 9),
      legend.box = "vertical",
      aspect.ratio = 1
    ) +

    # Set equal axis limits
    coord_cartesian(
      xlim = c(0, max_coord * 1.05),
      ylim = c(0, max_coord * 1.05)
    )

  # Display each plot when running the loop
  print(morris_plots[[output_variable]])

  # Export the result table and plot for each output
  write.csv(
    morris_summary[[output_variable]],
    file.path(output_directory, paste0(output_variable, "_morris.csv")),
    row.names = FALSE
  )

  ggsave(
    file.path(output_directory, paste0(output_variable, "_morris.png")),
    plot = morris_plots[[output_variable]],
    width = 10, height = 6, units = "in", dpi = 300
  )

  ggsave(
    file.path(output_directory, paste0(output_variable, "_morris.pdf")),
    plot = morris_plots[[output_variable]],
    width = 10, height = 6, units = "in", device = cairo_pdf
  )
}

# Optional cleanup after verifying exported results
# delete_run(run_name)
# gpx_service$kill()