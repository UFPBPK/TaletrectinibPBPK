# TaletrectinibPBPK

## A Physiologically Based Pharmacokinetic Model of the ROS1/NTRK Inhibitor Taletrectinib in Dogs and Humans

Wu PY, Wang L, Lin Z. (2026). A physiologically based pharmacokinetic model of the ROS1/NTRK inhibitor taletrectinib in dogs and humans. Under review.

## Overview

This repository contains PBPK models, datasets, and R scripts for taletrectinib in dogs and humans.

## Repository Contents

### Dog PBPK Model

- `Dog_10kg` – dog physiology file used for PBPK simulations.
- `Zhu et al. (2024) Dogs_IV_10mg.ipd` – dog IV dataset used for model development.
- `Zhu et al. (2024) Dogs_PO_50mg.opd` – dog PO dataset used for oral absorption calibration.
- `Taletrectinib Dog PBPK.mdb` – GastroPlus PBPK model file for dogs.

### Human PBPK Model

- `HumAmeMalHlthy50YO_89.02kg_28.86BMI` – human physiology file used for model development and evaluation.
- `HumJpMalHlthy51YO_58.41kg_21.97BMI` – Japanese human physiology file used for steady-state model evaluation.
- `Papadopoulos et al. 2020 PO 400 fasted.opd` – 400-mg fasted dataset used for model development.
- `Papadopoulos et al. 2020 PO 400 fed.opd` – 400-mg fed dataset used for fed-condition model evaluation.
- `Fujiwara et al. 2018 PO 400mg.opd` – 400-mg once-daily steady-state evaluation dataset.
- `Fujiwara et al. 2018 PO 600mg.opd` – 600-mg once-daily steady-state evaluation dataset.
- `Fujiwara et al. 2018 PO 800mg.opd` – 800-mg once-daily steady-state evaluation dataset.
- `Taletrectinib Human PBPK.mdb` – GastroPlus PBPK model file for humans.

### Compound Information

- `Structure2D_COMPOUND_CID_72202474` – 2D chemical structure file for taletrectinib.

### Goodness-of-Fit Analysis

- `Taletrectinib_GOF_fin.R` – R script for PK parameter calculations, simulated-to-observed ratios, GOF metrics, and figures.
- `Taletrectinib_PBPK_data.xlsx` – Observed and simulated concentration–time data for seven dosing conditions.

### Morris Global Sensitivity Analysis

- `Taletrectinib_Human_Morris_GSA_fin.R` – R script for Morris GSA of the human PBPK model following a single oral dose of 400 mg under fasted conditions.
- `Taletrectinib Human PBPK.gpproject` – GastroPlus 10.2 project file for the Morris GSA.
- `total_exposure_morris.csv` – Morris sensitivity indices for AUC0-t.
- `cmax_morris.csv` – Morris sensitivity indices for Cmax.

The analysis evaluates four parameters using 20 trajectories and 25 grid levels (100 simulations), with tissue partition coefficients recalculated. The script is adapted from the [Simulations Plus Morris GSA tutorial](https://gastroplus.slp-software.com/orchestrator/working-version/perform-global-sensitivity-analysis-using-morris-m).

## Running the R Scripts

- **GOF:** Set the workbook path and run the script. Required R packages: `readxl`, `dplyr`, `purrr`, `tidyr`, `ggplot2`, `openxlsx`, and `stringr`.
- **Morris GSA:** Set the GastroPlus project path and verify the simulation name. Requires licensed GastroPlus 10.2, `gastroPlusAPI`, and the R packages `tidyverse`, `sensitivity`, `plotly`, `corrplot`, `rstudioapi`, and `cli`.

## Software

- GastroPlus v9.9 – PBPK model development and simulation
- GastroPlus v10.2 and `gastroPlusAPI` – Morris global sensitivity analysis
- ADMET Predictor v11.2.0.0 – prediction of selected model parameters
- WebPlotDigitizer v5.2 – digitization of published pharmacokinetic data
- R v4.3.2 and RStudio v2026.8.0.187 – model evaluation and statistical analyses
