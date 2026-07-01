suppressPackageStartupMessages({
  library(dplyr)
  library(fmsb)
  library(ggplot2)
  library(gridExtra)
  library(JMbayes2)
  library(knitr)
  library(nlme)
  library(openxlsx)
  library(scales)
  library(survival)
  library(survminer)
  library(tidyr)
})

set.seed(20260504)

input_data_file <- "data_L5_eGFR_Cr_Cys_Trajectory.csv"

output_tables_dir <- "outputs/tables"
output_figures_dir <- "outputs/figures"
output_reports_dir <- "outputs/reports"
output_models_dir <- "outputs/models"
logs_dir <- "logs"

dir.create(output_tables_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(output_figures_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(output_reports_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(output_models_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(logs_dir, recursive = TRUE, showWarnings = FALSE)

report_file <- file.path(output_reports_dir, "JM_Analysis_Full_Report.xlsx")
sample_flow_file <- file.path(logs_dir, "sample_flow.txt")
session_info_file <- file.path(logs_dir, "sessionInfo.txt")

table1_file <- file.path(output_tables_dir, "table1_survival.csv")
table2_file <- file.path(output_tables_dir, "table2_longitudinal.csv")
jm_summary_file <- file.path(output_tables_dir, "jm_model_summary.txt")

model_files <- list(
  fm1_final = file.path(output_models_dir, "fm1_final.rds"),
  surv_fit_opt = file.path(output_models_dir, "surv_fit_opt.rds"),
  jm_model_final = file.path(output_models_dir, "jm_model_final.rds"),
  mydata_long_jm = file.path(output_models_dir, "mydata_long_jm.rds"),
  mydata_surv_jm = file.path(output_models_dir, "mydata_surv_jm.rds")
)

figure_files <- list(
  landmark_1yr = file.path(output_figures_dir, "fig1_landmark_1yr.png"),
  landmark_2yr = file.path(output_figures_dir, "fig1_landmark_2yr.png"),
  radar = file.path(output_figures_dir, "fig2_radar.png"),
  jm_forest = file.path(output_figures_dir, "fig3_jm_forest.png"),
  dynamic = file.path(output_figures_dir, "fig4_dynamic_prediction.png"),
  lagtime = file.path(output_figures_dir, "fig5_lagtime.png")
)

cat("Setup complete.\n")

