save_ggsurvplot_png <- function(plot_obj, filename, width = 2400, height = 1800, res = 300) {
  png(filename, width = width, height = height, res = res)
  on.exit(dev.off(), add = TRUE)
  print(plot_obj)
}

save_ggsurvplot_png(p_lm1, figure_files$landmark_1yr)
save_ggsurvplot_png(p_lm2, figure_files$landmark_2yr)

ggsave(figure_files$jm_forest, p_combined, width = 10, height = 5, dpi = 300)
ggsave(figure_files$dynamic, p_dynamic_final, width = 8, height = 6, dpi = 300)
ggsave(figure_files$lagtime, p_lag_excel, width = 12, height = 5, dpi = 300)

wb <- createWorkbook()

addWorksheet(wb, "Table1_Survival")
writeData(wb, "Table1_Survival", table1_final)

addWorksheet(wb, "Table2_Longitudinal")
writeData(wb, "Table2_Longitudinal", table2_long)

addWorksheet(wb, "Fig1_Landmark_Comparison")
insertImage(wb, "Fig1_Landmark_Comparison", figure_files$landmark_1yr, width = 9, height = 6.75, startRow = 2, startCol = 2)
insertImage(wb, "Fig1_Landmark_Comparison", figure_files$landmark_2yr, width = 9, height = 6.75, startRow = 2, startCol = 12)

addWorksheet(wb, "Fig2_Radar")
insertImage(wb, "Fig2_Radar", figure_files$radar, width = 14, height = 7, startRow = 2, startCol = 2)

addWorksheet(wb, "Fig3_JM_Trajectory")
insertImage(wb, "Fig3_JM_Trajectory", figure_files$jm_forest, width = 12, height = 6, startRow = 2, startCol = 2)

addWorksheet(wb, "Fig4_Dynamic_Pred")
insertImage(wb, "Fig4_Dynamic_Pred", figure_files$dynamic, width = 10, height = 7.5, startRow = 2, startCol = 2)

addWorksheet(wb, "Fig5_LagTime")
insertImage(wb, "Fig5_LagTime", figure_files$lagtime, width = 14, height = 6, startRow = 2, startCol = 2)

saveWorkbook(wb, report_file, overwrite = TRUE)

writeLines(capture.output(sessionInfo()), session_info_file)

cat("\nCompleted:", report_file, "has been created.\n")
cat("Session info saved to:", session_info_file, "\n")
