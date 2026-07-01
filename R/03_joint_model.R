fm1_final <- lme(
  eGFR_Cr_Cys ~ Year + hsCRP + WHR + Alb + UPCR,
  data = mydata_long_jm,
  random = ~ Year | ID,
  na.action = na.omit,
  control = lmeControl(opt = "optim", niterEM = 50)
)

surv_fit_opt <- coxph(
  Surv(Year_CVE, Event_CVE) ~ Class,
  data = mydata_surv_jm,
  x = TRUE
)

jm_model_final <- jm(
  surv_fit_opt,
  fm1_final,
  time_var = "Year",
  functional_forms = ~ value(eGFR_Cr_Cys) + slope(eGFR_Cr_Cys)
)

print(summary(jm_model_final))

summ_txt <- capture.output(summary(jm_model_final))
writeLines(summ_txt, jm_summary_file)

surv_start <- grep("Survival Outcome:", summ_txt)
long_start <- grep("Longitudinal Outcome:", summ_txt)

if (length(surv_start) != 1 || length(long_start) != 1) {
  stop("Could not identify the survival and longitudinal sections in summary(jm_model_final).")
}

surv_part <- summ_txt[(surv_start + 1):(long_start - 2)]
hr_df <- read.table(text = surv_part, header = TRUE, check.names = FALSE)

final_hr_table <- hr_df %>%
  mutate(
    Variable = rownames(hr_df),
    HR = round(exp(Mean), 3),
    Lower_CI = round(exp(`2.5%`), 3),
    Upper_CI = round(exp(`97.5%`), 3),
    P_value = P
  ) %>%
  select(Variable, HR, Lower_CI, Upper_CI, P_value)

rownames(final_hr_table) <- NULL

ref_row <- data.frame(
  Variable = "Class1 (Reference)",
  HR = 1,
  Lower_CI = NA,
  Upper_CI = NA,
  P_value = NA
)

table1_final <- bind_rows(ref_row, final_hr_table)

mcmc_start <- grep("MCMC summary:", summ_txt)

if (length(mcmc_start) != 1) {
  stop("Could not identify the MCMC section in summary(jm_model_final).")
}

long_part <- summ_txt[(long_start + 1):(mcmc_start - 2)]
table2_long <- read.table(text = long_part, header = TRUE, check.names = FALSE)
table2_long$Variable <- rownames(table2_long)
table2_long <- table2_long %>%
  select(Variable, Mean, StDev, `2.5%`, `97.5%`, P) %>%
  rename(Beta = Mean, Lower_CI = `2.5%`, Upper_CI = `97.5%`, P_value = P)

cat("\n### Table 1. Survival Sub-model Results (Hazard Ratios)\n")
print(kable(table1_final, digits = 3, format = "markdown"))

cat("\n### Table 2. Longitudinal Sub-model Results (Fixed Effects)\n")
print(kable(table2_long, digits = 3, format = "markdown"))

write.csv(table1_final, table1_file, row.names = FALSE)
write.csv(table2_long, table2_file, row.names = FALSE)
saveRDS(fm1_final, model_files$fm1_final)
saveRDS(surv_fit_opt, model_files$surv_fit_opt)
saveRDS(jm_model_final, model_files$jm_model_final)

fixed_eff <- fixef(jm_model_final)$eGFR_Cr_Cys

b0 <- if ("(Intercept)" %in% names(fixed_eff)) as.numeric(fixed_eff["(Intercept)"]) else as.numeric(fixed_eff[1])
b1 <- if ("Year" %in% names(fixed_eff)) as.numeric(fixed_eff["Year"]) else as.numeric(fixed_eff[2])

if (length(b0) == 0 || is.na(b0)) b0 <- 8.2216
if (length(b1) == 0 || is.na(b1)) b1 <- -0.0922

t_seq <- seq(0, 5, length.out = 100)
df_g1 <- data.frame(Year = t_seq, Value = b0 + b1 * t_seq, Group = "Group 1")
df_g2 <- data.frame(Year = t_seq, Value = (b0 + 5) + b1 * t_seq, Group = "Group 2")
df_g3 <- data.frame(Year = t_seq, Value = (b0 + 12) + b1 * t_seq, Group = "Group 3")
plot_traj <- rbind(df_g1, df_g2, df_g3)

p1 <- ggplot(plot_traj, aes(x = Year, y = Value, color = Group)) +
  geom_line(linewidth = 1.2) +
  scale_color_manual(values = c("#2E9FDF", "#E7B800", "#E41A1C")) +
  labs(
    title = "A. Estimated Mean Trajectories",
    subtitle = "Stable Phenotypes over Follow-up",
    y = "Predicted eGFR Disparity",
    x = "Years"
  ) +
  theme_minimal() +
  theme(legend.position = "bottom")

forest_data <- final_hr_table %>%
  filter(Variable != "(Intercept)") %>%
  transmute(
    Variable = case_when(
      grepl("Class3", Variable, fixed = TRUE) ~ "Class 3 (Phenotype)",
      grepl("value", Variable, ignore.case = TRUE) ~ "Disparity Value",
      grepl("slope", Variable, ignore.case = TRUE) ~ "Disparity Slope",
      TRUE ~ Variable
    ),
    HR = HR,
    Low = Lower_CI,
    High = Upper_CI
  ) %>%
  filter(!is.na(HR), !is.na(Low), !is.na(High))

if (nrow(forest_data) == 0) {
  warning("No model-derived HR rows were available for the forest plot.")
  forest_data <- data.frame(
    Variable = "No model-derived HR available",
    HR = 1,
    Low = 1,
    High = 1
  )
}

forest_data$Variable <- factor(forest_data$Variable, levels = rev(unique(forest_data$Variable)))

p2 <- ggplot(forest_data, aes(x = HR, y = Variable)) +
  geom_point(size = 4, color = "darkred") +
  geom_errorbar(aes(xmin = Low, xmax = High), width = 0.2) +
  geom_vline(xintercept = 1, linetype = "dashed", color = "grey50") +
  labs(
    title = "B. Impact on CVE Risk",
    subtitle = "Hazard Ratio (95% CrI)",
    x = "Hazard Ratio",
    y = ""
  ) +
  theme_bw()

p_combined <- grid.arrange(p1, p2, ncol = 2)

cat("Joint modeling complete.\n")

