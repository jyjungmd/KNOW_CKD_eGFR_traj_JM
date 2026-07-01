LM <- 1

data_lm <- mydata_surv_jm %>%
  filter(Year_CVE > LM) %>%
  mutate(Time_After_LM = Year_CVE - LM)

fit_lm <- survfit(Surv(Time_After_LM, Event_CVE) ~ Class, data = data_lm)

p_landmark <- ggsurvplot(
  fit_lm,
  data = data_lm,
  fun = "event",
  pval = TRUE,
  risk.table = TRUE,
  palette = c("#2E9FDF", "#E7B800", "#E41A1C"),
  title = paste("Cumulative Incidence of CVE after Year", LM),
  subtitle = "Landmark Analysis (Phenotype Comparison)",
  xlab = paste("Years after Landmark (Year", LM, ")"),
  ylab = "Cumulative Incidence of CVE",
  legend.labs = c("Group 1", "Group 2", "Group 3"),
  ylim = c(0, 0.2),
  ggtheme = theme_bw()
)

data_lm1 <- mydata_surv_jm %>%
  filter(Year_CVE > 1) %>%
  mutate(Time_After_LM = Year_CVE - 1)

fit_lm1 <- survfit(Surv(Time_After_LM, Event_CVE) ~ Class, data = data_lm1)

p_lm1 <- ggsurvplot(
  fit_lm1,
  data = data_lm1,
  fun = "event",
  pval = TRUE,
  palette = c("#2E9FDF", "#E7B800", "#E41A1C"),
  title = "Cumulative Incidence after Year 1 Landmark",
  ylab = "Cumulative Incidence (%)",
  ggtheme = theme_bw()
)
p_lm1$plot <- p_lm1$plot + scale_y_continuous(labels = label_percent(accuracy = 1))

data_lm2 <- mydata_surv_jm %>%
  filter(Year_CVE > 2) %>%
  mutate(Time_After_LM = Year_CVE - 2)

fit_lm2 <- survfit(Surv(Time_After_LM, Event_CVE) ~ Class, data = data_lm2)

p_lm2 <- ggsurvplot(
  fit_lm2,
  data = data_lm2,
  fun = "event",
  pval = TRUE,
  palette = c("#2E9FDF", "#E7B800", "#E41A1C"),
  title = "Cumulative Incidence after Year 2 Landmark",
  ylab = "Cumulative Incidence (%)",
  ggtheme = theme_bw()
)
p_lm2$plot <- p_lm2$plot + scale_y_continuous(labels = label_percent(accuracy = 1))

cat("Landmark analysis complete.\n")

