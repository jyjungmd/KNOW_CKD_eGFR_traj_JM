group_disparity_values <- mydata_long_jm %>%
  group_by(Class) %>%
  summarise(disparity_val = median(eGFR_Cr_Cys, na.rm = TRUE), .groups = "drop") %>%
  mutate(Class = as.character(Class))

get_disparity_value <- function(class_label) {
  class_key <- as.character(class_label)
  value <- group_disparity_values$disparity_val[group_disparity_values$Class == class_key]

  if (length(value) != 1 || is.na(value)) {
    stop("Could not calculate a data-derived disparity value for Class ", class_label)
  }

  as.numeric(value)
}

create_history <- function(class_label, disparity_val) {
  data.frame(
    ID = paste0("Group_", class_label),
    Year = c(0, 1, 2, 3),
    eGFR_Cr_Cys = disparity_val,
    Class = factor(class_label, levels = levels(mydata_surv_jm$Class)),
    Age_std = 0,
    Sex = factor(1, levels = levels(mydata_surv_jm$Sex)),
    WHR = mean(mydata_long_jm$WHR[mydata_long_jm$Class == class_label], na.rm = TRUE),
    Alb = mean(mydata_long_jm$Alb[mydata_long_jm$Class == class_label], na.rm = TRUE),
    UPCR = mean(mydata_long_jm$UPCR[mydata_long_jm$Class == class_label], na.rm = TRUE),
    hsCRP = mean(mydata_long_jm$hsCRP[mydata_long_jm$Class == class_label], na.rm = TRUE),
    Year_CVE = 3,
    Event_CVE = 0
  )
}

history_all <- rbind(
  create_history(1, get_disparity_value(1)),
  create_history(2, get_disparity_value(2)),
  create_history(3, get_disparity_value(3))
)

pred_event_all <- predict(
  jm_model_final,
  newdata = history_all,
  process = "event",
  times = seq(3, 5, length.out = 50),
  return_newdata = TRUE
)

df_plot <- as.data.frame(pred_event_all)

possible_names <- c("Year_CVE", "times", "time", "Year")
current_names <- colnames(df_plot)
time_col <- current_names[current_names %in% possible_names][1]

if (!is.na(time_col)) {
  colnames(df_plot)[colnames(df_plot) == time_col] <- "time_to_plot"
} else {
  colnames(df_plot)[2] <- "time_to_plot"
}

p_dynamic_final <- ggplot(df_plot, aes(x = time_to_plot, y = pred_CIF, color = ID, fill = ID)) +
  geom_line(linewidth = 1.2) +
  geom_ribbon(aes(ymin = low_CIF, ymax = upp_CIF), alpha = 0.15, color = NA) +
  scale_color_manual(
    name = "Phenotype Group",
    values = c("Group_1" = "#2E9FDF", "Group_2" = "#E7B800", "Group_3" = "#E41A1C"),
    labels = c("Group 1 (Low Disparity)", "Group 2 (Moderate)", "Group 3 (High Disparity)")
  ) +
  scale_fill_manual(
    name = "Phenotype Group",
    values = c("Group_1" = "#2E9FDF", "Group_2" = "#E7B800", "Group_3" = "#E41A1C"),
    labels = c("Group 1 (Low Disparity)", "Group 2 (Moderate)", "Group 3 (High Disparity)")
  ) +
  scale_y_continuous(
    limits = c(0, 0.04),
    labels = label_percent(accuracy = 1),
    breaks = seq(0, 0.04, 0.01)
  ) +
  labs(
    title = "Impact of eGFR Disparity Phenotypes on CVE Risk",
    subtitle = "Dynamic Prediction after 3-year Landmark",
    x = "Years from Baseline",
    y = "Cumulative Incidence of CVE"
  ) +
  theme_minimal() +
  theme(
    legend.position = "bottom",
    panel.grid.minor = element_blank(),
    plot.title = element_text(face = "bold", size = 15),
    axis.title = element_text(size = 12),
    legend.title = element_text(face = "bold")
  )

create_history_for_time <- function(lt) {
  disparities <- setNames(
    group_disparity_values$disparity_val,
    paste0("Group_", group_disparity_values$Class)
  )

  history_list <- lapply(names(disparities), function(g_name) {
    g_num <- as.numeric(gsub("Group_", "", g_name))

    data.frame(
      ID = g_name,
      Year = seq(0, lt, by = 1),
      eGFR_Cr_Cys = disparities[[g_name]],
      Class = factor(g_num, levels = levels(mydata_surv_jm$Class)),
      Age_std = 0,
      Sex = factor(1, levels = levels(mydata_surv_jm$Sex)),
      WHR = mean(mydata_long_jm$WHR[mydata_long_jm$Class == g_num], na.rm = TRUE),
      Alb = mean(mydata_long_jm$Alb[mydata_long_jm$Class == g_num], na.rm = TRUE),
      UPCR = mean(mydata_long_jm$UPCR[mydata_long_jm$Class == g_num], na.rm = TRUE),
      hsCRP = mean(mydata_long_jm$hsCRP[mydata_long_jm$Class == g_num], na.rm = TRUE),
      Year_CVE = lt,
      Event_CVE = 0
    )
  })

  do.call(rbind, history_list)
}

lag_times <- c(1, 2, 3)
results_list <- list()

for (lt in lag_times) {
  cat("Processing Landmark:", lt, "yr...\n")

  history_lt <- create_history_for_time(lt)

  pred_lt <- predict(
    jm_model_final,
    newdata = history_lt,
    process = "event",
    times = seq(lt, lt + 2, length.out = 50),
    return_newdata = TRUE
  )

  df_temp <- as.data.frame(pred_lt)
  df_temp$lag_point <- paste0("Landmark: ", lt, "yr")

  time_col <- intersect(colnames(df_temp), c("Year_CVE", "times", "time", "Year"))[1]
  df_temp$years_since_lm <- df_temp[[time_col]] - lt

  results_list[[as.character(lt)]] <- df_temp
}

df_all_lags <- do.call(rbind, results_list)

p_lag_excel <- ggplot(df_all_lags, aes(x = years_since_lm, y = pred_CIF, color = ID, fill = ID)) +
  geom_line(linewidth = 1.2) +
  geom_ribbon(aes(ymin = low_CIF, ymax = upp_CIF), alpha = 0.1, color = NA) +
  facet_wrap(~lag_point) +
  scale_color_manual(
    values = c("Group_1" = "#2E9FDF", "Group_2" = "#E7B800", "Group_3" = "#E41A1C"),
    labels = c("Low Disparity", "Moderate", "High Disparity")
  ) +
  scale_fill_manual(
    values = c("Group_1" = "#2E9FDF", "Group_2" = "#E7B800", "Group_3" = "#E41A1C"),
    guide = "none"
  ) +
  scale_y_continuous(limits = c(0, 0.05), labels = label_percent(accuracy = 0.1)) +
  labs(
    title = "Risk Evolution by Exposure Duration (Lag-time Analysis)",
    subtitle = "Predicted 2-year risk from each landmark point",
    x = "Years since Landmark point",
    y = "Cumulative Incidence (%)",
    color = "Disparity Phenotype"
  ) +
  theme_bw() +
  theme(
    legend.position = "bottom",
    strip.background = element_rect(fill = "grey95"),
    strip.text = element_text(face = "bold", size = 11)
  )

write.csv(group_disparity_values, file.path(output_tables_dir, "group_disparity_values.csv"), row.names = FALSE)

cat("Dynamic prediction complete.\n")

