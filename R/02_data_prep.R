data_L <- read.csv(input_data_file)

data_L_prepped <- data_L %>%
  rename(
    eGFR_Cr_Cys_Y0 = any_of(c("eGFR_Cr_Cys", "eGFR_Cr_Cys_B0")),
    hsCRP_Y0 = any_of(c("hsCRP", "hsCRP_B0")),
    WHR_Y0 = any_of(c("WHR", "WHR_B0")),
    Alb_Y0 = any_of(c("Alb", "Alb_B0")),
    UPCR_Y0 = any_of(c("UPCR", "UPCR_B0"))
  )

target_markers <- c("eGFR_Cr_Cys", "hsCRP", "WHR", "Alb", "UPCR")
target_marker_regex <- paste0("^(", paste(target_markers, collapse = "|"), ")_(M6|Y[0-9]+)$")

age_center <- mean(data_L$Age, na.rm = TRUE)
age_scale <- sd(data_L$Age, na.rm = TRUE)

mydata_long <- data_L_prepped %>%
  pivot_longer(
    cols = matches(target_marker_regex),
    names_to = c(".value", "Time_Point"),
    names_pattern = "(.*)_(M6|Y\\d+)$"
  ) %>%
  mutate(
    Year_chr = ifelse(Time_Point == "M6", "0.5", gsub("Y", "", Time_Point)),
    Year = as.numeric(Year_chr),
    Age_std = as.numeric((Age - age_center) / age_scale),
    across(any_of(c("Class", "Sex", "Smoking", "HTN", "DM")), as.factor)
  ) %>%
  filter(!is.na(Year), !is.na(eGFR_Cr_Cys))

mydata_long_final <- mydata_long %>%
  filter(!is.na(eGFR_Cr_Cys), !is.na(hsCRP), !is.na(WHR), !is.na(Alb))

mydata_surv <- data_L %>%
  mutate(
    Year_CVE = Month_CVE / 12,
    Age_std = as.numeric((Age - age_center) / age_scale),
    across(any_of(c("Class", "Sex", "CVD", "DM", "HTN")), as.factor)
  ) %>%
  filter(!is.na(Year_CVE), !is.na(Event_CVE)) %>%
  drop_na(Class, Age_std, Sex, CVD, DM)

common_ids <- intersect(unique(mydata_long_final$ID), unique(mydata_surv$ID))
mydata_long_jm <- mydata_long_final %>% filter(ID %in% common_ids)
mydata_surv_jm <- mydata_surv %>% filter(ID %in% common_ids)

sample_flow <- c(
  paste0("Input file: ", input_data_file),
  paste0("Rows in data_L: ", nrow(data_L)),
  paste0("Unique IDs in data_L: ", length(unique(data_L$ID))),
  paste0("Rows in mydata_long: ", nrow(mydata_long)),
  paste0("Unique IDs in mydata_long: ", length(unique(mydata_long$ID))),
  paste0("Rows in mydata_long_final: ", nrow(mydata_long_final)),
  paste0("Unique IDs in mydata_long_final: ", length(unique(mydata_long_final$ID))),
  paste0("Rows in mydata_surv: ", nrow(mydata_surv)),
  paste0("Unique IDs in mydata_surv: ", length(unique(mydata_surv$ID))),
  paste0("Common JM IDs: ", length(common_ids)),
  paste0("Rows in mydata_long_jm: ", nrow(mydata_long_jm)),
  paste0("Rows in mydata_surv_jm: ", nrow(mydata_surv_jm))
)

writeLines(sample_flow, sample_flow_file)
saveRDS(mydata_long_jm, model_files$mydata_long_jm)
saveRDS(mydata_surv_jm, model_files$mydata_surv_jm)

cat("Data preparation complete. Analysis patients:", length(common_ids), "\n")

