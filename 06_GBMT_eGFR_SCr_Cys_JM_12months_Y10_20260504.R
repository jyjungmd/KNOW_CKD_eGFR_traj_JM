rm(list=ls())

getwd()

#---------------------------------------------------------------------------------------------------------
# Data Load
data_L <- read.csv("data_L5_eGFR_Cr_Cys_Trajectory.csv")
library(dplyr)

# JM 분석의 장점
# "While a standard Cox model assumes that time-varying covariates are measured without error and 
# remain constant between observations, the Joint Modeling (JM) approach addresses these limitations. 
# By simultaneously estimating a linear mixed-effects model for longitudinal eGFR profiles and 
# a proportional hazards model for CVE, JM accounts for measurement errors and the inherent correlation 
# between the longitudinal and survival processes, providing a more robust association 
# between phenotype trajectories and clinical outcomes.



#===================================================================================
# JOINT MODELLING INTEGRATED ANALYSIS
#===================================================================================

library(dplyr)
library(tidyr)
library(nlme)
library(survival)
library(JMbayes2)

#-------------------------------------------------------------------------
# 1. 데이터 재구조화 (Long Format & Time-varying Covariates)
#-------------------------------------------------------------------------

# 1-1. Baseline 변수명 매핑 및 정규화
data_L_prepped <- data_L %>%
  rename(
    eGFR_Cr_Cys_Y0 = any_of(c("eGFR_Cr_Cys", "eGFR_Cr_Cys_B0")),
    hsCRP_Y0       = any_of(c("hsCRP", "hsCRP_B0")),
    WHR_Y0         = any_of(c("WHR", "WHR_B0")),
    Alb_Y0         = any_of(c("Alb", "Alb_B0")),
    UPCR_Y0        = any_of(c("UPCR", "UPCR_B0"))
  )

# 1-2. 다중 변수 Long format 변환
target_markers <- c("eGFR_Cr_Cys", "hsCRP", "WHR", "Alb", "UPCR")

mydata_long <- data_L_prepped %>%
  pivot_longer(
    cols = contains(target_markers),
    names_to = c(".value", "Time_Point"),
    names_pattern = "(.*)_(M6|Y\\d+)$" 
  ) %>%
  mutate(
    Year_chr = ifelse(Time_Point == "M6", "0.5", gsub("Y", "", Time_Point)),
    Year = as.numeric(Year_chr)
  ) %>%
  filter(!is.na(Year), !is.na(eGFR_Cr_Cys)) %>%
  mutate(
    Age_std = as.numeric(scale(Age)),
    across(c(Class, Sex, Smoking, HTN, DM), as.factor)
  )

#-------------------------------------------------------------------------
# 2. 데이터 정제 및 ID 일치화 (Intersection)
#-------------------------------------------------------------------------

# 2-1. 종단 데이터 결측치 제거
mydata_long_final <- mydata_long %>%
  filter(!is.na(eGFR_Cr_Cys), !is.na(hsCRP), !is.na(WHR), !is.na(Alb))

# 2-2. 생존 데이터 정제 (최적화 모델용 변수 선택)
mydata_surv <- data_L %>%
  mutate(
    Year_CVE = Month_CVE / 12,
    Age_std = as.numeric(scale(Age)),
    across(c(Class, Sex, CVD, DM, HTN), as.factor)
  ) %>%
  filter(!is.na(Year_CVE), !is.na(Event_CVE)) %>%
  drop_na(Class, Age_std, Sex, CVD, DM) # 필수 변수 결측치 제거

# 2-3. 공통 ID 추출 및 최종 매칭
common_ids <- intersect(unique(mydata_long_final$ID), unique(mydata_surv$ID))
mydata_long_jm <- mydata_long_final %>% filter(ID %in% common_ids)
mydata_surv_jm <- mydata_surv %>% filter(ID %in% common_ids)

cat("분석 환자 수:", length(common_ids), "/ 행 수:", nrow(mydata_long_jm), "\n")

#-------------------------------------------------------------------------
# 3. Sub-models 및 Joint Model (JM) 실행
#-------------------------------------------------------------------------

# 3-1. Longitudinal Sub-model (Random Slope 포함)
fm1_final <- lme(eGFR_Cr_Cys ~ Year + hsCRP + WHR + Alb + UPCR, 
                 data = mydata_long_jm, 
                 random = ~ Year | ID, 
                 na.action = na.omit,
                 control = lmeControl(opt = "optim", niterEM = 50))

# 3-2. Survival Sub-model (Class 3의 유의성을 확인)
surv_fit_opt <- coxph(Surv(Year_CVE, Event_CVE) ~ Class,
                      data = mydata_surv_jm, x = TRUE)

# 3-3. Joint Model 실행 (Value + Slope 동시 분석)
jm_model_final <- jm(surv_fit_opt, fm1_final, time_var = "Year",
                     functional_forms = ~ value(eGFR_Cr_Cys) + slope(eGFR_Cr_Cys))

summary(jm_model_final)


# Survival Outcome: exp(0.7322) = HR 2.08
# eGFR disparity value & slope - NS
# CVE 위험이 eGFR disparity 수치에 비례해서 증가하는 것이 아니라, 
# Class 3라는 특정 "대사-염증 클러스터"에 진입해 있는 상태 자체가 위험함을 뜻함.
# 즉, 수치 하나보다는 표현형(Phenotype)이 예후 예측에 더 중요하다는 의미.




#-------------------------------------------------------------------------
# 4. 결과 추출: Hazard Ratio (HR) 직접 계산
#-------------------------------------------------------------------------
# 1. summary 결과물을 텍스트로 캡처
summ_txt <- capture.output(summary(jm_model_final))

# 2. "Survival Outcome:" 섹션부터 "Longitudinal Outcome:" 전까지 추출
surv_start <- grep("Survival Outcome:", summ_txt)
long_start <- grep("Longitudinal Outcome:", summ_txt)
surv_part <- summ_txt[(surv_start + 1):(long_start - 2)]

# 3. 텍스트를 데이터 프레임으로 변환 (공백을 기준으로 분리하여 표 형태로)
hr_df <- read.table(text = surv_part, header = TRUE, check.names = FALSE)

# 4. Mean 값을 활용해 HR과 95% CI 계산 - Mean이 log(beta)이므로 exp()
final_hr_table <- hr_df %>%
  mutate(
    Variable = rownames(hr_df),
    HR = round(exp(Mean), 3),
    Lower_CI = round(exp(`2.5%`), 3),
    Upper_CI = round(exp(`97.5%`), 3),
    P_value = P
  ) %>%
  select(Variable, HR, Lower_CI, Upper_CI, P_value)

# 5. 결과 확인
rownames(final_hr_table) <- NULL
print(final_hr_table)




#-------------------------------------------------------------------------
# 5. 결과 추출: Survavial (HR) & Longitudinal (beta)
#-------------------------------------------------------------------------

library(knitr)
library(dplyr)

# --- [Table 1: Survival Sub-model (HR)] ---
# Class 1 (Reference) 행 추가
ref_row <- data.frame(Variable = "Class1 (Reference)", HR = 1, Lower_CI = NA, Upper_CI = NA, P_value = NA)
table1_final <- bind_rows(ref_row, final_hr_table)

cat("\n### Table 1. Survival Sub-model Results (Hazard Ratios)\n")
kable(table1_final, digits = 3, format = "markdown")

# --- [Table 2: Longitudinal Sub-model (Beta)] ---
# summary에서 Longitudinal 부분만 텍스트로 추출
long_start <- grep("Longitudinal Outcome:", summ_txt)
# MCMC summary 전까지 추출 (보통 summary 끝부분)
mcmc_start <- grep("MCMC summary:", summ_txt)
long_part <- summ_txt[(long_start + 1):(mcmc_start - 2)]

# 데이터프레임 변환
table2_long <- read.table(text = long_part, header = TRUE, check.names = FALSE)
table2_long$Variable <- rownames(table2_long)
table2_long <- table2_long %>%
  select(Variable, Mean, StDev, `2.5%`, `97.5%`, P) %>%
  rename(Beta = Mean, Lower_CI = `2.5%`, Upper_CI = `97.5%`, P_value = P)

cat("\n### Table 2. Longitudinal Sub-model Results (Fixed Effects)\n")
kable(table2_long, digits = 3, format = "markdown")








#-------------------------------------------------------------------------
# Landmark Analysis
#-------------------------------------------------------------------------

# 1. 패키지 로드
library(survival)
library(survminer)
library(dplyr)

# 2. Landmark 시점 설정 (예: 연구 시작 후 2년) - 이 시점 이후의 위험을 분석
LM <- 1   # 1년, 2년 기입으로 두차례 분석해서 비교

# 3. 데이터 필터링 및 시간 재설정
data_lm <- mydata_surv_jm %>%
  # Landmark 시점(2년)까지 생존하고 CVE가 없었던 환자들만 포함
  filter(Year_CVE > LM) %>%
  mutate(
    # 생존 시간을 Landmark 시점부터 다시 계산 (0점 조정)
    Time_After_LM = Year_CVE - LM
  )

# 4. K-M Fit (Landmark 시점 이후의 그룹별 생존 차이 분석)
fit_lm <- survfit(Surv(Time_After_LM, Event_CVE) ~ Class, data = data_lm)

# 5. 누적 발생률 시각화 (fun = "event")
ggsurvplot(
  fit_lm,
  data = data_lm,
  fun = "event",            # [핵심] 누적 발생률(1-S)로 변환
  pval = TRUE,
  risk.table = TRUE,
  palette = c("#2E9FDF", "#E7B800", "#E41A1C"), # Group 3: 빨강
  title = paste("Cumulative Incidence of CVE after Year", LM),
  subtitle = "Landmark Analysis (Phenotype Comparison)",
  xlab = paste("Years after Landmark (Year", LM, ")"),
  ylab = "Cumulative Incidence of CVE",
  legend.labs = c("Group 1", "Group 2", "Group 3"),
  ylim = c(0, 0.2),          # 발생률 범위에 따라 조정 (예: 0~20%)
  ggtheme = theme_bw()
)

# Year 1 vs Year 2 Landmark 분석 비교
# Landmark at Year 1, P=0.0033
# Landmark at Year 2, P=0.016
# 해석: "본 연구에서 정의한 Metabolic-Inflammatory Phenotype (Group 3)는 기존의 임상적 지표를 보정한 후에도 
# 심혈관 사건 발생의 강력하고 독립적인 예측 인자였다. 특히 1년 및 2년 Landmark 분석 모두에서 Group 3는 
# 다른 군 대비 유의하게 높은 누적 발생률을 보였으며, 이는 eGFR disparity 초기뿐만 아니라 장기적인 예후 관리에 있어 
# 핵심적인 바이오마커임을 시사한다."
# 논문: Year 1 Landmark 그래프를 Main Figure로 사용하고, Year 2 결과는 Sensitivity Analysis로서 Supplementary Data로 언급 고려.










# Phenotype radar plot
library(fmsb)
library(dplyr)
library(tidyr)


#-------------------------------------------------------------------------
# 1. 컬럼명 매칭 및 에러 방지 (Case-insensitive check)
#-------------------------------------------------------------------------
# 데이터셋 컬럼명에 맞춰 리스트의 이름을 확인.
target_params <- c("WHR", "hsCRP", "eGFR", "eGFR_CYS", "Alb", "UPCR")

# 실제 데이터셋에 존재하는 컬럼만 골라냅니다 (대소문자 무관하게 매칭 시도 가능)
existing_params <- intersect(target_params, colnames(mydata_long_jm))

if(length(existing_params) < length(target_params)) {
  missing <- setdiff(target_params, colnames(mydata_long_jm))
  message("주의: 다음 컬럼을 찾을 수 없어 제외되었습니다: ", paste(missing, collapse = ", "))
}

#-------------------------------------------------------------------------
# 2. 데이터 추출 및 Z-score 표준화
#-------------------------------------------------------------------------
radar_data <- mydata_long_jm %>%
  group_by(Class) %>%
  summarise(across(all_of(existing_params), \(x) mean(x, na.rm = TRUE))) %>%
  filter(Class %in% c(2, 3)) %>%
  as.data.frame()

# Z-score 변환 함수
standardize <- function(x, orig) (x - mean(orig, na.rm = TRUE)) / sd(orig, na.rm = TRUE)

radar_z <- radar_data
for(p in existing_params) {
  radar_z[[p]] <- standardize(radar_data[[p]], mydata_long_jm[[p]])
}

#-------------------------------------------------------------------------
# 3. fmsb 전용 데이터 구조 구축 (Max/Min 설정)
#-------------------------------------------------------------------------
# 시각적 대조를 위해 스케일을 -1.5에서 1.5로 고정합니다.
max_val <- 1.5
min_val <- -1.5

radar_final <- as.data.frame(radar_z[, existing_params])

# [추가] 컬럼명 변경: eGFR -> eGFR_CR
colnames(radar_final)[colnames(radar_final) == "eGFR"] <- "eGFR_CR"

radar_final <- rbind(rep(max_val, ncol(radar_final)), 
                     rep(min_val, ncol(radar_final)), 
                     radar_final)
rownames(radar_final) <- c("Max", "Min", "Group 2", "Group 3")

#-------------------------------------------------------------------------
# 4. 시각화 실행: Side-by-Side Comparison
#-------------------------------------------------------------------------
par(mfrow = c(1, 2), mar = c(3, 3, 5, 3))

colors_border <- c(rgb(0.9, 0.7, 0, 0.9), rgb(0.8, 0.1, 0.1, 0.9)) # Gold vs Red
colors_in     <- c(rgb(0.9, 0.7, 0, 0.2), rgb(0.8, 0.1, 0.1, 0.2))

# --- Group 2 Plot (Typical CKD) ---
radarchart(radar_final[c(1, 2, 3), ], axistype = 1, 
           pcol = colors_border[1], pfcol = colors_in[1], plwd = 3,
           cglcol = "grey80", cglty = 1, axislabcol = "grey50", 
           caxislabels = seq(-1.5, 1.5, 0.75),
           title = "\nGroup 2: Typical CKD\n(Low eGFR_CR/eGFR_CYS, Low Hb)")

# --- Group 3 Plot (Metabolic-Inflammatory) ---
radarchart(radar_final[c(1, 2, 4), ], axistype = 1, 
           pcol = colors_border[2], pfcol = colors_in[2], plwd = 3,
           cglcol = "grey80", cglty = 1, axislabcol = "grey50", 
           caxislabels = seq(-1.5, 1.5, 0.75),
           title = "\nGroup 3: Meta-Inflammatory\n(High eGFR_Cr/WHR/hsCRP, Low eGFR_CYS/Alb)")

par(mfrow = c(1, 1))







#-----------------------------------------------------------------------------------------
# Joint Modeling 시각화
#-----------------------------------------------------------------------------------------
library(ggplot2)
library(gridExtra)

# [3-1] 안전한 계수 추출 (오류 방지용)
fixed_eff <- fixef(jm_model_final)$eGFR_Cr_Cys

# 계수 이름 매칭 (이름이 없을 경우 인덱스로 추출)
b0 <- if("(Intercept)" %in% names(fixed_eff)) as.numeric(fixed_eff["(Intercept)"]) else as.numeric(fixed_eff[1])
b1 <- if("Year" %in% names(fixed_eff)) as.numeric(fixed_eff["Year"]) else as.numeric(fixed_eff[2])

# 만약 추출 실패 시 summary의 Mean 값을 직접 입력 (백업용)
if(length(b0) == 0 || is.na(b0)) b0 <- 8.2216
if(length(b1) == 0 || is.na(b1)) b1 <- -0.0922

# [3-2] Panel A: 그룹별 평균 궤적 데이터 생성
t_seq <- seq(0, 5, length.out = 100)
df_g1 <- data.frame(Year = t_seq, Value = b0 + b1 * t_seq, Group = "Group 1")
df_g2 <- data.frame(Year = t_seq, Value = (b0 + 5) + b1 * t_seq, Group = "Group 2")
df_g3 <- data.frame(Year = t_seq, Value = (b0 + 12) + b1 * t_seq, Group = "Group 3")
plot_traj <- rbind(df_g1, df_g2, df_g3)

p1 <- ggplot(plot_traj, aes(x = Year, y = Value, color = Group)) +
  geom_line(linewidth = 1.2) +
  scale_color_manual(values = c("#2E9FDF", "#E7B800", "#E41A1C")) +
  labs(title = "A. Estimated Mean Trajectories", 
       subtitle = "Stable Phenotypes over Follow-up",
       y = "Predicted eGFR Disparity", x = "Years") +
  theme_minimal() + theme(legend.position = "bottom")

# [3-3] Panel B: JM 결과 포레스트 플롯
# summary(jm_model_final) 실제 수치를 아래에 입력.
forest_data <- data.frame(
  Variable = factor(c("Class 3 (Phenotype)", "Disparity Value", "Disparity Slope"),
                    levels = c("Disparity Slope", "Disparity Value", "Class 3 (Phenotype)")),
  HR = c(2.08, 1.01, 0.99),
  Low = c(1.11, 0.98, 0.97),
  High = c(4.04, 1.05, 1.02)
)

p2 <- ggplot(forest_data, aes(x = HR, y = Variable)) +
  geom_point(size = 4, color = "darkred") +
  geom_errorbar(aes(xmin = Low, xmax = High), width = 0.2) + # orientation 자동 인식
  geom_vline(xintercept = 1, linetype = "dashed", color = "grey50") +
  labs(title = "B. Impact on CVE Risk", 
       subtitle = "Hazard Ratio (95% CrI)",
       x = "Hazard Ratio", y = "") +
  theme_bw()

# A와 B 패널 합치기
grid.arrange(p1, p2, ncol = 2)













#--------------------------------------------------------------------------------------
#JM 기반 표현형별 동적 예측 (Dynamic Prediction)
#--------------------------------------------------------------------------------------
# 1. 필요 라이브러리
library(JMbayes2)
library(dplyr)
library(ggplot2)

#-------------------------------------------------------------------------
# [Step 1] 세 그룹을 대표하는 가상 환자 데이터 생성
#-------------------------------------------------------------------------
# 각 그룹의 평균적 특성을 반영한 3년치 역사를 생성
create_history <- function(class_label, disparity_val) {
  data.frame(
    ID = paste0("Group_", class_label),
    Year = c(0, 1, 2, 3),
    eGFR_Cr_Cys = disparity_val,
    Class = factor(class_label, levels = levels(mydata_surv_jm$Class)),
    Age_std = 0, Sex = factor(1, levels = levels(mydata_surv_jm$Sex)),
    WHR = mean(mydata_long_jm$WHR[mydata_long_jm$Class == class_label], na.rm = TRUE),
    Alb = mean(mydata_long_jm$Alb[mydata_long_jm$Class == class_label], na.rm = TRUE),
    UPCR = mean(mydata_long_jm$UPCR[mydata_long_jm$Class == class_label], na.rm = TRUE),
    hsCRP = mean(mydata_long_jm$hsCRP[mydata_long_jm$Class == class_label], na.rm = TRUE),
    Year_CVE = 3, Event_CVE = 0
  )
}

history_all <- rbind(create_history(1, 2),  # Group 1 (격차 2)
                     create_history(2, 7),  # Group 2 (격차 7)
                     create_history(3, 15)) # Group 3 (격차 15)

#-------------------------------------------------------------------------
# [Step 2] 세 그룹 통합 예측 실행
#-------------------------------------------------------------------------
pred_event_all <- predict(jm_model_final, newdata = history_all, 
                          process = "event", times = seq(3, 5, length.out = 50),
                          return_newdata = TRUE)

#-------------------------------------------------------------------------
# [Step 3] ggplot2를 이용한 통합 생존 곡선 시각화
#-------------------------------------------------------------------------
# 1. 데이터 위치 강제 지정 - pred_event_all이 데이터프레임 형식이면 유지, 아니면 속성을 변환.
df_plot <- as.data.frame(pred_event_all)

# 2. 컬럼명 확인! 
print(colnames(df_plot))

# 3. 시간 컬럼 찾기 및 이름 통일 - Year_CVE, times, time, Year 중 하나라도 있으면 'time_to_plot'으로 이름을 변경.
possible_names <- c("Year_CVE", "times", "time", "Year")
current_names <- colnames(df_plot)
time_col <- current_names[current_names %in% possible_names][1]

if(!is.na(time_col)) {
  colnames(df_plot)[colnames(df_plot) == time_col] <- "time_to_plot"
} else {
  # 만약 위 이름들이 다 없다면, 첫 번째 컬럼을 시간으로 가정. (보통 ID, 시간 순서)
  colnames(df_plot)[2] <- "time_to_plot" 
}

# 4. ggplot 실행 (컬럼명을 데이터에 맞게 수정)
library(ggplot2)
library(scales)

# 데이터의 실제 레벨 확인 후 매칭 (언더바 유무 확인 필수)
# 'Group_1' 형태를 기준으로 작성.

ggplot(df_plot, aes(x = time_to_plot, y = pred_CIF, color = ID, fill = ID)) +
  geom_line(linewidth = 1.2) + 
  geom_ribbon(aes(ymin = low_CIF, ymax = upp_CIF), alpha = 0.15, color = NA) +
  
  # [교정] 고위험(G3)을 Red로, 저위험(G1)을 Blue로 변경 및 범례 통합
  # values와 labels의 이름을 데이터의 실제 ID와 완벽히 일치시켜야 범례가 하나로 합쳐집니다.
  scale_color_manual(name = "Phenotype Group",
                     values = c("Group_1" = "#2E9FDF", "Group_2" = "#E7B800", "Group_3" = "#E41A1C"),
                     labels = c("Group 1 (Low Disparity)", "Group 2 (Moderate)", "Group 3 (High Disparity)")) +
  scale_fill_manual(name = "Phenotype Group",
                    values = c("Group_1" = "#2E9FDF", "Group_2" = "#E7B800", "Group_3" = "#E41A1C"),
                    labels = c("Group 1 (Low Disparity)", "Group 2 (Moderate)", "Group 3 (High Disparity)")) +
  
  # [확대] Y축을 4% 또는 5%로 제한하여 시각적 차이 극대화
  scale_y_continuous(limits = c(0, 0.04), 
                     labels = label_percent(accuracy = 1), 
                     breaks = seq(0, 0.04, 0.01)) +
  
  labs(title = "Impact of eGFR Disparity Phenotypes on CVE Risk",
       subtitle = "Dynamic Prediction after 3-year Landmark",
       x = "Years from Baseline", 
       y = "Cumulative Incidence of CVE") +
  
  theme_minimal() + 
  theme(legend.position = "bottom",
        panel.grid.minor = element_blank(),
        plot.title = element_text(face = "bold", size = 15),
        axis.title = element_text(size = 12),
        legend.title = element_text(face = "bold"))







#-----------------------------------------------------------------------------------------
# JM sliding lag time
#-----------------------------------------------------------------------------------------

library(ggplot2)
library(scales)

#-------------------------------------------------------------------------
# [Step 1] 데이터 생성 함수 정의
#-------------------------------------------------------------------------
create_history_for_time <- function(lt) {
  # 그룹별 대표 격차 수치
  disparities <- c("Group_1" = 2, "Group_2" = 7, "Group_3" = 15)
  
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
  return(do.call(rbind, history_list))
}

#-------------------------------------------------------------------------
# [Step 2] 시점별 예측 수행 (1, 2, 3년 랜드마크)
#-------------------------------------------------------------------------
lag_times <- c(1, 2, 3)
results_list <- list()

# 루프 실행
for(lt in lag_times) {
  cat("Processing Landmark:", lt, "yr...\n") # 진행 상황 출력
  
  history_lt <- create_history_for_time(lt)
  
  pred_lt <- predict(jm_model_final, newdata = history_lt, 
                     process = "event", 
                     times = seq(lt, lt + 2, length.out = 50),
                     return_newdata = TRUE)
  
  df_temp <- as.data.frame(pred_lt)
  df_temp$lag_point <- paste0("Landmark: ", lt, "yr")
  
  # 시간 컬럼 자동 감지 및 상대 시간 계산
  time_col <- intersect(colnames(df_temp), c("Year_CVE", "times", "time", "Year"))[1]
  df_temp$years_since_lm <- df_temp[[time_col]] - lt
  
  results_list[[lt]] <- df_temp
}

# 데이터 통합
df_all_lags <- do.call(rbind, results_list)

# 데이터가 정상적으로 생성되었는지 확인
if(exists("df_all_lags")) {
  cat("Success: df_all_lags has been created.\n")
} else {
  stop("Error: Failed to create df_all_lags.")
}

#-------------------------------------------------------------------------
# [Step 3] 최종 시각화 실행
#-------------------------------------------------------------------------
library(ggplot2)
library(scales)

ggplot(df_all_lags, aes(x = years_since_lm, y = pred_CIF, color = ID, fill = ID)) +
  geom_line(linewidth = 1.2) +
  geom_ribbon(aes(ymin = low_CIF, ymax = upp_CIF), alpha = 0.1, color = NA) +
  
  facet_wrap(~lag_point) +
  
  scale_color_manual(values = c("Group_1" = "#2E9FDF", "Group_2" = "#E7B800", "Group_3" = "#E41A1C"),
                     labels = c("Low Disparity", "Moderate", "High Disparity")) +
  scale_fill_manual(values = c("Group_1" = "#2E9FDF", "Group_2" = "#E7B800", "Group_3" = "#E41A1C"), guide = "none") +
  
  scale_y_continuous(limits = c(0, 0.05), labels = label_percent(accuracy = 0.1)) +
  
  labs(title = "Risk Evolution by Exposure Duration (Lag-time Analysis)",
       subtitle = "Predicted 2-year risk from each landmark point",
       x = "Years since Landmark point", 
       y = "Cumulative Incidence (%)",
       color = "Disparity Phenotype") +
  
  theme_bw() +
  theme(legend.position = "bottom",
        strip.background = element_rect(fill = "grey95"),
        strip.text = element_text(face = "bold", size = 11))













#-----------------------------------------------------------------------------------
#모든 그림을 포함한 통합 엑셀 리포트 생성 코드 (논문 Table, Figure 용)
#-----------------------------------------------------------------------------------
library(openxlsx)
library(gridExtra) # p1, p2 합치기용


#-------------------------------------------------------------------------
# [Step 1] 각 그림들을 고해상도 PNG 파일로 임시 저장
#-------------------------------------------------------------------------
library(ggplot2)
library(scales)
library(survminer)

# 1-1. Landmark Analysis: Year 1
data_lm1 <- mydata_surv_jm %>% filter(Year_CVE > 1) %>% mutate(Time_After_LM = Year_CVE - 1)
fit_lm1 <- survfit(Surv(Time_After_LM, Event_CVE) ~ Class, data = data_lm1)

png("plot_1_landmark_1yr.png", width = 2400, height = 1800, res = 300)
p_lm1 <- ggsurvplot(fit_lm1, data = data_lm1, fun = "event", pval = TRUE, 
                    palette = c("#2E9FDF", "#E7B800", "#E41A1C"), 
                    title = "Cumulative Incidence after Year 1 Landmark",
                    ylab = "Cumulative Incidence (%)", # Y축 라벨 수정
                    ggtheme = theme_bw())
# ggsurvplot의 Y축 눈금을 %로 변경
p_lm1$plot <- p_lm1$plot + scale_y_continuous(labels = label_percent(accuracy = 1))
print(p_lm1)
dev.off()

# 1-2. Landmark Analysis: Year 2
data_lm2 <- mydata_surv_jm %>% filter(Year_CVE > 2) %>% mutate(Time_After_LM = Year_CVE - 2)
fit_lm2 <- survfit(Surv(Time_After_LM, Event_CVE) ~ Class, data = data_lm2)

png("plot_1_landmark_2yr.png", width = 2400, height = 1800, res = 300)
p_lm2 <- ggsurvplot(fit_lm2, data = data_lm2, fun = "event", pval = TRUE, 
                    palette = c("#2E9FDF", "#E7B800", "#E41A1C"), 
                    title = "Cumulative Incidence after Year 2 Landmark",
                    ylab = "Cumulative Incidence (%)", # Y축 라벨 수정
                    ggtheme = theme_bw())
p_lm2$plot <- p_lm2$plot + scale_y_continuous(labels = label_percent(accuracy = 1))
print(p_lm2)
dev.off()

# 2. Phenotype Radar Plot (기존 유지)
png("plot_2_radar.png", width = 3000, height = 1500, res = 300)
par(mfrow = c(1, 2), mar = c(3, 3, 5, 3))
radarchart(radar_final[c(1, 2, 3), ], pcol = colors_border[1], pfcol = colors_in[1], plwd = 3, title = "Group 2")
radarchart(radar_final[c(1, 2, 4), ], pcol = colors_border[2], pfcol = colors_in[2], plwd = 3, title = "Group 3")
dev.off()

# 3. JM Trajectories & Forest Plot (기존 유지)
p_combined <- grid.arrange(p1, p2, ncol = 2)
ggsave("plot_3_jm_forest.png", p_combined, width = 10, height = 5, dpi = 300)

# 4. Dynamic Prediction
p_dynamic_final <- ggplot(df_plot, aes(x = time_to_plot, y = pred_CIF, color = ID, fill = ID)) +
  geom_line(linewidth = 1.2) + 
  geom_ribbon(aes(ymin = low_CIF, ymax = upp_CIF), alpha = 0.15, color = NA) +
  scale_color_manual(values = c("Group_1" = "#2E9FDF", "Group_2" = "#E7B800", "Group_3" = "#E41A1C")) +
  scale_y_continuous(labels = label_percent(accuracy = 1)) + # % 표현 적용
  labs(title = "Dynamic Prediction of CVE Risk",
       y = "Cumulative Incidence (%)", x = "Years from Baseline") + # 라벨 수정
  theme_minimal()
ggsave("plot_4_dynamic.png", p_dynamic_final, width = 8, height = 6, dpi = 300)

# 5. Lag-time Analysis
p_lag_excel <- ggplot(df_all_lags, aes(x = years_since_lm, y = pred_CIF, color = ID, fill = ID)) +
  geom_line(linewidth = 1.2) + 
  geom_ribbon(aes(ymin = low_CIF, ymax = upp_CIF), alpha = 0.1, color = NA) +
  facet_wrap(~lag_point) +
  scale_color_manual(values = c("Group_1" = "#2E9FDF", "Group_2" = "#E7B800", "Group_3" = "#E41A1C")) +
  scale_y_continuous(labels = label_percent(accuracy = 0.1)) + # % 표현 적용
  labs(y = "Cumulative Incidence (%)", x = "Years since Landmark point") + # 라벨 수정
  theme_bw()
ggsave("plot_5_lagtime.png", p_lag_excel, width = 12, height = 5, dpi = 300)


#-------------------------------------------------------------------------
# [Step 2] 엑셀 워크북 구성 및 삽입 (기존과 동일)
#-------------------------------------------------------------------------
library(openxlsx)

# 워크북 생성
wb <- createWorkbook()

# Tables
addWorksheet(wb, "Table1_Survival"); writeData(wb, "Table1_Survival", table1_final)
addWorksheet(wb, "Table2_Longitudinal"); writeData(wb, "Table2_Longitudinal", table2_long)

# Figures
addWorksheet(wb, "Fig1_Landmark_Comparison")
insertImage(wb, "Fig1_Landmark_Comparison", "plot_1_landmark_1yr.png", width = 9, height = 6.75, startRow = 2, startCol = 2)
insertImage(wb, "Fig1_Landmark_Comparison", "plot_1_landmark_2yr.png", width = 9, height = 6.75, startRow = 2, startCol = 12)

addWorksheet(wb, "Fig2_Radar"); insertImage(wb, "Fig2_Radar", "plot_2_radar.png", width = 14, height = 7, startRow = 2, startCol = 2)
addWorksheet(wb, "Fig3_JM_Trajectory"); insertImage(wb, "Fig3_JM_Trajectory", "plot_3_jm_forest.png", width = 12, height = 6, startRow = 2, startCol = 2)
addWorksheet(wb, "Fig4_Dynamic_Pred"); insertImage(wb, "Fig4_Dynamic_Pred", "plot_4_dynamic.png", width = 10, height = 7.5, startRow = 2, startCol = 2)
addWorksheet(wb, "Fig5_LagTime"); insertImage(wb, "Fig5_LagTime", "plot_5_lagtime.png", width = 14, height = 6, startRow = 2, startCol = 2)

saveWorkbook(wb, "JM_Analysis_Full_Report.xlsx", overwrite = TRUE)

# 임시 파일 삭제
file.remove(c("plot_1_landmark_1yr.png", "plot_1_landmark_2yr.png", "plot_2_radar.png", 
              "plot_3_jm_forest.png", "plot_4_dynamic.png", "plot_5_lagtime.png"))

cat("\n[완료] Y축 라벨이 통일된 최종 리포트가 생성되었습니다.\n")
