rm(list=ls())

getwd()

#---------------------------------------------------------------------------------------------------------
# Data Load
data_L <- read.csv("data_L5.csv")
library(dplyr)


# 관찰기간 1년 이상
data_L <- data_L %>%  filter(data_L$Month_Death >=12)    ## N=2086

head(data_L)


# Baseline BMI/wst/WHR  missing 제외 
table(is.na(data_L$eGFR))     ## N=0
table(is.na(data_L$eGFR_CYS))     ## N=183
table(is.na(data_L$BMI))    ## N=15
table(is.na(data_L$WHR))     ## N=141

library(dplyr)

data_L <- data_L %>%  filter(!is.na(data_L$eGFR), !is.na(data_L$eGFR_CYS), !is.na(data_L$BMI), !is.na(data_L$WHR) )   ## N=1772



## eGFR - eGFR_CYS ---> eGFR_Cr_Cys 만들기 (baseline, 6M, 1Y, 2Y......10Y)


library(dplyr)

suffixes <- c("", "M6", paste0("Y", 1:10))

data_L <- data_L %>%
  mutate(
    !!!setNames(
      lapply(suffixes, function(s) {
        eGFR_col     <- paste0("eGFR", ifelse(s == "", "", paste0("_", s)))
        eGFR_CYS_col <- paste0("eGFR_CYS", ifelse(s == "", "", paste0("_", s)))
        data_L[[eGFR_col]] - data_L[[eGFR_CYS_col]]
      }),
      paste0("eGFR_Cr_Cys", ifelse(suffixes == "", "", paste0("_", suffixes)))
    )
  )





library(dplyr)


data_eGFR_Cr_Cys <- data_L %>% select (ID, eGFR_Cr_Cys, eGFR_Cr_Cys_M6, eGFR_Cr_Cys_Y1, eGFR_Cr_Cys_Y2, eGFR_Cr_Cys_Y3, eGFR_Cr_Cys_Y4, eGFR_Cr_Cys_Y5, 
                                       eGFR_Cr_Cys_Y6, eGFR_Cr_Cys_Y7, eGFR_Cr_Cys_Y8, eGFR_Cr_Cys_Y9, eGFR_Cr_Cys_Y10)
head(data_eGFR_Cr_Cys)


# 기존 data를 ID 기준으로 eGFR_Cr_Cys 측정 시점을 long format으로 변경
library(tidyr)
data_eGFR_Cr_Cys <- pivot_longer(data=data_eGFR_Cr_Cys, cols=-ID, names_to = 'time', values_to = c('eGFR_Cr_Cys'))


# data 정리
data <- data.frame(data_eGFR_Cr_Cys)
data$Year<- ifelse(data$time == "eGFR_Cr_Cys", 0, 
            ifelse(data$time == "eGFR_Cr_Cys_M6", 0.5, 
            ifelse(data$time == "eGFR_Cr_Cys_Y1", 1,
            ifelse(data$time == "eGFR_Cr_Cys_Y2", 2,
            ifelse(data$time == "eGFR_Cr_Cys_Y3", 3,
            ifelse(data$time == "eGFR_Cr_Cys_Y4", 4,
            ifelse(data$time == "eGFR_Cr_Cys_Y5", 5,
            ifelse(data$time == "eGFR_Cr_Cys_Y6", 6,
            ifelse(data$time == "eGFR_Cr_Cys_Y7", 7, 
            ifelse(data$time == "eGFR_Cr_Cys_Y8", 8, 
            ifelse(data$time == "eGFR_Cr_Cys_Y9", 9, 
            ifelse(data$time == "eGFR_Cr_Cys_Y10", 10, 999))))))))))))



data <- data %>% select (ID, Year, eGFR_Cr_Cys)



##############################################################################
# Package 'gbmt', October 13, 2022
# https://cran.r-project.org/web/packages/gbmt/gbmt.pdf
##############################################################################

#install.packages("gbmt")   
library(gbmt)


##############################################################################
# Estimation of a group-based multivariate trajectory model
##############################################################################


# model with 2 degrees and 3 groups using the raw dataset
# - log ratio to the mean is used as normalisation (scaling=4), thus values
# represent relative changes with respect to individual (ID) averages (see Magrini, 2022)
# - by default = standardization (scaling=2), no normalisation (signaling = 0) is used.
# EM (expectation maximum) iteration : default 1000, maxit = 10회로 model 확인하고, 최종 simulation 1000회로 시행
m3_2 <- gbmt(x.names="eGFR_Cr_Cys", unit="ID", time="Year", d=2, ng=3, data=data, scaling=0, maxit = 10)


# resulting groups
m3_2$assign.list
m3_2$assign

# estimated group trajectories
m3_2$fitted

# summary of regressions by group
summary(m3_2)

# fit a model with 2 groups
m2_2 <- gbmt(x.names="eGFR_Cr_Cys", unit="ID", time="Year", d=2, ng=2, data=data, scaling=0, maxit = 10)

# fit a model with 4 groups
m4_2 <- gbmt(x.names="eGFR_Cr_Cys", unit="ID", time="Year", d=2, ng=4, data=data, scaling=0, maxit = 10)

# fit a model with 5 groups
m5_2 <- gbmt(x.names="eGFR_Cr_Cys", unit="ID", time="Year", d=2, ng=5, data=data, scaling=0, maxit = 10)

# fit a model with 6 groups
m6_2 <- gbmt(x.names="eGFR_Cr_Cys", unit="ID", time="Year", d=2, ng=6, data=data, scaling=0, maxit = 10)

# fit a model with 7 groups
m7_2 <- gbmt(x.names="eGFR_Cr_Cys", unit="ID", time="Year", d=2, ng=7, data=data, scaling=0, maxit = 10)

rbind(m2_2$ic, m3_2$ic, m4_2$ic, m5_2$ic, m6_2$ic, m7_2$ic) ## comparison


# Statistical metrics of model selection
metrics <- data.frame(rbind(m2_2$ic, m3_2$ic, m4_2$ic, m5_2$ic, m6_2$ic, m7_2$ic))
metrics$traj <- c(2:7)
plot(metrics$aic, x = metrics$traj,
     main = "Statistical metrics for model selection",
     xlab = "Number of trajectories", ylab = "Values of model fit", type = "o", col = "red")
lines (metrics$bic, x = metrics$traj, type = "o", col = "orange")
lines (metrics$caic, x = metrics$traj, type = "o", col = "blue")
lines (metrics$hqic, x = metrics$traj, type = "o", col = "green")
lines (metrics$ssbic, x = metrics$traj, type = "o", col = "gray")
legend(5.8, -24090, c("AIC", "BIC", "cAIC", "hQIC", "ssBIC"), 
       cex = 0.8, col = c("red", "orange", "blue", "green", "gray"), pch = 21, lty = 1, lwd = 2)

# AIC, BIC, CAIC, SSBIC, HQIC : 낮을수록 적절한 모델 (m5_2 선택)


##############################################################################
# Graphics for a group-based multivariate trajectory model
##############################################################################

# group trajectories including 5 steps ahead prediction
mar0 <- c(3.1, 2.55, 3.1, 1.2)
plot(m6_2, n.ahead=0, col = c("red", "orange", "blue", "green", "gray", "black"), transparency = 100, 
     xlab = "Time (years)", ylab = expression(eGFR_SCr - eGFR_Cystatin-C  ~ ml/min/1.73~m^2), titles = "Trajectories") ## overlapped groups



plot(m5_2, n.ahead=0, col = c("red", "orange", "blue", "black", "green"), conf=0.95, transparency = 100,
     xlab = "Time (years)", ylab = expression(eGFR_SCr - eGFR_Cystatin-C  ~ ml/min/1.73~m^2), titles = "Trajectories") ## overlapped groups



plot(m4_2, n.ahead=0, col = c("red", "orange", "blue", "black"), conf=0.95, transparency = 100,
     xlab = "Time (years)", ylab = expression(eGFR_SCr - eGFR_Cystatin-C  ~ ml/min/1.73~m^2), titles = "Trajectories") ## overlapped groups



plot(m5_2, group=1, n.ahead=0, mar=mar0, ylim = c(0.6, 1.2)) ## group 1 
plot(m5_2, group=2, n.ahead=0, mar=mar0, ylim = c(0.6, 1.2)) ## group 2 
plot(m5_2, group=3, n.ahead=0, mar=mar0, ylim = c(0.6, 1.2)) ## group 3 
plot(m5_2, group=4, n.ahead=0, mar=mar0, ylim = c(0.6, 1.2)) ## group 4 
plot(m5_2, group=5, n.ahead=0, mar=mar0, ylim = c(0.6, 1.2)) ## group 5 




# same scale to ease comparisons
plot(m5_2, n.ahead=0, mar=mar0, equal.scale=TRUE, transparency = 100)
plot(m5_2, group=1, n.ahead=0, mar=mar0, equal.scale=TRUE, trim=0.05)
plot(m5_2, group=2, n.ahead=0, mar=mar0, equal.scale=TRUE, trim=0.05)
plot(m5_2, group=3, n.ahead=0, mar=mar0, equal.scale=TRUE, trim=0.05)
plot(m5_2, group=4, n.ahead=0, mar=mar0, equal.scale=TRUE, trim=0.05)
plot(m5_2, group=5, n.ahead=0, mar=mar0, equal.scale=TRUE, trim=0.05)






#########################################################################################################
# 다른 분석을 위해 assign 변수를 추출해서 원래 데이터에 class 변수 생성
#(1) M5로 분석
#########################################################################################################

plot(m5_2, n.ahead=0, col = c("red", "orange", "blue", "black", "green"), conf=0.95, transparency = 100,
     xlab = "Time (years)", ylab = expression(eGFR_SCr - eGFR_Cystatin-C  ~ ml/min/1.73~m^2), titles = "Trajectories") ## overlapped groups



m5_2$assign.list

assign <- data.frame(as.numeric(m5_2$assign))

data_L$traj_eGFR_Cr_Cys <- m5_2$assign


# 결과 확인
head(data_L)
table(data_L$traj_eGFR_Cr_Cys)

##  1   2   3   4   5 
#  482 209 366 373 342 





#########################################################################################################
# 다른 분석을 위해 assign 변수를 추출해서 원래 데이터에 class 변수 생성
# (2) M4로 분석
#########################################################################################################

plot(m4_2, n.ahead=0, col = c("red", "orange", "blue", "black"), conf=0.95, transparency = 100,
     xlab = "Time (years)", ylab = expression(eGFR_SCr - eGFR_Cystatin-C  ~ ml/min/1.73~m^2), titles = "Trajectories") ## overlapped groups



m4_2$assign.list

assign <- data.frame(as.numeric(m4_2$assign))

data_L$traj_eGFR_Cr_Cys <- m4_2$assign


# 결과 확인
head(data_L)
table(data_L$traj_eGFR_Cr_Cys)

##  1   2   3   4  
#  462 322 513 475 






#########################################################################################################
# 다른 분석을 위해 assign 변수를 추출해서 원래 데이터에 class 변수 생성
# (3) M3로 분석 
#########################################################################################################

plot(m3_2, n.ahead=0, col = c("red", "orange", "blue"), conf=0.95, transparency = 100,
     xlab = "Time (years)", ylab = expression(eGFR_SCr - eGFR_Cystatin-C  ~ ml/min/1.73~m^2), titles = "Trajectories") ## overlapped groups



m3_2$assign.list

assign <- data.frame(as.numeric(m3_2$assign))

data_L$traj_eGFR_Cr_Cys <- m3_2$assign


# 결과 확인
head(data_L)
table(data_L$traj_eGFR_Cr_Cys)

##  1   2   3     
#  456 545 771  



# Class 재설정 : Class 1--> eGFR_SCr < eGFR_Cystatin,  Class 2 --> eGFR_SCr==eGFR_Cystatin, Class 3 --> eGFR_SCr > eGFR_Cystatin
# Class 1 -> Class 1
# Class 3 -> Class 2 
# Class 2 -> Class 3




data_L$traj_eGFR_Cr_Cys <- ifelse (data_L$traj_eGFR_Cr_Cys == 1, 1, 
                           ifelse (data_L$traj_eGFR_Cr_Cys == 2, 3, 2))
                          

table(data_L$traj_eGFR_Cr_Cys)

##  1   2   3     
#  456 771 545 


class(data_L$traj_eGFR_Cr_Cys)

data_L$Class <- data_L$traj_eGFR_Cr_Cys

table(data_L$Class)






############################################################################################
# 생존곡선그리기
# https://rpubs.com/KOSUNGWOO/855450
############################################################################################

## 1. CVE

#install.packages(c("survival", "rms"))
library(survival)
library(rms)


mydata <- data_L
mydata
head(mydata)


mydata$time <- as.numeric(mydata$Month_CVE)
mydata$event <- as.numeric(mydata$Event_CVE)  

attach(mydata)

## Create a survival vector
require(rms)
mydata$Surv <- Surv(time, event==1)


mydata$Class <- as.factor(mydata$Class)



## 그룹별 예측된 생존 곡선

library(survminer)
fit_group <- survfit(Surv(time, event) ~ Class, data = mydata)

ggsurvplot(fit_group, data = mydata, 
           conf.int = FALSE,     # 신뢰구간 포함
           pval = TRUE,         # p-value 표시
           risk.table = TRUE,   # 리스크 테이블 추가
           ggtheme = theme_classic ()+
             theme(axis.title = element_text(size = 15)),  # X, Y 축 라벨 둘 다 키우기 (Y축 라벨만 키울때는 theme(axis.title.y = element_text(size = 16)))
           legend.labs = c("Group 1", "Group 2", "Group 3"),  # 범례 라벨 설정
           legend.title = "",   #  "Strata" 제거
           xlab = "Time (months)", ylab = "eMACE-free  Probability",
           xlim = c(0, 120), break.time.by = 12,
           palette = c("red", "orange", "blue"))  # 색상 설정




# WHR  그룹별 예측된 누적 발생 곡선 (fun = "event")

ggsurvplot(fit_group, data = mydata, 
           fun = "event",   # 'event' 옵션을 사용하여 1 - 생존 확률(CIF) 계산
           conf.int = F, # 신뢰구간 표시
           conf.int.alpha =0.1,
           pval = TRUE,     # p-value 표시
           censor = F, # Censoring 표시
           size = 1.2, # 선굵기
           risk.table = TRUE,   # 리스크 테이블 추가
           ggtheme = theme_classic ()+
             theme(axis.title = element_text(size = 15)),  # X, Y 축 라벨 둘 다 키우기 (Y축 라벨만 키울때는 theme(axis.title.y = element_text(size = 16)))
           legend.labs = c("Group 1", "Group 2", "Group 3"),  # 범례 라벨 설정
           legend.title = "",   #  "Strata" 제거
           xlab = "Time (months)", ylab = "Cumulative Incidence of eMACE",
           xlim = c(0, 120), break.time.by = 12,
           palette = c("red", "orange", "blue"))  # 색상 설정






############################################################################################
# Cox Regressional analyses
# 1. CVE
############################################################################################


#install.packages(c("survival", "rms"))
library(survival)
library(rms)


mydata$time <- as.numeric(mydata$Month_CVE)
mydata$event <- as.numeric(mydata$Event_CVE)  

attach(mydata)

## Create a survival vector
require(rms)
mydata$Surv <- Surv(time, event==1)


#****Reference를 1이 아닌 그룹으로 변경해서 분석할때 

mydata$Class <- relevel(mydata$Class, ref="1")


## (1) Cox Model_crude
coxph.crude <- coxph(Surv ~ Class, data=mydata)
coxph.crude
summary(coxph.crude)


library(gtsummary)


coxph.crude_table <- tbl_regression(coxph.crude, exponentiate = TRUE, 
                                    estimate_fun = ~style_ratio(., digits = 3), 
                                    pvalue_fun = ~style_pvalue(., digits = 3))

coxph.crude_table

coxph.crude_table %>% 
  modify_header(label ~ "**Variables**")



library(gt)
gtsave(as_gt(coxph.crude_table), "table.png")






## (2) Adjusted_Model

#****Reference를 1이 아닌 그룹으로 변경해서 분석할때 

mydata$Class <- relevel(mydata$Class, ref="1")


#(2-1) : Full-model ***


coxph.adjusted <- coxph(Surv ~ Class+Age+Sex+Smoking+WHR+BMI+CVD+DM+HTN+eGFR+eGFR_CYS+
                          RAS+CCB+BB+Statin+DIU+UPCR+Hb+Alb+Chole+hsCRP, data=mydata)
coxph.adjusted
summary(coxph.adjusted)

# Class 3 vs Class 1(ref) : HR 1.752, P=0.074
# Class 3 vs Class 2(ref) : HR 1,528, P=0.060



#(2-2) : Full-model에서 BMI 제외 

coxph.adjusted <- coxph(Surv ~ Class+Age+Sex+Smoking+WHR+CVD+DM+HTN+eGFR+eGFR_CYS+
                          RAS+CCB+BB+Statin+DIU+UPCR+Hb+Alb+Chole+hsCRP, data=mydata)
coxph.adjusted
summary(coxph.adjusted)

# Class 3 vs Class 1(ref) : HR 1.754, P=0.071
# Class 3 vs Class 2(ref) : HR 1,578, P=0.044



#(2-3) : Full-model에서 CRP 제외 


coxph.adjusted <- coxph(Surv ~ Class+Age+Sex+Smoking+WHR+BMI+CVD+DM+HTN+eGFR+eGFR_CYS+
                          RAS+CCB+BB+Statin+DIU+UPCR+Hb+Alb+Chole, data=mydata)
coxph.adjusted
summary(coxph.adjusted)

# Class 3 vs Class 1(ref) : HR 1.828, P=0.049
# Class 3 vs Class 2(ref) : HR 1.469, P=0.077



#(2-4) : Full-model + FERRITIN 


coxph.adjusted <- coxph(Surv ~ Class+Age+Sex+Smoking+WHR+BMI+CVD+DM+HTN+eGFR+eGFR_CYS+
                          RAS+CCB+BB+Statin+DIU+UPCR+Hb+Alb+Chole+hsCRP+FERR, data=mydata)
coxph.adjusted
summary(coxph.adjusted)

# Class 3 vs Class 1(ref) : HR 1.747, P=0.074
# Class 3 vs Class 2(ref) : HR 1.567, P=0.047


#(2-5) : Full-model + FERRITIN +NEUT_B0


coxph.adjusted <- coxph(Surv ~ Class+Age+Sex+Smoking+WHR+BMI+CVD+DM+HTN+eGFR+eGFR_CYS+
                          RAS+CCB+BB+Statin+DIU+UPCR+Hb+Alb+Chole+hsCRP+FERR+NEUT_B0, data=mydata)
coxph.adjusted
summary(coxph.adjusted)

# Class 3 vs Class 1(ref) : HR 1.853, P=0.062
# Class 3 vs Class 2(ref) : HR 1.395, P=0.167





library(gtsummary)

coxph.adjusted_table <- tbl_regression(coxph.adjusted, exponentiate = TRUE, 
                                       estimate_fun = ~style_ratio(., digits = 3), 
                                       pvalue_fun = ~style_pvalue(., digits = 3))

coxph.adjusted_table

coxph.adjusted_table %>% 
  modify_header(label ~ "**Variables**")




library(gt)
gtsave(as_gt(coxph.adjusted_table), "table.png")



#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
# GBTM - Trajectrory grouping 변수로 저장하기 


m6_2$assign.list
assign <- data.frame(as.numeric(m6_2$assign))
data_L$traj_eGFR_Cr_Cys_m6 <- m6_2$assign

m5_2$assign.list
assign <- data.frame(as.numeric(m5_2$assign))
data_L$traj_eGFR_Cr_Cys_m5 <- m5_2$assign

m4_2$assign.list
assign <- data.frame(as.numeric(m4_2$assign))
data_L$traj_eGFR_Cr_Cys_m4 <- m4_2$assign

m3_2$assign.list
assign <- data.frame(as.numeric(m3_2$assign))
data_L$traj_eGFR_Cr_Cys_m3 <- m3_2$assign

## data_L$Class <- data_L$traj_eGFR_Cr_Cys_m6....로 변경해서 사용 

# Create output data table
write.csv(data_L, file="data_L5_eGFR_Cr_Cys_Trajectory.csv", row.names = FALSE)



#++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
#+ (1) Baseline table & PWV 비교 (MPWV)
#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++


library(moonBook)



res <-mytable(Class ~ Age+Sex+Smoking+WHR+BMI+CVD+DM+HTN+eGFR+eGFR_CYS+
                RAS+CCB+BB+Statin+DIU+UPCR+Hb+Alb+Chole+hsCRP+FERR+NEUT_B0+
                UNA+UK+UCR+UNA_CR+UK_CR+UPCR+UACR+
                TG+LDL+HDL+UA+Ca+P+ALP+TB+FBS+HbA1c+
                HPWV+RPWV+LPWV+MPWV+HPWV_Y4+RPWV_Y4+LPWV_Y4+MPWV_Y4+
                Delta_MPWV+Delta_RPWV+Delta_LPWV+Delta_HPWV, data = mydata, 
              method = 3,            ## Method option,  1 : mean ± SD / 2: median (IQR) / 3: 자동선택 (추천)
              digits = 2) 


print (res)



## **Linear Mixed Model(LMM)**로 MPWV 변화 차이 비교 



library(tidyr)
library(lmerTest)
library(emmeans)
library(dplyr)


###. Class reference = 2으로 변경시... 

mydata$Class <- factor(mydata$Class)
mydata$Class <- relevel(mydata$Class, ref = "2")


#1. Long format 변환 (필수)

mydata_long <- pivot_longer(
  mydata,
  cols = c(MPWV, MPWV_Y4),
  names_to = "Time",
  values_to = "MPWV"
)

mydata_long$Time <- ifelse(mydata_long$Time == "MPWV", 0, 4)
mydata_long$Time <- as.numeric(mydata_long$Time)


#2. Crude model (비보정 LMM)

model_crude <- lmer(
  MPWV ~ Class * Time + (1 | ID),
  data = mydata_long
)


summary(model_crude)
anova(model_crude)



# 3. adjusted model
model_adj <- lmer(MPWV ~ Class * Time + Age + Sex + Smoking + HTN + DM + (1 | ID),
                  data = mydata_long)


summary(model_adj)
anova(model_adj, type = 3)



#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
#+ interaction plot (ggplot2 + emmeans)
#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++


library(lmerTest)
library(emmeans)
library(ggplot2)


# 1. Crude model

model_crude <- lmer(
  MPWV ~ Class * Time + (1 | ID),
  data = mydata_long
)


# 2. Crude EMM 계산

library(emmeans)

emm_crude <- emmeans(model_crude, ~ Class * Time)
emm_crude_df <- as.data.frame(emm_crude)


# 3. Time 라벨 정리 (adjusted와 동일)

emm_crude_df$Time <- factor(emm_crude_df$Time,
                            levels = c(0, 4),
                            labels = c("Baseline", "Year 4"))


# Crude interaction plot (기본형)

library(ggplot2)

ggplot(emm_crude_df, aes(x = Time, y = emmean, color = Class, group = Class)) +
  geom_line(linewidth = 1) +
  geom_point(size = 3) +
  geom_errorbar(aes(ymin = emmean - SE,
                    ymax = emmean + SE),
                width = 0.15) +
  labs(
    x = "Time",
    y = "Crude MPWV (EMM)",
    color = "Class"
  ) +
  theme_classic(base_size = 14)


# Crude (논문용 깔끔 버전)


ggplot(emm_crude_df, aes(x = Time, y = emmean, color = Class, group = Class)) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 3) +
  geom_errorbar(aes(ymin = emmean - SE,
                    ymax = emmean + SE),
                width = 0.1) +
  labs(
    x = "Time (Baseline vs Year 4)",
    y = "Crude MPWV (least-squares mean)",
    color = "Class"
  ) +
  theme_minimal(base_size = 15) +
  theme(
    legend.position = "right"
  )



#++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
#
# adjusted model

model_adj <- lmer(
  MPWV ~ Class * Time + Age + Sex + Smoking + HTN + DM + (1 | ID),
  data = mydata_long
)


# Estimated Marginal Means (핵심)

emm <- emmeans(model_adj, ~ Class * Time)
emm_df <- as.data.frame(emm)


# Time 라벨 정리 (추천)

emm_df$Time <- factor(emm_df$Time,
                      levels = c(0, 4),
                      labels = c("Baseline", "Year 4"))


# Interaction plot (기본형)

ggplot(emm_df, aes(x = Time, y = emmean, color = Class, group = Class)) +
  geom_line(linewidth = 1) +
  geom_point(size = 3) +
  geom_errorbar(aes(ymin = emmean - SE,
                    ymax = emmean + SE),
                width = 0.15) +
  labs(
    x = "Time",
    y = "Adjusted MPWV (EMM)",
    color = "Class"
  ) +
  theme_classic(base_size = 14)


# 논문용 (추천 버전: 더 깔끔한 스타일)

ggplot(emm_df, aes(x = Time, y = emmean, color = Class, group = Class)) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 3) +
  geom_errorbar(aes(ymin = emmean - SE,
                    ymax = emmean + SE),
                width = 0.1) +
  labs(
    x = "Time (Baseline vs Year 4)",
    y = "Adjusted MPWV (least-squares mean)",
    color = "Class"
  ) +
  theme_minimal(base_size = 15) +
  theme(
    legend.position = "right"
  )

### Plot 해석 

# 1. 선의 기울기 : MPWV 변화 속도
# 2. 선 간 간격 : Class 간 baseline 차이
# 3. 선이 벌어짐/평행 : interaction 존재 여부





#++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
# (2) Linear Mixed Model(LMM) : hsCRP
#++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

library(tidyr)
library(lmerTest)
library(emmeans)
library(dplyr)


###. Class reference = 2으로 변경시... 

mydata$Class <- factor(mydata$Class)
mydata$Class <- relevel(mydata$Class, ref = "2")


#1. Long format 변환 (필수)


mydata_long <- mydata %>%
  pivot_longer(
    cols = c(hsCRP, hsCRP_Y1, hsCRP_Y3, hsCRP_Y7),
    names_to = "Time",
    values_to = "hsCRP"
  )


mydata_long$Time <- recode(mydata_long$Time,
                           "hsCRP" = 0,
                           "hsCRP_Y1" = 1,
                           "hsCRP_Y3" = 3,
                           "hsCRP_Y7" = 7)

mydata_long$Time <- as.numeric(mydata_long$Time)


#2. Crude model (비보정 LMM)

model_crude <- lmer(
  hsCRP ~ Class * Time + (1 | ID),
  data = mydata_long
)


summary(model_crude)
anova(model_crude)


# 3. adjusted model
model_adj <- lmer(hsCRP ~ Class * Time + Age + Sex + Smoking + HTN + DM + (1 | ID),
                  data = mydata_long)


summary(model_adj)
anova(model_adj, type = 3)


#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
#+ interaction plot (ggplot2 + emmeans)
#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++


library(lmerTest)
library(emmeans)
library(ggplot2)


# 1. Crude model

model_crude <- lmer(
  hsCRP ~ Class * Time + (1 | ID),
  data = mydata_long
)


# 2. Crude EMM 계산 (Time numeric 유지), Time factor 변환 제거

library(emmeans)


emm_crude <- emmeans(
  model_crude,
  ~ Class * Time,
  at = list(Time = c(0, 1, 3, 7))
)


emm_crude_df <- as.data.frame(emm_crude)



# Crude interaction plot (실제 시간 간격 반영)

library(ggplot2)

ggplot(emm_crude_df,
       aes(x = Time, y = emmean, color = Class, group = Class)) +
  
  geom_line(linewidth = 1.2) +
  geom_point(size = 3) +
  
  geom_errorbar(aes(ymin = emmean - SE,
                    ymax = emmean + SE),
                width = 0.1) +
  
  scale_x_continuous(
    breaks = c(0, 1, 3, 7),
    labels = c("Baseline", "Year 1", "Year 3", "Year 7")
  ) +
  
  labs(
    x = "Time (years)",
    y = "Crude hsCRP (EMM)",
    color = "Class"
  ) +
  
  theme_minimal(base_size = 15) +
  theme(legend.position = "right")






#++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
#
# adjusted model

model_adj <- lmer(
  hsCRP ~ Class * Time + Age + Sex + Smoking + HTN + DM + (1 | ID),
  data = mydata_long
)


# emmeans 계산

library(emmeans)

emm_adj <- emmeans(
  model_adj,
  ~ Class * Time,
  at = list(Time = c(0, 1, 3, 7)),
  level = 0.95
)

emm_adj_df <- as.data.frame(confint(emm_adj))


library(dplyr)

emm_adj_df <- emm_adj_df %>%
  rename(
    lower.CL = asymp.LCL,
    upper.CL = asymp.UCL
  )



# Interaction plot (기본형)

ggplot(emm_adj_df,
       aes(x = Time, y = emmean, color = Class, group = Class)) +
  
  geom_line(linewidth = 1.2) +
  geom_point(size = 3) +
  geom_errorbar(aes(ymin = lower.CL,
                    ymax = upper.CL),
                width = 0.1) +
  
  scale_x_continuous(
    breaks = c(0, 1, 3, 7),
    labels = c("Baseline", "Year 1", "Year 3", "Year 7")
  ) +
  
  labs(
    x = "Time (years)",
    y = "Adjusted hsCRP (EMM)",
    color = "Class"
  ) +
  
  theme_minimal(base_size = 15)



### Plot 해석 

# 1. 선의 기울기 : MPWV 변화 속도
# 2. 선 간 간격 : Class 간 baseline 차이
# 3. 선이 벌어짐/평행 : interaction 존재 여부









#++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
# (3) Linear Mixed Model(LMM) : Ferritin 
#++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

library(tidyr)
library(lmerTest)
library(emmeans)
library(dplyr)


###. Class reference = 2으로 변경시... 

mydata$Class <- factor(mydata$Class)
mydata$Class <- relevel(mydata$Class, ref = "2")


#1. Long format 변환 (필수)


mydata_long <- mydata %>%
  pivot_longer(
    cols = c(FERR, FERR_Y1, FERR_Y3, FERR_Y7),
    names_to = "Time",
    values_to = "FERR"
  )


mydata_long$Time <- recode(mydata_long$Time,
                           "FERR" = 0,
                           "FERR_Y1" = 1,
                           "FERR_Y3" = 3,
                           "FERR_Y7" = 7)

mydata_long$Time <- as.numeric(mydata_long$Time)


#2. Crude model (비보정 LMM)

model_crude <- lmer(
  FERR ~ Class * Time + (1 | ID),
  data = mydata_long
)


summary(model_crude)
anova(model_crude)


# 3. adjusted model
model_adj <- lmer(FERR ~ Class * Time + Age + Sex + Smoking + HTN + DM + (1 | ID),
                  data = mydata_long)


summary(model_adj)
anova(model_adj, type = 3)


#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
#+ interaction plot (ggplot2 + emmeans)
#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++


library(lmerTest)
library(emmeans)
library(ggplot2)


# 1. Crude model

model_crude <- lmer(
  FERR ~ Class * Time + (1 | ID),
  data = mydata_long
)


# 2. Crude EMM 계산 (Time numeric 유지), Time factor 변환 제거

library(emmeans)


emm_crude <- emmeans(
  model_crude,
  ~ Class * Time,
  at = list(Time = c(0, 1, 3, 7))
)


emm_crude_df <- as.data.frame(emm_crude)



# Crude interaction plot (실제 시간 간격 반영)

library(ggplot2)

ggplot(emm_crude_df,
       aes(x = Time, y = emmean, color = Class, group = Class)) +
  
  geom_line(linewidth = 1.2) +
  geom_point(size = 3) +
  
  geom_errorbar(aes(ymin = emmean - SE,
                    ymax = emmean + SE),
                width = 0.1) +
  
  scale_x_continuous(
    breaks = c(0, 1, 3, 7),
    labels = c("Baseline", "Year 1", "Year 3", "Year 7")
  ) +
  
  labs(
    x = "Time (years)",
    y = "Crude Ferritin (EMM)",
    color = "Class"
  ) +
  
  theme_minimal(base_size = 15) +
  theme(legend.position = "right")






#++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
#
# adjusted model

model_adj <- lmer(
  FERR ~ Class * Time + Age + Sex + Smoking + HTN + DM + (1 | ID),
  data = mydata_long
)


# emmeans 계산

library(emmeans)

emm_adj <- emmeans(
  model_adj,
  ~ Class * Time,
  at = list(Time = c(0, 1, 3, 7)),
  level = 0.95
)

emm_adj_df <- as.data.frame(confint(emm_adj))


library(dplyr)

emm_adj_df <- emm_adj_df %>%
  rename(
    lower.CL = asymp.LCL,
    upper.CL = asymp.UCL
  )



# Interaction plot (기본형)

ggplot(emm_adj_df,
       aes(x = Time, y = emmean, color = Class, group = Class)) +
  
  geom_line(linewidth = 1.2) +
  geom_point(size = 3) +
  geom_errorbar(aes(ymin = lower.CL,
                    ymax = upper.CL),
                width = 0.1) +
  
  scale_x_continuous(
    breaks = c(0, 1, 3, 7),
    labels = c("Baseline", "Year 1", "Year 3", "Year 7")
  ) +
  
  labs(
    x = "Time (years)",
    y = "Adjusted Ferritin (EMM)",
    color = "Class"
  ) +
  
  theme_minimal(base_size = 15)



### Plot 해석 

# 1. 선의 기울기 : MPWV 변화 속도
# 2. 선 간 간격 : Class 간 baseline 차이
# 3. 선이 벌어짐/평행 : interaction 존재 여부






#++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
# (4) Linear Mixed Model(LMM) : Albumin
#++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

library(tidyr)
library(lmerTest)
library(emmeans)
library(dplyr)


###. Class reference = 2으로 변경시... 

mydata$Class <- factor(mydata$Class)
mydata$Class <- relevel(mydata$Class, ref = "2")


#1. Long format 변환 (필수)


mydata_long <- mydata %>%
  pivot_longer(
    cols = c(Alb, Alb_M6, Alb_Y1, Alb_Y2, Alb_Y3, Alb_Y4, Alb_Y5, Alb_Y6, Alb_Y7),
    names_to = "Time",
    values_to = "Alb"
  )


mydata_long$Time <- recode(mydata_long$Time,
                           "Alb" = 0,
                           "Alb_M6" = 0.5,
                           "Alb_Y1" = 1,
                           "Alb_Y2" = 2,
                           "Alb_Y3" = 3,
                           "Alb_Y4" = 4,
                           "Alb_Y5" = 5,
                           "Alb_Y6" = 6,
                           "Alb_Y7" = 7)

mydata_long$Time <- as.numeric(mydata_long$Time)


#2. Crude model (비보정 LMM)

model_crude <- lmer(
  Alb ~ Class * Time + (1 | ID),
  data = mydata_long
)


summary(model_crude)
anova(model_crude)


# 3. adjusted model
model_adj <- lmer(Alb ~ Class * Time + Age + Sex + Smoking + HTN + DM + (1 | ID),
                  data = mydata_long)


summary(model_adj)
anova(model_adj, type = 3)


#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
#+ interaction plot (ggplot2 + emmeans)
#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++


library(lmerTest)
library(emmeans)
library(ggplot2)


# 1. Crude model

model_crude <- lmer(
  Alb ~ Class * Time + (1 | ID),
  data = mydata_long
)


# 2. Crude EMM 계산 (Time numeric 유지), Time factor 변환 제거

library(emmeans)


emm_crude <- emmeans(
  model_crude,
  ~ Class * Time,
  at = list(Time = c(0, 0.5, 1, 2, 3, 4, 5, 6, 7))
)


emm_crude_df <- as.data.frame(emm_crude)



# Crude interaction plot (실제 시간 간격 반영)

library(ggplot2)

ggplot(emm_crude_df,
       aes(x = Time, y = emmean, color = Class, group = Class)) +
  
  geom_line(linewidth = 1.2) +
  geom_point(size = 3) +
  
  geom_errorbar(aes(ymin = emmean - SE,
                    ymax = emmean + SE),
                width = 0.1) +
  
  scale_x_continuous(
    breaks = c(0, 0.5, 1, 2, 3, 4, 5, 6, 7),
    labels = c("Baseline", "0.5 Yr", "1 Yr", " 2 Yr", "3 Yr", "4 Yr", "5 Yr", "6 Yr", "7 Yr")
  ) +
  
  labs(
    x = "Time (years)",
    y = "Crude Serum Albumin (EMM)",
    color = "Class"
  ) +
  
  theme_minimal(base_size = 15) +
  theme(legend.position = "right")






#++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
#
# adjusted model

model_adj <- lmer(
  Alb ~ Class * Time + Age + Sex + Smoking + HTN + DM + (1 | ID),
  data = mydata_long
)


# emmeans 계산

library(emmeans)

emm_adj <- emmeans(
  model_adj,
  ~ Class * Time,
  at = list(Time = c(0, 0.5, 1, 2, 3, 4, 5, 6, 7)),
  level = 0.95
)

emm_adj_df <- as.data.frame(confint(emm_adj))


library(dplyr)

emm_adj_df <- emm_adj_df %>%
  rename(
    lower.CL = asymp.LCL,
    upper.CL = asymp.UCL
  )



# Interaction plot (기본형)

ggplot(emm_adj_df,
       aes(x = Time, y = emmean, color = Class, group = Class)) +
  
  geom_line(linewidth = 1.2) +
  geom_point(size = 3) +
  geom_errorbar(aes(ymin = lower.CL,
                    ymax = upper.CL),
                width = 0.1) +
  
  scale_x_continuous(
    breaks = c(0, 0.5, 1, 2, 3, 4, 5, 6, 7),
    labels = c("Baseline", "0.5 Yr", "1 Yr", " 2 Yr", "3 Yr", "4 Yr", "5 Yr", "6 Yr", "7 Yr")
  ) +
  
  labs(
    x = "Time (years)",
    y = "Adjusted Serum Albumin (EMM)",
    color = "Class"
  ) +
  
  theme_minimal(base_size = 15)



### Plot 해석 

# 1. 선의 기울기 : MPWV 변화 속도
# 2. 선 간 간격 : Class 간 baseline 차이
# 3. 선이 벌어짐/평행 : interaction 존재 여부





#++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
# (5) Linear Mixed Model(LMM) : BMI
#++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

library(tidyr)
library(lmerTest)
library(emmeans)
library(dplyr)


###. Class reference = 2으로 변경시... 

mydata$Class <- factor(mydata$Class)
mydata$Class <- relevel(mydata$Class, ref = "2")


#1. Long format 변환 (필수)


mydata_long <- mydata %>%
  pivot_longer(
    cols = c(BMI, BMI_M6, BMI_Y1, BMI_Y2, BMI_Y3, BMI_Y4, BMI_Y5, BMI_Y6, BMI_Y7),
    names_to = "Time",
    values_to = "BMI"
  )


mydata_long$Time <- recode(mydata_long$Time,
                           "BMI" = 0,
                           "BMI_M6" = 0.5,
                           "BMI_Y1" = 1,
                           "BMI_Y2" = 2,
                           "BMI_Y3" = 3,
                           "BMI_Y4" = 4,
                           "BMI_Y5" = 5,
                           "BMI_Y6" = 6,
                           "BMI_Y7" = 7)

mydata_long$Time <- as.numeric(mydata_long$Time)


#2. Crude model (비보정 LMM)

model_crude <- lmer(
  BMI ~ Class * Time + (1 | ID),
  data = mydata_long
)


summary(model_crude)
anova(model_crude)


# 3. adjusted model
model_adj <- lmer(BMI ~ Class * Time + Age + Sex + Smoking + HTN + DM + (1 | ID),
                  data = mydata_long)


summary(model_adj)
anova(model_adj, type = 3)


#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
#+ interaction plot (ggplot2 + emmeans)
#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++


library(lmerTest)
library(emmeans)
library(ggplot2)


# 1. Crude model

model_crude <- lmer(
  BMI ~ Class * Time + (1 | ID),
  data = mydata_long
)


# 2. Crude EMM 계산 (Time numeric 유지), Time factor 변환 제거

library(emmeans)


emm_crude <- emmeans(
  model_crude,
  ~ Class * Time,
  at = list(Time = c(0, 0.5, 1, 2, 3, 4, 5, 6, 7))
)


emm_crude_df <- as.data.frame(emm_crude)



# Crude interaction plot (실제 시간 간격 반영)

library(ggplot2)

ggplot(emm_crude_df,
       aes(x = Time, y = emmean, color = Class, group = Class)) +
  
  geom_line(linewidth = 1.2) +
  geom_point(size = 3) +
  
  geom_errorbar(aes(ymin = emmean - SE,
                    ymax = emmean + SE),
                width = 0.1) +
  
  scale_x_continuous(
    breaks = c(0, 0.5, 1, 2, 3, 4, 5, 6, 7),
    labels = c("Baseline", "0.5 Yr", "1 Yr", " 2 Yr", "3 Yr", "4 Yr", "5 Yr", "6 Yr", "7 Yr")
  ) +
  
  labs(
    x = "Time (years)",
    y = "Crude BMI (EMM)",
    color = "Class"
  ) +
  
  theme_minimal(base_size = 15) +
  theme(legend.position = "right")






#++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
#
# adjusted model

model_adj <- lmer(
  BMI ~ Class * Time + Age + Sex + Smoking + HTN + DM + (1 | ID),
  data = mydata_long
)


# emmeans 계산

library(emmeans)

emm_adj <- emmeans(
  model_adj,
  ~ Class * Time,
  at = list(Time = c(0, 0.5, 1, 2, 3, 4, 5, 6, 7)),
  level = 0.95
)

emm_adj_df <- as.data.frame(confint(emm_adj))


library(dplyr)

emm_adj_df <- emm_adj_df %>%
  rename(
    lower.CL = asymp.LCL,
    upper.CL = asymp.UCL
  )



# Interaction plot (기본형)

ggplot(emm_adj_df,
       aes(x = Time, y = emmean, color = Class, group = Class)) +
  
  geom_line(linewidth = 1.2) +
  geom_point(size = 3) +
  geom_errorbar(aes(ymin = lower.CL,
                    ymax = upper.CL),
                width = 0.1) +
  
  scale_x_continuous(
    breaks = c(0, 0.5, 1, 2, 3, 4, 5, 6, 7),
    labels = c("Baseline", "0.5 Yr", "1 Yr", " 2 Yr", "3 Yr", "4 Yr", "5 Yr", "6 Yr", "7 Yr")
  ) +
  
  labs(
    x = "Time (years)",
    y = "Adjusted BMI (EMM)",
    color = "Class"
  ) +
  
  theme_minimal(base_size = 15)



### Plot 해석 

# 1. 선의 기울기 : MPWV 변화 속도
# 2. 선 간 간격 : Class 간 baseline 차이
# 3. 선이 벌어짐/평행 : interaction 존재 여부








#++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
# (6) Linear Mixed Model(LMM) : WHR
#++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

library(tidyr)
library(lmerTest)
library(emmeans)
library(dplyr)


###. Class reference = 2으로 변경시... 

mydata$Class <- factor(mydata$Class)
mydata$Class <- relevel(mydata$Class, ref = "2")


#1. Long format 변환 (필수)


mydata_long <- mydata %>%
  pivot_longer(
    cols = c(WHR, WHR_M6, WHR_Y1, WHR_Y2, WHR_Y3, WHR_Y4, WHR_Y5, WHR_Y6, WHR_Y7),
    names_to = "Time",
    values_to = "WHR"
  )


mydata_long$Time <- recode(mydata_long$Time,
                           "WHR" = 0,
                           "WHR_M6" = 0.5,
                           "WHR_Y1" = 1,
                           "WHR_Y2" = 2,
                           "WHR_Y3" = 3,
                           "WHR_Y4" = 4,
                           "WHR_Y5" = 5,
                           "WHR_Y6" = 6,
                           "WHR_Y7" = 7)

mydata_long$Time <- as.numeric(mydata_long$Time)


#2. Crude model (비보정 LMM)

model_crude <- lmer(
  WHR ~ Class * Time + (1 | ID),
  data = mydata_long
)


summary(model_crude)
anova(model_crude)


# 3. adjusted model
model_adj <- lmer(WHR ~ Class * Time + Age + Sex + Smoking + HTN + DM + (1 | ID),
                  data = mydata_long)


summary(model_adj)
anova(model_adj, type = 3)


#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
#+ interaction plot (ggplot2 + emmeans)
#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++


library(lmerTest)
library(emmeans)
library(ggplot2)


# 1. Crude model

model_crude <- lmer(
  WHR ~ Class * Time + (1 | ID),
  data = mydata_long
)


# 2. Crude EMM 계산 (Time numeric 유지), Time factor 변환 제거

library(emmeans)


emm_crude <- emmeans(
  model_crude,
  ~ Class * Time,
  at = list(Time = c(0, 0.5, 1, 2, 3, 4, 5, 6, 7))
)


emm_crude_df <- as.data.frame(emm_crude)



# Crude interaction plot (실제 시간 간격 반영)

library(ggplot2)

ggplot(emm_crude_df,
       aes(x = Time, y = emmean, color = Class, group = Class)) +
  
  geom_line(linewidth = 1.2) +
  geom_point(size = 3) +
  
  geom_errorbar(aes(ymin = emmean - SE,
                    ymax = emmean + SE),
                width = 0.1) +
  
  scale_x_continuous(
    breaks = c(0, 0.5, 1, 2, 3, 4, 5, 6, 7),
    labels = c("Baseline", "0.5 Yr", "1 Yr", " 2 Yr", "3 Yr", "4 Yr", "5 Yr", "6 Yr", "7 Yr")
  ) +
  
  labs(
    x = "Time (years)",
    y = "Crude WHR (EMM)",
    color = "Class"
  ) +
  
  theme_minimal(base_size = 15) +
  theme(legend.position = "right")






#++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
#
# adjusted model

model_adj <- lmer(
  WHR ~ Class * Time + Age + Sex + Smoking + HTN + DM + (1 | ID),
  data = mydata_long
)


# emmeans 계산

library(emmeans)

emm_adj <- emmeans(
  model_adj,
  ~ Class * Time,
  at = list(Time = c(0, 0.5, 1, 2, 3, 4, 5, 6, 7)),
  level = 0.95
)

emm_adj_df <- as.data.frame(confint(emm_adj))


library(dplyr)

emm_adj_df <- emm_adj_df %>%
  rename(
    lower.CL = asymp.LCL,
    upper.CL = asymp.UCL
  )



# Interaction plot (기본형)

ggplot(emm_adj_df,
       aes(x = Time, y = emmean, color = Class, group = Class)) +
  
  geom_line(linewidth = 1.2) +
  geom_point(size = 3) +
  geom_errorbar(aes(ymin = lower.CL,
                    ymax = upper.CL),
                width = 0.1) +
  
  scale_x_continuous(
    breaks = c(0, 0.5, 1, 2, 3, 4, 5, 6, 7),
    labels = c("Baseline", "0.5 Yr", "1 Yr", " 2 Yr", "3 Yr", "4 Yr", "5 Yr", "6 Yr", "7 Yr")
  ) +
  
  labs(
    x = "Time (years)",
    y = "Adjusted WHR (EMM)",
    color = "Class"
  ) +
  
  theme_minimal(base_size = 15)



### Plot 해석 

# 1. 선의 기울기 : MPWV 변화 속도
# 2. 선 간 간격 : Class 간 baseline 차이
# 3. 선이 벌어짐/평행 : interaction 존재 여부





#++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
# (7) Linear Mixed Model(LMM) : eGFR_by_SCr
#++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

library(tidyr)
library(lmerTest)
library(emmeans)
library(dplyr)


###. Class reference = 2으로 변경시... 

mydata$Class <- factor(mydata$Class)
mydata$Class <- relevel(mydata$Class, ref = "1")


#1. Long format 변환 (필수)


mydata_long <- mydata %>%
  pivot_longer(
    cols = c(eGFR, eGFR_M6, eGFR_Y1, eGFR_Y2, eGFR_Y3, eGFR_Y4, eGFR_Y5, eGFR_Y6, eGFR_Y7),
    names_to = "Time",
    values_to = "eGFR"
  )


mydata_long$Time <- recode(mydata_long$Time,
                           "eGFR" = 0,
                           "eGFR_M6" = 0.5,
                           "eGFR_Y1" = 1,
                           "eGFR_Y2" = 2,
                           "eGFR_Y3" = 3,
                           "eGFR_Y4" = 4,
                           "eGFR_Y5" = 5,
                           "eGFR_Y6" = 6,
                           "eGFR_Y7" = 7)

mydata_long$Time <- as.numeric(mydata_long$Time)


#2. Crude model (비보정 LMM)

model_crude <- lmer(
  eGFR ~ Class * Time + (1 | ID),
  data = mydata_long
)


summary(model_crude)
anova(model_crude)


# 3. adjusted model
model_adj <- lmer(eGFR ~ Class * Time + Age + Sex + Smoking + HTN + DM + (1 | ID),
                  data = mydata_long)


summary(model_adj)
anova(model_adj, type = 3)


#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
#+ interaction plot (ggplot2 + emmeans)
#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++


library(lmerTest)
library(emmeans)
library(ggplot2)


# 1. Crude model

model_crude <- lmer(
  eGFR ~ Class * Time + (1 | ID),
  data = mydata_long
)


# 2. Crude EMM 계산 (Time numeric 유지), Time factor 변환 제거

library(emmeans)


emm_crude <- emmeans(
  model_crude,
  ~ Class * Time,
  at = list(Time = c(0, 0.5, 1, 2, 3, 4, 5, 6, 7))
)


emm_crude_df <- as.data.frame(emm_crude)



# Crude interaction plot (실제 시간 간격 반영)

library(ggplot2)

ggplot(emm_crude_df,
       aes(x = Time, y = emmean, color = Class, group = Class)) +
  
  geom_line(linewidth = 1.2) +
  geom_point(size = 3) +
  
  geom_errorbar(aes(ymin = emmean - SE,
                    ymax = emmean + SE),
                width = 0.1) +
  
  scale_x_continuous(
    breaks = c(0, 0.5, 1, 2, 3, 4, 5, 6, 7),
    labels = c("Baseline", "0.5 Yr", "1 Yr", " 2 Yr", "3 Yr", "4 Yr", "5 Yr", "6 Yr", "7 Yr")
  ) +
  
  labs(
    x = "Time (years)",
    y = "Crude eGFR by SCr (EMM)",
    color = "Class"
  ) +
  
  theme_minimal(base_size = 15) +
  theme(legend.position = "right")






#++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
#
# adjusted model

model_adj <- lmer(
  eGFR ~ Class * Time + Age + Sex + Smoking + HTN + DM + (1 | ID),
  data = mydata_long
)


# emmeans 계산

library(emmeans)

emm_adj <- emmeans(
  model_adj,
  ~ Class * Time,
  at = list(Time = c(0, 0.5, 1, 2, 3, 4, 5, 6, 7)),
  level = 0.95
)

emm_adj_df <- as.data.frame(confint(emm_adj))


library(dplyr)

emm_adj_df <- emm_adj_df %>%
  rename(
    lower.CL = asymp.LCL,
    upper.CL = asymp.UCL
  )



# Interaction plot (기본형)

ggplot(emm_adj_df,
       aes(x = Time, y = emmean, color = Class, group = Class)) +
  
  geom_line(linewidth = 1.2) +
  geom_point(size = 3) +
  geom_errorbar(aes(ymin = lower.CL,
                    ymax = upper.CL),
                width = 0.1) +
  
  scale_x_continuous(
    breaks = c(0, 0.5, 1, 2, 3, 4, 5, 6, 7),
    labels = c("Baseline", "0.5 Yr", "1 Yr", " 2 Yr", "3 Yr", "4 Yr", "5 Yr", "6 Yr", "7 Yr")
  ) +
  
  labs(
    x = "Time (years)",
    y = "Adjusted eGFR by SCr (EMM)",
    color = "Class"
  ) +
  
  theme_minimal(base_size = 15)



### Plot 해석 

# 1. 선의 기울기 : MPWV 변화 속도
# 2. 선 간 간격 : Class 간 baseline 차이
# 3. 선이 벌어짐/평행 : interaction 존재 여부





#++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
# (8) Linear Mixed Model(LMM) : eGFR_by_Cystatin C
#++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

library(tidyr)
library(lmerTest)
library(emmeans)
library(dplyr)


###. Class reference = 2으로 변경시... 

mydata$Class <- factor(mydata$Class)
mydata$Class <- relevel(mydata$Class, ref = "1")


#1. Long format 변환 (필수)


mydata_long <- mydata %>%
  pivot_longer(
    cols = c(eGFR_CYS, eGFR_CYS_M6, eGFR_CYS_Y1, eGFR_CYS_Y2, eGFR_CYS_Y3, eGFR_CYS_Y4, eGFR_CYS_Y5, eGFR_CYS_Y6, eGFR_CYS_Y7),
    names_to = "Time",
    values_to = "eGFR_CYS"
  )


mydata_long$Time <- recode(mydata_long$Time,
                           "eGFR_CYS" = 0,
                           "eGFR_CYS_M6" = 0.5,
                           "eGFR_CYS_Y1" = 1,
                           "eGFR_CYS_Y2" = 2,
                           "eGFR_CYS_Y3" = 3,
                           "eGFR_CYS_Y4" = 4,
                           "eGFR_CYS_Y5" = 5,
                           "eGFR_CYS_Y6" = 6,
                           "eGFR_CYS_Y7" = 7)

mydata_long$Time <- as.numeric(mydata_long$Time)


#2. Crude model (비보정 LMM)

model_crude <- lmer(
  eGFR_CYS ~ Class * Time + (1 | ID),
  data = mydata_long
)


summary(model_crude)
anova(model_crude)


# 3. adjusted model
model_adj <- lmer(eGFR_CYS ~ Class * Time + Age + Sex + Smoking + HTN + DM + (1 | ID),
                  data = mydata_long)


summary(model_adj)
anova(model_adj, type = 3)


#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
#+ interaction plot (ggplot2 + emmeans)
#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++


library(lmerTest)
library(emmeans)
library(ggplot2)


# 1. Crude model

model_crude <- lmer(
  eGFR_CYS ~ Class * Time + (1 | ID),
  data = mydata_long
)


# 2. Crude EMM 계산 (Time numeric 유지), Time factor 변환 제거

library(emmeans)


emm_crude <- emmeans(
  model_crude,
  ~ Class * Time,
  at = list(Time = c(0, 0.5, 1, 2, 3, 4, 5, 6, 7))
)


emm_crude_df <- as.data.frame(emm_crude)



# Crude interaction plot (실제 시간 간격 반영)

library(ggplot2)

ggplot(emm_crude_df,
       aes(x = Time, y = emmean, color = Class, group = Class)) +
  
  geom_line(linewidth = 1.2) +
  geom_point(size = 3) +
  
  geom_errorbar(aes(ymin = emmean - SE,
                    ymax = emmean + SE),
                width = 0.1) +
  
  scale_x_continuous(
    breaks = c(0, 0.5, 1, 2, 3, 4, 5, 6, 7),
    labels = c("Baseline", "0.5 Yr", "1 Yr", " 2 Yr", "3 Yr", "4 Yr", "5 Yr", "6 Yr", "7 Yr")
  ) +
  
  labs(
    x = "Time (years)",
    y = "Crude eGFR by Cystatin-C (EMM)",
    color = "Class"
  ) +
  
  theme_minimal(base_size = 15) +
  theme(legend.position = "right")






#++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
#
# adjusted model

model_adj <- lmer(
  eGFR_CYS ~ Class * Time + Age + Sex + Smoking + HTN + DM + (1 | ID),
  data = mydata_long
)


# emmeans 계산

library(emmeans)

emm_adj <- emmeans(
  model_adj,
  ~ Class * Time,
  at = list(Time = c(0, 0.5, 1, 2, 3, 4, 5, 6, 7)),
  level = 0.95
)

emm_adj_df <- as.data.frame(confint(emm_adj))


library(dplyr)

emm_adj_df <- emm_adj_df %>%
  rename(
    lower.CL = asymp.LCL,
    upper.CL = asymp.UCL
  )



# Interaction plot (기본형)

ggplot(emm_adj_df,
       aes(x = Time, y = emmean, color = Class, group = Class)) +
  
  geom_line(linewidth = 1.2) +
  geom_point(size = 3) +
  geom_errorbar(aes(ymin = lower.CL,
                    ymax = upper.CL),
                width = 0.1) +
  
  scale_x_continuous(
    breaks = c(0, 0.5, 1, 2, 3, 4, 5, 6, 7),
    labels = c("Baseline", "0.5 Yr", "1 Yr", " 2 Yr", "3 Yr", "4 Yr", "5 Yr", "6 Yr", "7 Yr")
  ) +
  
  labs(
    x = "Time (years)",
    y = "Adjusted eGFR by Cystatin-C (EMM)",
    color = "Class"
  ) +
  
  theme_minimal(base_size = 15)



### Plot 해석 

# 1. 선의 기울기 : MPWV 변화 속도
# 2. 선 간 간격 : Class 간 baseline 차이
# 3. 선이 벌어짐/평행 : interaction 존재 여부




#++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
# (9) Linear Mixed Model(LMM) : UPCR
#++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

library(tidyr)
library(lmerTest)
library(emmeans)
library(dplyr)


###. Class reference = 2으로 변경시... 

mydata$Class <- factor(mydata$Class)
mydata$Class <- relevel(mydata$Class, ref = "2")


#1. Long format 변환 (필수)


mydata_long <- mydata %>%
  pivot_longer(
    cols = c(UPCR, UPCR_M6, UPCR_Y1, UPCR_Y2, UPCR_Y3, UPCR_Y5, UPCR_Y7),
    names_to = "Time",
    values_to = "UPCR"
  )


mydata_long$Time <- recode(mydata_long$Time,
                           "UPCR" = 0,
                           "UPCR_M6" = 0.5,
                           "UPCR_Y1" = 1,
                           "UPCR_Y2" = 2,
                           "UPCR_Y3" = 3,
                           "UPCR_Y5" = 5,
                           "UPCR_Y7" = 7)

mydata_long$Time <- as.numeric(mydata_long$Time)


#2. Crude model (비보정 LMM)

model_crude <- lmer(
  UPCR ~ Class * Time + (1 | ID),
  data = mydata_long
)


summary(model_crude)
anova(model_crude)


# 3. adjusted model
model_adj <- lmer(UPCR ~ Class * Time + Age + Sex + Smoking + HTN + DM + (1 | ID),
                  data = mydata_long)


summary(model_adj)
anova(model_adj, type = 3)


#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
#+ interaction plot (ggplot2 + emmeans)
#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++


library(lmerTest)
library(emmeans)
library(ggplot2)


# 1. Crude model

model_crude <- lmer(
  UPCR ~ Class * Time + (1 | ID),
  data = mydata_long
)


# 2. Crude EMM 계산 (Time numeric 유지), Time factor 변환 제거

library(emmeans)


emm_crude <- emmeans(
  model_crude,
  ~ Class * Time,
  at = list(Time = c(0, 0.5, 1, 2, 3, 5, 7))
)


emm_crude_df <- as.data.frame(emm_crude)



# Crude interaction plot (실제 시간 간격 반영)

library(ggplot2)

ggplot(emm_crude_df,
       aes(x = Time, y = emmean, color = Class, group = Class)) +
  
  geom_line(linewidth = 1.2) +
  geom_point(size = 3) +
  
  geom_errorbar(aes(ymin = emmean - SE,
                    ymax = emmean + SE),
                width = 0.1) +
  
  scale_x_continuous(
    breaks = c(0, 0.5, 1, 2, 3, 5, 7),
    labels = c("Baseline", "0.5 Yr", "1 Yr", " 2 Yr", "3 Yr", "5 Yr", "7 Yr")
  ) +
  
  labs(
    x = "Time (years)",
    y = "Crude UPCR (EMM)",
    color = "Class"
  ) +
  
  theme_minimal(base_size = 15) +
  theme(legend.position = "right")






#++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
#
# adjusted model

model_adj <- lmer(
  UPCR ~ Class * Time + Age + Sex + Smoking + HTN + DM + (1 | ID),
  data = mydata_long
)


# emmeans 계산

library(emmeans)

emm_adj <- emmeans(
  model_adj,
  ~ Class * Time,
  at = list(Time = c(0, 0.5, 1, 2, 3, 5, 7)),
  level = 0.95
)

emm_adj_df <- as.data.frame(confint(emm_adj))


library(dplyr)

emm_adj_df <- emm_adj_df %>%
  rename(
    lower.CL = asymp.LCL,
    upper.CL = asymp.UCL
  )



# Interaction plot (기본형)

ggplot(emm_adj_df,
       aes(x = Time, y = emmean, color = Class, group = Class)) +
  
  geom_line(linewidth = 1.2) +
  geom_point(size = 3) +
  geom_errorbar(aes(ymin = lower.CL,
                    ymax = upper.CL),
                width = 0.1) +
  
  scale_x_continuous(
    breaks = c(0, 0.5, 1, 2, 3, 5, 7),
    labels = c("Baseline", "0.5 Yr", "1 Yr", " 2 Yr", "3 Yr", "5 Yr", "7 Yr")
  ) +
  
  labs(
    x = "Time (years)",
    y = "Adjusted UPCR (EMM)",
    color = "Class"
  ) +
  
  theme_minimal(base_size = 15)



### Plot 해석 

# 1. 선의 기울기 : MPWV 변화 속도
# 2. 선 간 간격 : Class 간 baseline 차이
# 3. 선이 벌어짐/평행 : interaction 존재 여부




#++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
# (10) Linear Mixed Model(LMM) : UACR
#++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

library(tidyr)
library(lmerTest)
library(emmeans)
library(dplyr)


###. Class reference = 2으로 변경시... 

mydata$Class <- factor(mydata$Class)
mydata$Class <- relevel(mydata$Class, ref = "2")


#1. Long format 변환 (필수)


mydata_long <- mydata %>%
  pivot_longer(
    cols = c(UACR, UACR_M6, UACR_Y1, UACR_Y2, UACR_Y3, UACR_Y5, UACR_Y7),
    names_to = "Time",
    values_to = "UACR"
  )


mydata_long$Time <- recode(mydata_long$Time,
                           "UACR" = 0,
                           "UACR_M6" = 0.5,
                           "UACR_Y1" = 1,
                           "UACR_Y2" = 2,
                           "UACR_Y3" = 3,
                           "UACR_Y5" = 5,
                           "UACR_Y7" = 7)

mydata_long$Time <- as.numeric(mydata_long$Time)


#2. Crude model (비보정 LMM)

model_crude <- lmer(
  UACR ~ Class * Time + (1 | ID),
  data = mydata_long
)


summary(model_crude)
anova(model_crude)


# 3. adjusted model
model_adj <- lmer(UACR ~ Class * Time + Age + Sex + Smoking + HTN + DM + (1 | ID),
                  data = mydata_long)


summary(model_adj)
anova(model_adj, type = 3)


#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
#+ interaction plot (ggplot2 + emmeans)
#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++


library(lmerTest)
library(emmeans)
library(ggplot2)


# 1. Crude model

model_crude <- lmer(
  UACR ~ Class * Time + (1 | ID),
  data = mydata_long
)


# 2. Crude EMM 계산 (Time numeric 유지), Time factor 변환 제거

library(emmeans)


emm_crude <- emmeans(
  model_crude,
  ~ Class * Time,
  at = list(Time = c(0, 0.5, 1, 2, 3, 5, 7))
)


emm_crude_df <- as.data.frame(emm_crude)



# Crude interaction plot (실제 시간 간격 반영)

library(ggplot2)

ggplot(emm_crude_df,
       aes(x = Time, y = emmean, color = Class, group = Class)) +
  
  geom_line(linewidth = 1.2) +
  geom_point(size = 3) +
  
  geom_errorbar(aes(ymin = emmean - SE,
                    ymax = emmean + SE),
                width = 0.1) +
  
  scale_x_continuous(
    breaks = c(0, 0.5, 1, 2, 3, 5, 7),
    labels = c("Baseline", "0.5 Yr", "1 Yr", " 2 Yr", "3 Yr", "5 Yr", "7 Yr")
  ) +
  
  labs(
    x = "Time (years)",
    y = "Crude UACR (EMM)",
    color = "Class"
  ) +
  
  theme_minimal(base_size = 15) +
  theme(legend.position = "right")






#++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
#
# adjusted model

model_adj <- lmer(
  UACR ~ Class * Time + Age + Sex + Smoking + HTN + DM + (1 | ID),
  data = mydata_long
)


# emmeans 계산

library(emmeans)

emm_adj <- emmeans(
  model_adj,
  ~ Class * Time,
  at = list(Time = c(0, 0.5, 1, 2, 3, 5, 7)),
  level = 0.95
)

emm_adj_df <- as.data.frame(confint(emm_adj))


library(dplyr)

emm_adj_df <- emm_adj_df %>%
  rename(
    lower.CL = asymp.LCL,
    upper.CL = asymp.UCL
  )



# Interaction plot (기본형)

ggplot(emm_adj_df,
       aes(x = Time, y = emmean, color = Class, group = Class)) +
  
  geom_line(linewidth = 1.2) +
  geom_point(size = 3) +
  geom_errorbar(aes(ymin = lower.CL,
                    ymax = upper.CL),
                width = 0.1) +
  
  scale_x_continuous(
    breaks = c(0, 0.5, 1, 2, 3, 5, 7),
    labels = c("Baseline", "0.5 Yr", "1 Yr", " 2 Yr", "3 Yr", "5 Yr", "7 Yr")
  ) +
  
  labs(
    x = "Time (years)",
    y = "Adjusted UACR (EMM)",
    color = "Class"
  ) +
  
  theme_minimal(base_size = 15)



### Plot 해석 

# 1. 선의 기울기 : MPWV 변화 속도
# 2. 선 간 간격 : Class 간 baseline 차이
# 3. 선이 벌어짐/평행 : interaction 존재 여부




#++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
# (11) Linear Mixed Model(LMM) : Neutrophil
#++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

library(tidyr)
library(lmerTest)
library(emmeans)
library(dplyr)


###. Class reference = 2으로 변경시... 

mydata$Class <- factor(mydata$Class)
mydata$Class <- relevel(mydata$Class, ref = "2")


#1. Long format 변환 (필수)


mydata$NEUT <- mydata$NEUT_B0

mydata_long <- mydata %>%
  pivot_longer(
    cols = c(NEUT, NEUT_M6, NEUT_Y1, NEUT_Y2, NEUT_Y3, NEUT_Y4, NEUT_Y5, NEUT_Y6, NEUT_Y7),
    names_to = "Time",
    values_to = "NEUT"
  )


mydata_long$Time <- recode(mydata_long$Time,
                           "NEUT" = 0,
                           "NEUT_M6" = 0.5,
                           "NEUT_Y1" = 1,
                           "NEUT_Y2" = 2,
                           "NEUT_Y3" = 3,
                           "NEUT_Y4" = 4,
                           "NEUT_Y5" = 5,
                           "NEUT_Y6" = 6,
                           "NEUT_Y7" = 7)

mydata_long$Time <- as.numeric(mydata_long$Time)


#2. Crude model (비보정 LMM)

model_crude <- lmer(
  NEUT ~ Class * Time + (1 | ID),
  data = mydata_long
)


summary(model_crude)
anova(model_crude)


# 3. adjusted model
model_adj <- lmer(NEUT ~ Class * Time + Age + Sex + Smoking + HTN + DM + (1 | ID),
                  data = mydata_long)


summary(model_adj)
anova(model_adj, type = 3)


#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
#+ interaction plot (ggplot2 + emmeans)
#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++


library(lmerTest)
library(emmeans)
library(ggplot2)


# 1. Crude model

model_crude <- lmer(
  NEUT ~ Class * Time + (1 | ID),
  data = mydata_long
)


# 2. Crude EMM 계산 (Time numeric 유지), Time factor 변환 제거

library(emmeans)


emm_crude <- emmeans(
  model_crude,
  ~ Class * Time,
  at = list(Time = c(0, 0.5, 1, 2, 3, 4, 5, 6, 7))
)


emm_crude_df <- as.data.frame(emm_crude)



# Crude interaction plot (실제 시간 간격 반영)

library(ggplot2)

ggplot(emm_crude_df,
       aes(x = Time, y = emmean, color = Class, group = Class)) +
  
  geom_line(linewidth = 1.2) +
  geom_point(size = 3) +
  
  geom_errorbar(aes(ymin = emmean - SE,
                    ymax = emmean + SE),
                width = 0.1) +
  
  scale_x_continuous(
    breaks = c(0, 0.5, 1, 2, 3, 4, 5, 6, 7),
    labels = c("Baseline", "0.5 Yr", "1 Yr", " 2 Yr", "3 Yr", "4 Yr", "5 Yr", "6 Yr", "7 Yr")
  ) +
  
  labs(
    x = "Time (years)",
    y = "Crude Neutrophil (%) (EMM)",
    color = "Class"
  ) +
  
  theme_minimal(base_size = 15) +
  theme(legend.position = "right")






#++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
#
# adjusted model

model_adj <- lmer(
  NEUT ~ Class * Time + Age + Sex + Smoking + HTN + DM + (1 | ID),
  data = mydata_long
)


# emmeans 계산

library(emmeans)

emm_adj <- emmeans(
  model_adj,
  ~ Class * Time,
  at = list(Time = c(0, 0.5, 1, 2, 3, 4, 5, 6, 7)),
  level = 0.95
)

emm_adj_df <- as.data.frame(confint(emm_adj))


library(dplyr)

emm_adj_df <- emm_adj_df %>%
  rename(
    lower.CL = asymp.LCL,
    upper.CL = asymp.UCL
  )



# Interaction plot (기본형)

ggplot(emm_adj_df,
       aes(x = Time, y = emmean, color = Class, group = Class)) +
  
  geom_line(linewidth = 1.2) +
  geom_point(size = 3) +
  geom_errorbar(aes(ymin = lower.CL,
                    ymax = upper.CL),
                width = 0.1) +
  
  scale_x_continuous(
    breaks = c(0, 0.5, 1, 2, 3, 4, 5, 6, 7),
    labels = c("Baseline", "0.5 Yr", "1 Yr", " 2 Yr", "3 Yr", "4 Yr", "5 Yr", "6 Yr", "7 Yr")
  ) +
  
  labs(
    x = "Time (years)",
    y = "Adjusted Neutrophil (%) (EMM)",
    color = "Class"
  ) +
  
  theme_minimal(base_size = 15)



### Plot 해석 

# 1. 선의 기울기 : MPWV 변화 속도
# 2. 선 간 간격 : Class 간 baseline 차이
# 3. 선이 벌어짐/평행 : interaction 존재 여부




#++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
# (12) Linear Mixed Model(LMM) : Hemoglobin
#++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

library(tidyr)
library(lmerTest)
library(emmeans)
library(dplyr)


###. Class reference = 2으로 변경시... 

mydata$Class <- factor(mydata$Class)
mydata$Class <- relevel(mydata$Class, ref = "2")


#1. Long format 변환 (필수)


mydata_long <- mydata %>%
  pivot_longer(
    cols = c(Hb, Hb_M6, Hb_Y1, Hb_Y2, Hb_Y3, Hb_Y4, Hb_Y5, Hb_Y6, Hb_Y7),
    names_to = "Time",
    values_to = "Hb"
  )


mydata_long$Time <- recode(mydata_long$Time,
                           "Hb" = 0,
                           "Hb_M6" = 0.5,
                           "Hb_Y1" = 1,
                           "Hb_Y2" = 2,
                           "Hb_Y3" = 3,
                           "Hb_Y4" = 4,
                           "Hb_Y5" = 5,
                           "Hb_Y6" = 6,
                           "Hb_Y7" = 7)

mydata_long$Time <- as.numeric(mydata_long$Time)


#2. Crude model (비보정 LMM)

model_crude <- lmer(
  Hb ~ Class * Time + (1 | ID),
  data = mydata_long
)


summary(model_crude)
anova(model_crude)


# 3. adjusted model
model_adj <- lmer(Hb ~ Class * Time + Age + Sex + Smoking + HTN + DM + (1 | ID),
                  data = mydata_long)


summary(model_adj)
anova(model_adj, type = 3)


#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
#+ interaction plot (ggplot2 + emmeans)
#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++


library(lmerTest)
library(emmeans)
library(ggplot2)


# 1. Crude model

model_crude <- lmer(
  Hb ~ Class * Time + (1 | ID),
  data = mydata_long
)


# 2. Crude EMM 계산 (Time numeric 유지), Time factor 변환 제거

library(emmeans)


emm_crude <- emmeans(
  model_crude,
  ~ Class * Time,
  at = list(Time = c(0, 0.5, 1, 2, 3, 4, 5, 6, 7))
)


emm_crude_df <- as.data.frame(emm_crude)



# Crude interaction plot (실제 시간 간격 반영)

library(ggplot2)

ggplot(emm_crude_df,
       aes(x = Time, y = emmean, color = Class, group = Class)) +
  
  geom_line(linewidth = 1.2) +
  geom_point(size = 3) +
  
  geom_errorbar(aes(ymin = emmean - SE,
                    ymax = emmean + SE),
                width = 0.1) +
  
  scale_x_continuous(
    breaks = c(0, 0.5, 1, 2, 3, 4, 5, 6, 7),
    labels = c("Baseline", "0.5 Yr", "1 Yr", " 2 Yr", "3 Yr", "4 Yr", "5 Yr", "6 Yr", "7 Yr")
  ) +
  
  labs(
    x = "Time (years)",
    y = "Crude Hemoglobin (EMM)",
    color = "Class"
  ) +
  
  theme_minimal(base_size = 15) +
  theme(legend.position = "right")






#++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
#
# adjusted model

model_adj <- lmer(
  Hb ~ Class * Time + Age + Sex + Smoking + HTN + DM + (1 | ID),
  data = mydata_long
)


# emmeans 계산

library(emmeans)

emm_adj <- emmeans(
  model_adj,
  ~ Class * Time,
  at = list(Time = c(0, 0.5, 1, 2, 3, 4, 5, 6, 7)),
  level = 0.95
)

emm_adj_df <- as.data.frame(confint(emm_adj))


library(dplyr)

emm_adj_df <- emm_adj_df %>%
  rename(
    lower.CL = asymp.LCL,
    upper.CL = asymp.UCL
  )



# Interaction plot (기본형)

ggplot(emm_adj_df,
       aes(x = Time, y = emmean, color = Class, group = Class)) +
  
  geom_line(linewidth = 1.2) +
  geom_point(size = 3) +
  geom_errorbar(aes(ymin = lower.CL,
                    ymax = upper.CL),
                width = 0.1) +
  
  scale_x_continuous(
    breaks = c(0, 0.5, 1, 2, 3, 4, 5, 6, 7),
    labels = c("Baseline", "0.5 Yr", "1 Yr", " 2 Yr", "3 Yr", "4 Yr", "5 Yr", "6 Yr", "7 Yr")
  ) +
  
  labs(
    x = "Time (years)",
    y = "Adjusted Hemoglobin (EMM)",
    color = "Class"
  ) +
  
  theme_minimal(base_size = 15)



### Plot 해석 

# 1. 선의 기울기 : MPWV 변화 속도
# 2. 선 간 간격 : Class 간 baseline 차이
# 3. 선이 벌어짐/평행 : interaction 존재 여부

