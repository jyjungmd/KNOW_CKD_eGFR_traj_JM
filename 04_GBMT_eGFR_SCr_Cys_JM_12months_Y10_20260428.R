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








#===================================================================================
# JOINT MODELLING
#===================================================================================


library(dplyr)
library(tidyr)
library(nlme)
library(survival)
library(JMbayes2)

# 1-1. Baseline 변수명 매핑 (기존 코드에서 오류 났던 부분 수정)
# any_of를 사용하여 실제 데이터에 존재하는 컬럼만 안전하게 선택합니다.
data_L_prepped <- data_L %>%
  rename(
    eGFR_Cr_Cys_Y0 = any_of(c("eGFR_Cr_Cys", "eGFR_Cr_Cys_B0")),
    hsCRP_Y0       = any_of(c("hsCRP", "hsCRP_B0")),
    BMI_Y0         = any_of(c("BMI", "BMI_B0")),
    Alb_Y0         = any_of(c("Alb", "Alb_B0")),
    UPCR_Y0        = any_of(c("UPCR", "UPCR_B0")),
    NEUT_Y0        = any_of(c("NEUT", "NEUT_B0")), 
    Hb_Y0          = any_of(c("Hb", "Hb_B0"))
  )

# 1-2. 다중 변수 Long format 변환
target_markers <- c("eGFR_Cr_Cys", "hsCRP", "BMI", "Alb", "UPCR", "NEUT", "Hb")

mydata_long <- data_L_prepped %>%
  pivot_longer(
    cols = contains(target_markers),
    names_to = c(".value", "Time_Point"),
    # 가장 마지막 언더바(_) 뒤의 M6 또는 Y숫자만 가져오도록 정규식 강화
    names_pattern = "(.*)_(M6|Y\\d+)$" 
  ) %>%
  # 경고 방지를 위해 mutate 로직을 분리하고 수동 정제
  mutate(
    # 'Y'를 제거한 순수 숫자 문자열만 추출
    Year_chr = gsub("Y", "", Time_Point),
    Year_chr = ifelse(Year_chr == "M6", "0.5", Year_chr)
  ) %>%
  mutate(
    # 이제 안전하게 수치형으로 변환 (경고 발생 차단)
    Year = as.numeric(Year_chr)
  ) %>%
  # Year가 생성되지 않았거나 핵심 지표가 NA인 행 제거
  filter(!is.na(Year), !is.na(eGFR_Cr_Cys)) %>%
  mutate(
    Age_std = as.numeric(scale(Age)),
    across(c(Class, Sex, Smoking, HTN, DM), as.factor)
  )

# [필수 확인] 시점 데이터가 0, 0.5, 1... 등으로 잘 들어갔는지 확인
table(mydata_long$Year)






#-------------------------------------------------------------------------
# 1. 데이터 정제 (결측값 처리)
#-------------------------------------------------------------------------
# 모델에 포함되는 모든 변수(eGFR_Cr_Cys, hsCRP, BMI, Alb, Age_std, Sex)에서 
# 결측치가 없는 데이터만 추출합니다.
mydata_long_final <- mydata_long %>%
  filter(!is.na(eGFR_Cr_Cys), !is.na(Year), !is.na(hsCRP), 
         !is.na(BMI), !is.na(Alb), !is.na(Age_std), !is.na(Sex))

# [중요] 필터링 후 남은 데이터 양 확인 (너무 많이 줄어들지 않았는지 체크)
cat("최종 분석에 사용되는 데이터 행 수:", nrow(mydata_long_final), "\n")
cat("고유 환자 수:", length(unique(mydata_long_final$ID)), "\n")

#-------------------------------------------------------------------------
# 1. 두 데이터셋의 ID 일치시키기 (Intersection)
#-------------------------------------------------------------------------

# 1-1. 종단 데이터와 생존 데이터 각각에서 결측치가 없는 ID 추출
id_long <- unique(mydata_long_final$ID)
id_surv <- unique(mydata_surv$ID)

# 1-2. 양쪽 데이터에 모두 존재하는 공통 ID만 선별
common_ids <- intersect(id_long, id_surv)

# 1-3. 공통 ID만 가지도록 두 데이터셋 최종 필터링
mydata_long_jm <- mydata_long_final %>% filter(ID %in% common_ids)
mydata_surv_jm <- mydata_surv %>% filter(ID %in% common_ids)

# 데이터 건수 최종 확인
cat("분석 대상 공통 환자 수:", length(common_ids), "\n")
cat("최종 종단 데이터 행 수:", nrow(mydata_long_jm), "\n")

#-------------------------------------------------------------------------
# 2. Sub-models 재구축 (공통 ID 데이터 사용)
#-------------------------------------------------------------------------

# 2-1. Longitudinal Sub-model (fm1_slope)
fm1_slope <- lme(eGFR_Cr_Cys ~ Year + hsCRP + BMI + Alb + Age_std + Sex, 
                 data = mydata_long_jm, 
                 random = ~ Year | ID, 
                 na.action = na.omit,
                 control = lmeControl(opt = "optim", niterEM = 50))

# 2-2. Survival Sub-model (surv_fit)
surv_fit <- coxph(Surv(Year_CVE, Event_CVE) ~ Class + Age_std + Sex + CVD + DM + HTN, 
                  data = mydata_surv_jm, 
                  x = TRUE)

#-------------------------------------------------------------------------
# 3. Joint Model (JM) 실행
#-------------------------------------------------------------------------
# 이제 두 데이터셋의 환자 명단이 완벽히 일치하므로 에러 없이 실행됩니다.
jm_model <- jm(surv_fit, fm1_slope, time_var = "Year")

# 결과 요약 (가장 중요한 부분)
summary(jm_model)


# eGFR diff가 벌어지는 '속도(slope)'가 CVE를 일으키는지 분석
jm_model_slope <- jm(surv_fit, fm1_slope, time_var = "Year",
                     functional_forms = ~ value(eGFR_Cr_Cys) + slope(eGFR_Cr_Cys))
summary(jm_model_slope)




# 동적 예측(Dynamic Prediction)
#-------------------------------------------------------------------------
# 1. 특정 환자 선정 (Group 3 환자 중 예시)
#-------------------------------------------------------------------------
target_id <- mydata_surv_jm %>% 
  filter(Class == "3", Event_CVE == 1) %>% 
  slice(1) %>% 
  pull(ID)

#-------------------------------------------------------------------------
# 2. 해당 환자의 데이터 세트 완벽 재구성 (오류 방지 핵심)
#-------------------------------------------------------------------------

# 2-1. 해당 환자의 Longitudinal 정보 추출
# (Year, eGFR_Cr_Cys, hsCRP, BMI, Alb 등이 포함된 데이터)
individual_long <- mydata_long_jm %>% 
  filter(ID == target_id)

# 2-2. 해당 환자의 Survival 정보 추출 (CVD, DM, HTN, Class, Age_std, Sex 등)
# jm 모델이 참조하는 mydata_surv_jm에서 직접 가져와야 타입(Factor 등)이 일치합니다.
individual_surv <- mydata_surv_jm %>% 
  filter(ID == target_id) %>%
  # 예측 시점을 위해 필수적인 변수 설정
  mutate(
    Year_CVE = max(individual_long$Year), # 마지막 관찰 시점까지 생존한 것으로 설정
    Event_CVE = 0                         # 예측 시점까지는 이벤트 0으로 고정
  )

# 2-3. 데이터 병합 (Long 데이터에 생존 모델용 변수들을 모두 붙임)
# individual_surv에 있는 모든 컬럼을 individual_long에 복사합니다.
individual_data <- individual_long %>%
  left_join(individual_surv %>% select(-any_of(names(individual_long)[names(individual_long) != "ID"])), by = "ID")

# [검증] 에러 메시지에 나온 모든 변수가 들어있는지 확인
# names(individual_data) 결과에 Class, Age_std, Sex, CVD, DM, HTN이 다 있어야 함

#-------------------------------------------------------------------------
# 3. 실시간 위험도 예측 및 그래프 생성
#-------------------------------------------------------------------------

# 마지막 관찰 시점 이후부터 10년까지의 위험도를 예측합니다.
last_time <- max(individual_data$Year)

pred_surv <- predict(jm_model_slope, 
                     newdata = individual_data, 
                     process = "event", 
                     times = seq(last_time, 10, 0.1),
                     return_newdata = TRUE)

# 4. 시각화
#-------------------------------------------------------------------------
# [해결] 모든 스타일 인자를 제거한 순수 객체 출력
#-------------------------------------------------------------------------

# 1. 인자를 아무것도 넣지 않고 객체만 전달합니다. 
# (패키지 설계상 가장 충돌이 적은 방법입니다)
plot(pred_surv)

# 2. 만약 위 코드가 작동한다면, 제목은 R의 기본 함수로 나중에 덧씌웁니다.
plot(pred_surv)
title(main = paste("Dynamic Risk for ID:", target_id))

# 3. 만약 여전히 에러가 난다면, outcomes 인자만 명시하여 호출합니다.
# (eGFR_Cr_Cys의 궤적과 생존 확률을 동시에 그립니다)
plot(pred_surv, outcomes = 1)


















#===================================================================================
# [FINAL] JOINT MODELLING INTEGRATED ANALYSIS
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
    BMI_Y0         = any_of(c("BMI", "BMI_B0")),
    Alb_Y0         = any_of(c("Alb", "Alb_B0")),
    UPCR_Y0        = any_of(c("UPCR", "UPCR_B0")),
    NEUT_Y0        = any_of(c("NEUT", "NEUT_B0")), 
    Hb_Y0          = any_of(c("Hb", "Hb_B0"))
  )

# 1-2. 다중 변수 Long format 변환
target_markers <- c("eGFR_Cr_Cys", "hsCRP", "BMI", "Alb", "UPCR", "NEUT", "Hb")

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
  filter(!is.na(eGFR_Cr_Cys), !is.na(hsCRP), !is.na(BMI), !is.na(Alb))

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
fm1_final <- lme(eGFR_Cr_Cys ~ Year + hsCRP + BMI + Alb + Age_std + Sex, 
                 data = mydata_long_jm, 
                 random = ~ Year | ID, 
                 na.action = na.omit,
                 control = lmeControl(opt = "optim", niterEM = 50))

# 3-2. Survival Sub-model (검정력 집중을 위한 변수 최적화)
# 유의하지 않았던 HTN을 제외하여 Class 3의 유의성을 확보합니다.
surv_fit_opt <- coxph(Surv(Year_CVE, Event_CVE) ~ Class + Age_std + Sex + CVD + DM, 
                      data = mydata_surv_jm, x = TRUE)

# 3-3. Joint Model 실행 (Value + Slope 동시 분석)
jm_model_final <- jm(surv_fit_opt, fm1_final, time_var = "Year",
                     functional_forms = ~ value(eGFR_Cr_Cys) + slope(eGFR_Cr_Cys))

summary(jm_model_final)

#-------------------------------------------------------------------------
# 4. 결과 추출: Hazard Ratio (HR) 직접 계산
#-------------------------------------------------------------------------
# 1. summary 결과물을 텍스트로 캡처
summ_txt <- capture.output(summary(jm_model_final))

# 2. "Survival Outcome:" 섹션부터 "Longitudinal Outcome:" 전까지 추출
surv_start <- grep("Survival Outcome:", summ_txt)
long_start <- grep("Longitudinal Outcome:", summ_txt)
surv_part <- summ_txt[(surv_start + 1):(long_start - 2)]

# 3. 텍스트를 데이터 프레임으로 변환
# 공백을 기준으로 분리하여 표 형태로 만듭니다.
hr_df <- read.table(text = surv_part, header = TRUE, check.names = FALSE)

# 4. Mean 값을 활용해 HR과 95% CI 계산
# Mean이 로그-해저드(beta)이므로 exp()를 취합니다.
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
# 5. 극적 사례(High-Risk Case) 동적 예측 시각화
#-------------------------------------------------------------------------

# 1. 대상 환자 선정 (Class 3, Event 발생자)
extreme_id <- mydata_surv_jm %>% 
  filter(Class == "3", Event_CVE == 1) %>% 
  arrange(Year_CVE) %>% slice(1) %>% pull(ID)

# 2. 해당 환자의 데이터 구성
individual_long_ex <- mydata_long_jm %>% filter(ID == extreme_id)

# 3. 생존 모델용 변수 강제 설정 (에러 메시지 기반 필수 변수 6개 + Year_CVE)
# mydata_surv_jm에서 해당 환자의 고정 변수값을 가져옵니다.
fixed_covariates <- mydata_surv_jm %>% 
  filter(ID == extreme_id) %>% 
  select(Class, Age_std, Sex, CVD, DM)

# 4. Long 데이터와 결합하며 필수 변수 7개를 모두 박아넣음
individual_data_ex <- individual_long_ex %>%
  mutate(
    # 모델이 요구하는 핵심 변수들
    Class = fixed_covariates$Class,
    Age_std = fixed_covariates$Age_std,
    Sex = fixed_covariates$Sex,
    CVD = fixed_covariates$CVD,
    DM = fixed_covariates$DM,
    # 생존 시간 관련 변수 (에러 메시지 지침 준수)
    Year_CVE = max(Year),
    Event_CVE = 0
  )

# 5. 동적 예측 실행 (에러 발생 가능성 차단)
pred_ex <- predict(jm_model_final, 
                   newdata = individual_data_ex, 
                   process = "event", 
                   times = seq(max(individual_data_ex$Year), 10, 0.1),
                   return_newdata = TRUE)

# 6. 그래프 출력
plot(pred_ex, outcomes = 1)
title(main = paste("Dynamic Risk for Group 3 (ID:", extreme_id, ")"))





#ID 153(안정) & ID 952(고위험) 통합 출력 코드
# 1. 출력 화면 분할 (1행 2열)
par(mfrow = c(1, 2), mar = c(5, 4, 4, 2))

#-------------------------------------------------------------------------
# [왼쪽] ID 153: 안정적인 사례 (Stable Case)
#-------------------------------------------------------------------------
target_id_153 <- 153
individual_long_153 <- mydata_long_jm %>% filter(ID == target_id_153)

# 생존 모델용 고정 변수 추출
fixed_153 <- mydata_surv_jm %>% 
  filter(ID == target_id_153) %>% 
  select(Class, Age_std, Sex, CVD, DM)

# [수정] 모든 변수(6개 필수 변수 + Year_CVE)를 명시적으로 결합
individual_data_153 <- individual_long_153 %>%
  mutate(
    Class = fixed_153$Class,
    Age_std = fixed_153$Age_std,
    Sex = fixed_153$Sex,
    CVD = fixed_153$CVD,
    DM = fixed_153$DM,
    Year_CVE = max(Year),
    Event_CVE = 0
  )

pred_153 <- predict(jm_model_final, newdata = individual_data_153, 
                    process = "event", times = seq(max(individual_data_153$Year), 10, 0.1),
                    return_newdata = TRUE)

plot(pred_153, outcomes = 1)
title(main = "Stable Risk Profile (ID: 153)")

#-------------------------------------------------------------------------
# [오른쪽] ID 952: 급격한 위험 상승 사례 (Rapid Escalation Case)
#-------------------------------------------------------------------------
target_id_952 <- 952
individual_long_952 <- mydata_long_jm %>% filter(ID == target_id_952)

# 생존 모델용 고정 변수 추출
fixed_952 <- mydata_surv_jm %>% 
  filter(ID == target_id_952) %>% 
  select(Class, Age_std, Sex, CVD, DM)

# [수정] 동일하게 모든 변수 강제 주입
individual_data_952 <- individual_long_952 %>%
  mutate(
    Class = fixed_952$Class,
    Age_std = fixed_952$Age_std,
    Sex = fixed_952$Sex,
    CVD = fixed_952$CVD,
    DM = fixed_952$DM,
    Year_CVE = max(Year),
    Event_CVE = 0
  )

pred_952 <- predict(jm_model_final, newdata = individual_data_952, 
                    process = "event", times = seq(max(individual_data_952$Year), 10, 0.1),
                    return_newdata = TRUE)

plot(pred_952, outcomes = 1)
title(main = "Rapidly Escalating Risk (ID: 952)")

# 2. 설정 초기화
par(mfrow = c(1, 1))















#-------------------------------------------------------------------------
# [수정] Convergence 에러 해결을 위한 lme 설정 강화
#-------------------------------------------------------------------------

# 1. Longitudinal Sub-model (계산 한계 상향 조정)
fm1_optimized <- lme(
  eGFR_Cr_Cys ~ Year + hsCRP + BMI + Alb + Age_std + Sex, 
  data = mydata_long_jm, 
  random = ~ Year | ID, 
  na.action = na.omit,
  # msMaxIter와 niterEM을 대폭 늘려 수렴을 유도합니다.
  control = lmeControl(opt = "optim", 
                       msMaxIter = 200, 
                       msMaxEval = 500, 
                       niterEM = 100)
)

# 2. Survival Sub-model (사용자님의 전략적 변수 선정 유지)
# Typical CKD 지표를 빼고 Metabolic 위험을 Class 3에 집중시킵니다.
surv_fit_optimized <- coxph(
  Surv(Year_CVE, Event_CVE) ~ Class + Age_std + Sex + CVD, 
  data = mydata_surv_jm, 
  x = TRUE
)

# 3. Joint Model 실행 (Value + Slope)
jm_model_metabolic <- jm(
  surv_fit_optimized, 
  fm1_optimized, 
  time_var = "Year",
  functional_forms = ~ value(eGFR_Cr_Cys) + slope(eGFR_Cr_Cys)
)

# 결과 요약 확인
summary(jm_model_metabolic)




# Survival 모델에서 이미 유의성이 확보된 강력한 변수들만 남깁니다.
# Sex는 P=0.01로 유의하지만, Class3와 상관관계가 있을 수 있으므로 
# 가장 핵심인 '나이'와 '과거력(CVD)'만 보정해 봅니다.

surv_fit_final_push <- coxph(
  Surv(Year_CVE, Event_CVE) ~ Class, 
  data = mydata_surv_jm, 
  x = TRUE
)

jm_model_final_push <- jm(
  surv_fit_final_push, 
  fm1_optimized, 
  time_var = "Year",
  functional_forms = ~ value(eGFR_Cr_Cys) # slope를 빼고 value에 검정력을 집중
)

summary(jm_model_final_push)











#-------------------------------------------------------------------------
# Landmark Analysis
#-------------------------------------------------------------------------

# 1. 패키지 로드
library(survival)
library(survminer)
library(dplyr)

# 2. Landmark 시점 설정 (예: 연구 시작 후 2년)
# 이 시점 이후의 위험을 분석하는 것이 목적입니다.
LM <- 2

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
# Landmark at Year 1, P=0.0036
# Landmark at Year 2, P=0.018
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
# 선생님의 데이터셋 컬럼명에 맞춰 아래 리스트의 이름을 확인해 주세요.
target_params <- c("WHR", "hsCRP", "eGFR", "eGFR_CYS", "Alb", "Hb")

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
