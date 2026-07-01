rm(list=ls())

# read data
getwd()
data <- read.csv("data_total.csv")


# Build up the baseline data from raw data
library(dplyr)
data %>%
  select(ID,
         
         #DB1
         SUBJECT_NO,
         ORG,
         #ORG_CODE,
         ICDTC,
         BRTHDTC,
         SEX,
         AGE_N,
         AGE_C,
         GENDER,
         IN_YEAR,
         C_EOS,
         C_EOS_O,
         EOS_DATE,
         C_EOS_YN,
         C_EOS_YN_C,
         C_EOS_YN_C_OT,
         C_EOS_FU_YN_1,
         C_EOS_SAMP_YN,
         C_CKD,
         CCI_MI_N,
         CCI_CHF_N,
         CCI_PVD_N,
         CCI_CVD_N,
         CCI_DEME_N,
         CCI_COPD_N,
         CCI_CTD_N,
         CCI_PUD_N,
         CCI_MLD_N,
         CCI_DM_N,
         CCI_HEMI_N,
         CCI_MSRD_N,
         CCI_DMOD_N,
         CCI_TUMOR_N,
         CCI_LYMPHO_N,
         CCI_LEUK_N,
         CCI_MSLD_N,
         CCI_METACA_N,
         CCI_AIDS_N,
         CCI_S1,
         #CCI_AGE_S,
         CCI_S2,
         MCCU_C,
         MCCA_C,
         MH_CAD,
         MH_CAD_DX,
         MH_DM,
         MH_DM_DX,
         MH_DM_DX_O,
         MH_HTN,
         MH_HTN_DX,
         MH_ARR,
         MH_ARR_DX,
         MH_OT_1,
         MH_OTS_1,
         MH_OT_2,
         MH_OTS_2,
         MH_OT_3,
         MH_OTS_3,
         MH_OT_4,
         MH_OTS_4,
         MH_OT_5,
         MH_OTS_5,
         MH_OT_6,
         MH_OTS_6,
         MH_C,
         MACE_C,
         C_SMK_B0,
         C_PK_B0,
         C_YR_B0,
         C_SMK_M6,
         C_PK_M6,
         C_YR_M6,
         C_SMK_Y1,
         C_PK_Y1,
         C_YR_Y1,
         C_REGIS,
         C_OCCU,
         C_WORK,
         C_MARI,
         C_INSUR,
         C_ES,
         C_FM,
         C_EDU,
         C_PRD,
         C_BX_N,
         C_WORK_Y1,
         C_MARI_Y1,
         C_WORK_Y2,
         C_MARI_Y2,
         C_WORK_Y3,
         C_MARI_Y3,
         C_WORK_Y4,
         C_MARI_Y4,
         C_WORK_Y5,
         C_MARI_Y5,
         C_WORK_Y6,
         C_MARI_Y6,
         C_WORK_Y7,
         C_MARI_Y7,
         C_WORK_Y8,
         C_MARI_Y8,
         C_WORK_Y9,
         C_MARI_Y9,
         C_AMB_B0,
         C_VA_B0,
         C_FEED_B0,
         C_AMB_M6,
         C_VA_M6,
         C_FEED_M6,
         C_AMB_Y1,
         C_VA_Y1,
         C_FEED_Y1,
         C_AMB_Y2,
         C_VA_Y2,
         C_FEED_Y2,
         C_AMB_Y3,
         C_VA_Y3,
         C_FEED_Y3,
         C_AMB_Y4,
         C_VA_Y4,
         C_FEED_Y4,
         C_AMB_Y5,
         C_VA_Y5,
         C_FEED_Y5,
         C_AMB_Y6,
         C_VA_Y6,
         C_FEED_Y6,
         C_AMB_Y7,
         C_VA_Y7,
         C_FEED_Y7,
         C_AMB_Y8,
         C_VA_Y8,
         C_FEED_Y8,
         C_AMB_Y9,
         C_VA_Y9,
         C_FEED_Y9,
         
         
         #DB2
         SUBJECT_NO,
         DATE_GFRS_INI,
         AGE_GFRS_INI,
         INITIAL_CR,
         INITIAL_GFR,
         CENTRAL_GFR_DATE_B0,
         C_AGE_B0,
         CENTRAL_GFR_AGE_B0,
         C_CR_I_B0,
         CENTRAL_CR_B0,
         CENTRAL_GFR_B0,
         EPI_CR_B0,
         EPI_CYS_B0,
         EPI_CRCYS_B0,
         STAGE_CR_B0,
         STAGE_CYS_B0,
         STAGE_CRCYS_B0,
         STAGE2_B0,
         CENTRAL_GFR_DATE_M6,
         C_AGE_M6,
         CENTRAL_GFR_AGE_M6,
         C_CR_I_M6,
         CENTRAL_CR_M6,
         CENTRAL_GFR_M6,
         EPI_CR_M6,
         EPI_CYS_M6,
         EPI_CRCYS_M6,
         STAGE_CR_M6,
         STAGE_CYS_M6,
         STAGE_CRCYS_M6,
         STAGE2_M6,
         CENTRAL_GFR_DATE_Y1,
         C_AGE_Y1,
         CENTRAL_GFR_AGE_Y1,
         C_CR_I_Y1,
         CENTRAL_CR_Y1,
         CENTRAL_GFR_Y1,
         EPI_CR_Y1,
         EPI_CYS_Y1,
         EPI_CRCYS_Y1,
         STAGE_CR_Y1,
         STAGE_CYS_Y1,
         STAGE_CRCYS_Y1,
         STAGE2_Y1,
         CENTRAL_GFR_DATE_Y2,
         C_AGE_Y2,
         CENTRAL_GFR_AGE_Y2,
         C_CR_I_Y2,
         CENTRAL_CR_Y2,
         CENTRAL_GFR_Y2,
         EPI_CR_Y2,
         EPI_CYS_Y2,
         EPI_CRCYS_Y2,
         STAGE_CR_Y2,
         STAGE_CYS_Y2,
         STAGE_CRCYS_Y2,
         STAGE2_Y2,
         CENTRAL_GFR_DATE_Y3,
         C_AGE_Y3,
         CENTRAL_GFR_AGE_Y3,
         C_CR_I_Y3,
         CENTRAL_CR_Y3,
         CENTRAL_GFR_Y3,
         EPI_CR_Y3,
         EPI_CYS_Y3,
         EPI_CRCYS_Y3,
         STAGE_CR_Y3,
         STAGE_CYS_Y3,
         STAGE_CRCYS_Y3,
         STAGE2_Y3,
         CENTRAL_GFR_DATE_Y4,
         C_AGE_Y4,
         CENTRAL_GFR_AGE_Y4,
         C_CR_I_Y4,
         CENTRAL_CR_Y4,
         CENTRAL_GFR_Y4,
         EPI_CR_Y4,
         EPI_CYS_Y4,
         EPI_CRCYS_Y4,
         STAGE_CR_Y4,
         STAGE_CYS_Y4,
         STAGE_CRCYS_Y4,
         STAGE2_Y4,
         CENTRAL_GFR_DATE_Y5,
         C_AGE_Y5,
         CENTRAL_GFR_AGE_Y5,
         C_CR_I_Y5,
         CENTRAL_CR_Y5,
         CENTRAL_GFR_Y5,
         EPI_CR_Y5,
         EPI_CYS_Y5,
         EPI_CRCYS_Y5,
         STAGE_CR_Y5,
         STAGE_CYS_Y5,
         STAGE_CRCYS_Y5,
         STAGE2_Y5,
         CENTRAL_GFR_DATE_Y6,
         C_AGE_Y6,
         CENTRAL_GFR_AGE_Y6,
         C_CR_I_Y6,
         CENTRAL_CR_Y6,
         CENTRAL_GFR_Y6,
         EPI_CR_Y6,
         EPI_CYS_Y6,
         EPI_CRCYS_Y6,
         STAGE_CR_Y6,
         STAGE_CYS_Y6,
         STAGE_CRCYS_Y6,
         STAGE2_Y6,
         CENTRAL_GFR_DATE_Y7,
         C_AGE_Y7,
         CENTRAL_GFR_AGE_Y7,
         C_CR_I_Y7,
         CENTRAL_CR_Y7,
         CENTRAL_GFR_Y7,
         EPI_CR_Y7,
         EPI_CYS_Y7,
         EPI_CRCYS_Y7,
         STAGE_CR_Y7,
         STAGE_CYS_Y7,
         STAGE_CRCYS_Y7,
         STAGE2_Y7,
         CENTRAL_GFR_DATE_Y8,
         C_AGE_Y8,
         CENTRAL_GFR_AGE_Y8,
         C_CR_I_Y8,
         CENTRAL_CR_Y8,
         CENTRAL_GFR_Y8,
         EPI_CR_Y8,
         EPI_CYS_Y8,
         EPI_CRCYS_Y8,
         STAGE_CR_Y8,
         STAGE_CYS_Y8,
         STAGE_CRCYS_Y8,
         STAGE2_Y8,
         
         
         #DB3
         SUBJECT_NO,
         BMI1_WT_B0,
         BMI1_HT_B0,
         BMI1_B0,
         BMI_C_B0,
         WT_HT_B0,
         BMI1_WT_M6,
         BMI1_HT_M6,
         BMI1_M6,
         BMI_C_M6,
         WT_HT_M6,
         BMI1_WT_Y1,
         BMI1_HT_Y1,
         BMI1_Y1,
         BMI_C_Y1,
         WT_HT_Y1,
         BMI1_WT_Y2,
         BMI1_HT_Y2,
         BMI1_Y2,
         BMI_C_Y2,
         WT_HT_Y2,
         BMI1_WT_Y3,
         BMI1_HT_Y3,
         BMI1_Y3,
         BMI_C_Y3,
         WT_HT_Y3,
         BMI1_WT_Y4,
         BMI1_HT_Y4,
         BMI1_Y4,
         BMI_C_Y4,
         WT_HT_Y4,
         BMI1_WT_Y5,
         BMI1_HT_Y5,
         BMI1_Y5,
         BMI_C_Y5,
         WT_HT_Y5,
         BMI1_WT_Y6,
         BMI1_HT_Y6,
         BMI1_Y6,
         BMI_C_Y6,
         WT_HT_Y6,
         BMI1_WT_Y7,
         BMI1_HT_Y7,
         BMI1_Y7,
         BMI_C_Y7,
         WT_HT_Y7,
         BMI1_WT_Y8,
         BMI1_HT_Y8,
         BMI1_Y8,
         BMI_C_Y8,
         WT_HT_Y8,
         BMI1_WT_Y9,
         BMI1_HT_Y9,
         BMI1_Y9,
         BMI_C_Y9,
         WT_HT_Y9,
         BSA_B0,
         BSA_Y4,
         WST_B0,
         HIP_B0,
         WHR_B0,
         WST_M6,
         HIP_M6,
         WHR_M6,
         WST_Y1,
         HIP_Y1,
         WHR_Y1,
         WST_Y2,
         HIP_Y2,
         WHR_Y2,
         WST_Y3,
         HIP_Y3,
         WHR_Y3,
         WST_Y4,
         HIP_Y4,
         WHR_Y4,
         WST_Y5,
         HIP_Y5,
         WHR_Y5,
         WST_Y6,
         HIP_Y6,
         WHR_Y6,
         WST_Y7,
         HIP_Y7,
         WHR_Y7,
         WST_Y8,
         HIP_Y8,
         WHR_Y8,
         WST_Y9,
         HIP_Y9,
         WHR_Y9,
         SBP_B0,
         DBP_B0,
         PP_B0,
         PP_C_B0,
         MBP_B0,
         SBP_M6,
         DBP_M6,
         PP_M6,
         PP_C_M6,
         MBP_M6,
         SBP_Y1,
         DBP_Y1,
         PP_Y1,
         PP_C_Y1,
         MBP_Y1,
         SBP_Y2,
         DBP_Y2,
         PP_Y2,
         PP_C_Y2,
         MBP_Y2,
         SBP_Y3,
         DBP_Y3,
         PP_Y3,
         PP_C_Y3,
         MBP_Y3,
         SBP_Y4,
         DBP_Y4,
         PP_Y4,
         PP_C_Y4,
         MBP_Y4,
         SBP_Y5,
         DBP_Y5,
         PP_Y5,
         PP_C_Y5,
         MBP_Y5,
         SBP_Y6,
         DBP_Y6,
         PP_Y6,
         PP_C_Y6,
         MBP_Y6,
         SBP_Y7,
         DBP_Y7,
         PP_Y7,
         PP_C_Y7,
         MBP_Y7,
         SBP_Y8,
         DBP_Y8,
         PP_Y8,
         PP_C_Y8,
         MBP_Y8,
         SBP_Y9,
         DBP_Y9,
         PP_Y9,
         PP_C_Y9,
         MBP_Y9,
         SBP_C,
         DBP_C,
         
         #DB4
         SUBJECT_NO,
         WBC_B0,
         NEUT_B0,
         PLT_B0,
         HG_B0,
         HCT_B0,
         RETI_B0,
         CRET_B0,
         WBC_M6,
         NEUT_M6,
         PLT_M6,
         HG_M6,
         HCT_M6,
         RETI_M6,
         CRET_M6,
         WBC_Y1,
         NEUT_Y1,
         PLT_Y1,
         HG_Y1,
         HCT_Y1,
         RETI_Y1,
         CRET_Y1,
         WBC_Y2,
         NEUT_Y2,
         PLT_Y2,
         HG_Y2,
         HCT_Y2,
         RETI_Y2,
         CRET_Y2,
         WBC_Y3,
         NEUT_Y3,
         PLT_Y3,
         HG_Y3,
         HCT_Y3,
         RETI_Y3,
         CRET_Y3,
         WBC_Y4,
         NEUT_Y4,
         PLT_Y4,
         HG_Y4,
         HCT_Y4,
         RETI_Y4,
         CRET_Y4,
         WBC_Y5,
         NEUT_Y5,
         PLT_Y5,
         HG_Y5,
         HCT_Y5,
         RETI_Y5,
         CRET_Y5,
         WBC_Y6,
         NEUT_Y6,
         PLT_Y6,
         HG_Y6,
         HCT_Y6,
         RETI_Y6,
         CRET_Y6,
         WBC_Y7,
         NEUT_Y7,
         PLT_Y7,
         HG_Y7,
         HCT_Y7,
         RETI_Y7,
         CRET_Y7,
         WBC_Y8,
         NEUT_Y8,
         PLT_Y8,
         HG_Y8,
         HCT_Y8,
         RETI_Y8,
         CRET_Y8,
         WBC_Y9,
         NEUT_Y9,
         PLT_Y9,
         HG_Y9,
         HCT_Y9,
         RETI_Y9,
         CRET_Y9,
         IRON_B0,
         TIBC_B0,
         TF_S_B0,
         IRON_M6,
         TIBC_M6,
         TF_S_M6,
         IRON_Y1,
         TIBC_Y1,
         TF_S_Y1,
         IRON_Y3,
         TIBC_Y3,
         TF_S_Y3,
         IRON_Y7,
         TIBC_Y7,
         TF_S_Y7,
         HG_C,
         ANEMIA_YN,
         HG_GRADE,
         HG_HIGH,
         HG_5G,
         TSAT_C,
         TSAT_DIST,
         FERR_C,
         FERR_C2,
         FERR_DIST,
         FE_LACK,
         
         
         #DB5
         SUBJECT_NO,
         C_CHEMD_INI,
         C_BUN_INI,
         C_BUN_B0,
         C_CYS_C_B0,
         C_CTT_B0,
         C_UA_B0,
         C_CA_B0,
         C_P_B0,
         C_ALB_B0,
         C_AP_B0,
         C_TB_B0,
         C_FERR_B0,
         C_TC_B0,
         C_LDL_B0,
         C_HDL_B0,
         C_TG_B0,
         C_FBS_B0,
         C_HBA1C_B0,
         C_PTH_B0,
         C_25VD_B0,
         C_125VD_B0,
         C_NA_B0,
         C_K_B0,
         C_CL_B0,
         C_TCO2_B0,
         C_CRP_B0,
         C_CRP1_B0,
         CRP_B0,
         C_BUN_M6,
         C_UA_M6,
         C_CA_M6,
         C_P_M6,
         C_ALB_M6,
         C_AP_M6,
         C_TB_M6,
         C_FBS_M6,
         C_HBA1C_M6,
         C_NA_M6,
         C_K_M6,
         C_CL_M6,
         C_TCO2_M6,
         C_BUN_Y1,
         C_CYS_C_Y1,
         C_CTT_Y1,
         C_UA_Y1,
         C_CA_Y1,
         C_P_Y1,
         C_ALB_Y1,
         C_AP_Y1,
         C_TB_Y1,
         C_FERR_Y1,
         C_TC_Y1,
         C_LDL_Y1,
         C_HDL_Y1,
         C_TG_Y1,
         C_FBS_Y1,
         C_HBA1C_Y1,
         C_PTH_Y1,
         C_25VD_Y1,
         C_125VD_Y1,
         C_NA_Y1,
         C_K_Y1,
         C_CL_Y1,
         C_TCO2_Y1,
         C_CRP_Y1,
         C_CRP1_Y1,
         CRP_Y1,
         C_BUN_Y2,
         C_UA_Y2,
         C_CA_Y2,
         C_P_Y2,
         C_ALB_Y2,
         C_AP_Y2,
         C_TB_Y2,
         C_FBS_Y2,
         C_HBA1C_Y2,
         C_NA_Y2,
         C_K_Y2,
         C_CL_Y2,
         C_TCO2_Y2,
         C_BUN_Y3,
         C_CYS_C_Y3,
         C_CTT_Y3,
         C_UA_Y3,
         C_CA_Y3,
         C_P_Y3,
         C_ALB_Y3,
         C_AP_Y3,
         C_TB_Y3,
         C_FERR_Y3,
         C_TC_Y3,
         C_LDL_Y3,
         C_HDL_Y3,
         C_TG_Y3,
         C_FBS_Y3,
         C_HBA1C_Y3,
         C_PTH_Y3,
         C_25VD_Y3,
         C_125VD_Y3,
         C_NA_Y3,
         C_K_Y3,
         C_CL_Y3,
         C_TCO2_Y3,
         C_CRP_Y3,
         C_CRP1_Y3,
         CRP_Y3,
         C_BUN_Y4,
         C_UA_Y4,
         C_CA_Y4,
         C_P_Y4,
         C_ALB_Y4,
         C_AP_Y4,
         C_TB_Y4,
         C_FBS_Y4,
         C_HBA1C_Y4,
         C_NA_Y4,
         C_K_Y4,
         C_CL_Y4,
         C_TCO2_Y4,
         C_BUN_Y5,
         C_UA_Y5,
         C_CA_Y5,
         C_P_Y5,
         C_ALB_Y5,
         C_AP_Y5,
         C_TB_Y5,
         C_FBS_Y5,
         C_HBA1C_Y5,
         C_NA_Y5,
         C_K_Y5,
         C_CL_Y5,
         C_TCO2_Y5,
         C_BUN_Y6,
         C_UA_Y6,
         C_CA_Y6,
         C_P_Y6,
         C_ALB_Y6,
         C_AP_Y6,
         C_TB_Y6,
         C_FBS_Y6,
         C_HBA1C_Y6,
         C_NA_Y6,
         C_K_Y6,
         C_CL_Y6,
         C_TCO2_Y6,
         C_BUN_Y7,
         C_CYS_C_Y7,
         C_CTT_Y7,
         C_UA_Y7,
         C_CA_Y7,
         C_P_Y7,
         C_ALB_Y7,
         C_AP_Y7,
         C_TB_Y7,
         C_FERR_Y7,
         C_TC_Y7,
         C_LDL_Y7,
         C_HDL_Y7,
         C_TG_Y7,
         C_FBS_Y7,
         C_HBA1C_Y7,
         C_PTH_Y7,
         C_25VD_Y7,
         C_125VD_Y7,
         C_NA_Y7,
         C_K_Y7,
         C_CL_Y7,
         C_TCO2_Y7,
         C_CRP_Y7,
         C_CRP1_Y7,
         CRP_Y7,
         C_BUN_Y8,
         C_UA_Y8,
         C_CA_Y8,
         C_P_Y8,
         C_ALB_Y8,
         C_AP_Y8,
         C_TB_Y8,
         C_FBS_Y8,
         C_HBA1C_Y8,
         C_NA_Y8,
         C_K_Y8,
         C_CL_Y8,
         C_TCO2_Y8,
         C_BUN_Y9,
         C_UA_Y9,
         C_CA_Y9,
         C_P_Y9,
         C_ALB_Y9,
         C_AP_Y9,
         C_TB_Y9,
         C_FBS_Y9,
         C_HBA1C_Y9,
         C_NA_Y9,
         C_K_Y9,
         C_CL_Y9,
         C_TCO2_Y9,
         
         
         #DB6
         SUBJECT_NO,
         C_24UA_ND_B0,
         C_UV_B0,
         C_UCR1_B0,
         C_UPROT1_B0,
         C_UNA_B0,
         C_UK_B0,
         C_UCL_B0,
         C_UAC1_B0,
         C_UPHO1_B0,
         C_UUN_B0,
         C_UUA_B0,
         UPROT_C_B0,
         C_24UA_ND_Y3,
         C_UV_Y3,
         C_UCR1_Y3,
         C_UPROT1_Y3,
         C_UNA_Y3,
         C_UK_Y3,
         C_UCL_Y3,
         C_UAC1_Y3,
         C_UPHO1_Y3,
         C_UUN_Y3,
         C_UUA_Y3,
         UPROT_C_Y3,
         C_24UA_ND_Y7,
         C_UV_Y7,
         C_UCR1_Y7,
         C_UPROT1_Y7,
         C_UNA_Y7,
         C_UK_Y7,
         C_UCL_Y7,
         C_UAC1_Y7,
         C_UPHO1_Y7,
         C_UUN_Y7,
         C_UUA_Y7,
         UPROT_C_Y7,
         SUR_ND_B0,
         C_UPH_B0,
         C_UWBC_B0,
         C_URBC_B0,
         UALB_B0,
         UCR_B0,
         UPROT_B0,
         UPCR_B0,
         UACR_B0,
         SUR_ND_M6,
         C_UPH_M6,
         C_UWBC_M6,
         C_URBC_M6,
         UALB_M6,
         UCR_M6,
         UPROT_M6,
         UPCR_M6,
         UACR_M6,
         SUR_ND_Y1,
         C_UPH_Y1,
         C_UWBC_Y1,
         C_URBC_Y1,
         UALB_Y1,
         UCR_Y1,
         UPROT_Y1,
         UPCR_Y1,
         UACR_Y1,
         SUR_ND_Y2,
         C_UPH_Y2,
         C_UWBC_Y2,
         C_URBC_Y2,
         SUR_ND_Y3,
         C_UPH_Y3,
         C_UWBC_Y3,
         C_URBC_Y3,
         SUR_ND_Y4,
         C_UPH_Y4,
         C_UWBC_Y4,
         C_URBC_Y4,
         SUR_ND_Y5,
         C_UPH_Y5,
         C_UWBC_Y5,
         C_URBC_Y5,
         SUR_ND_Y6,
         C_UPH_Y6,
         C_UWBC_Y6,
         C_URBC_Y6,
         SUR_ND_Y7,
         C_UPH_Y7,
         C_UWBC_Y7,
         C_URBC_Y7,
         SUR_ND_Y8,
         C_UPH_Y8,
         C_UWBC_Y8,
         C_URBC_Y8,
         SUR_ND_Y9,
         C_UPH_Y9,
         C_UWBC_Y9,
         C_URBC_Y9,
         
         
         #DB7
         SUBJECT_NO,
         VAL_VIT_D3,
         VAL_VIT_D3_M6,
         VAL_VIT_D3_Y1,
         VAL_VIT_D3_Y2,
         VAL_VIT_D3_Y3,
         VAL_VIT_D3_Y5,
         VAL_VIT_D3_Y7,
         VAL_VIT_D,
         VAL_VIT_D_M6,
         VAL_VIT_D_Y1,
         VAL_VIT_D_Y2,
         VAL_VIT_D_Y3,
         VAL_VIT_D_Y5,
         VAL_VIT_D_Y7,
         VAL_CA,
         VAL_CL,
         VAL_CR,
         VAL_CR_M6,
         VAL_CR_Y1,
         VAL_CR_Y2,
         VAL_CR_Y3,
         VAL_CR_Y4,
         VAL_CR_Y5,
         VAL_CR_Y6,
         VAL_CR_Y7,
         VAL_CR_Y8,
         VAL_CR_Y9,
         VAL_CYS,
         VAL_CYS_M6,
         VAL_CYS_Y1,
         VAL_CYS_Y2,
         VAL_CYS_Y3,
         VAL_CYS_Y4,
         VAL_CYS_Y5,
         VAL_CYS_Y6,
         VAL_CYS_Y7,
         VAL_CYS_Y8,
         VAL_CYS_Y9,
         VAL_MG,
         VAL_PTH,
         VAL_PTH_M6,
         VAL_PTH_Y1,
         VAL_PTH_Y2,
         VAL_PTH_Y3,
         VAL_PTH_Y5,
         VAL_PTH_Y7,
         VAL_P,
         VAL_K,
         VAL_NA,
         VAL_TROT,
         VAL_TROT_M6,
         VAL_TROT_Y1,
         VAL_TROT_Y2,
         VAL_TROT_Y3,
         VAL_TROT_Y5,
         VAL_TROT_Y7,
         VAL_UA,
         VIT_D_C,
         VIT_D_C2,
         VIT_RATIO,
         PTH_C,
         FGF23,
         OP_SERUM,
         HP_SERUM,
         KLO_SERUM,
         AD_SERUM,
         KLO_UR,
         AN_UR,
         CR_UR,
         ANCR_UR,
         ANCR_UR_N,
         FEP,
         FGF23_D,
         FGF23_D3,
         FEP_FGF,
         
         
         #DB8
         SUBJECT_NO,
         VAL_AC_RATIO,
         VAL_AC_RATIO_M6,
         VAL_AC_RATIO_Y1,
         VAL_AC_RATIO_Y2,
         VAL_AC_RATIO_Y3,
         VAL_AC_RATIO_Y5,
         VAL_AC_RATIO_Y7,
         VAL_CA_URINE,
         VAL_CA_URINE_M6,
         VAL_CA_URINE_Y1,
         VAL_CA_URINE_Y2,
         VAL_CA_URINE_Y3,
         VAL_CA_URINE_Y5,
         VAL_CA_URINE_Y7,
         VAL_CL_URINE,
         VAL_CL_URINE_M6,
         VAL_CL_URINE_Y1,
         VAL_CL_URINE_Y2,
         VAL_CL_URINE_Y3,
         VAL_CL_URINE_Y5,
         VAL_CL_URINE_Y7,
         VAL_CR_URINE,
         VAL_CR_URINE_M6,
         VAL_CR_URINE_Y1,
         VAL_CR_URINE_Y2,
         VAL_CR_URINE_Y3,
         VAL_CR_URINE_Y5,
         VAL_CR_URINE_Y7,
         VAL_K_URINE,
         VAL_K_URINE_M6,
         VAL_K_URINE_Y1,
         VAL_K_URINE_Y2,
         VAL_K_URINE_Y3,
         VAL_K_URINE_Y5,
         VAL_K_URINE_Y7,
         VAL_ALB_URINE,
         VAL_ALB_URINE_M6,
         VAL_ALB_URINE_Y1,
         VAL_ALB_URINE_Y2,
         VAL_ALB_URINE_Y3,
         VAL_ALB_URINE_Y5,
         VAL_ALB_URINE_Y7,
         VAL_OSMO_URINE,
         VAL_OSMO_URINE_M6,
         VAL_OSMO_URINE_Y1,
         VAL_OSMO_URINE_Y2,
         VAL_OSMO_URINE_Y3,
         VAL_OSMO_URINE_Y5,
         VAL_OSMO_URINE_Y7,
         VAL_P_URINE,
         VAL_P_URINE_M6,
         VAL_P_URINE_Y1,
         VAL_P_URINE_Y2,
         VAL_P_URINE_Y3,
         VAL_P_URINE_Y5,
         VAL_P_URINE_Y7,
         VAL_PC_RATIO,
         VAL_PC_RATIO_M6,
         VAL_PC_RATIO_Y1,
         VAL_PC_RATIO_Y2,
         VAL_PC_RATIO_Y3,
         VAL_PC_RATIO_Y5,
         VAL_PC_RATIO_Y7,
         VAL_PROT_URINE,
         VAL_PROT_URINE_M6,
         VAL_PROT_URINE_Y1,
         VAL_PROT_URINE_Y2,
         VAL_PROT_URINE_Y3,
         VAL_PROT_URINE_Y5,
         VAL_PROT_URINE_Y7,
         VAL_NA_URINE,
         VAL_NA_URINE_M6,
         VAL_NA_URINE_Y1,
         VAL_NA_URINE_Y2,
         VAL_NA_URINE_Y3,
         VAL_NA_URINE_Y5,
         VAL_NA_URINE_Y7,
         VAL_UA_URINE,
         VAL_UA_URINE_M6,
         VAL_UA_URINE_Y1,
         VAL_UA_URINE_Y2,
         VAL_UA_URINE_Y3,
         VAL_UA_URINE_Y5,
         VAL_UA_URINE_Y7,
         VAL_UREA_URINE,
         VAL_UREA_URINE_M6,
         VAL_UREA_URINE_Y1,
         VAL_UREA_URINE_Y2,
         VAL_UREA_URINE_Y3,
         VAL_UREA_URINE_Y5,
         VAL_UREA_URINE_Y7,
         CA_CR,
         P_CR,
         UREA_CR,
         UA_CR,
         NA_CR,
         K_CR,
         CL_CR,
         PR_CR,
         ALB_CR,
         ALB_PR,
         UPCR_CEN_C,
         UACR_CEN_C,
         
         
         #DB9
         SUBJECT_NO,
         C_AHTN_NO_B0,
         C_ACEI_B0,
         C_CM1_B0,
         C_D1_B0,
         C_ARB_B0,
         C_CM2_B0,
         C_D2_B0,
         C_DIU_B0,
         C_CM3_B0,
         C_D3_B0,
         C_BB_B0,
         C_CM4_B0,
         C_D4_B0,
         C_NIT_B0,
         C_CM6_B0,
         C_D6_B0,
         C_NDCCB_B0,
         C_CM7_B0,
         C_D7_B0,
         C_DCCB_B0,
         C_CM8_B0,
         C_D8_B0,
         C_AB_B0,
         C_CM9_B0,
         C_D9_B0,
         C_MNX_B0,
         C_CM10_B0,
         C_D10_B0,
         C_HT_O_B0,
         C_CM11_B0,
         C_D11_B0,
         C_HT_O1_B0,
         C_CM12_B0,
         C_D12_B0,
         DRUG_ANTHTN_B0,
         DRUG_ANTHTN_YN_B0,
         C_AHTN_NO_M6,
         C_ACEI_M6,
         C_CM1_M6,
         C_D1_M6,
         C_ARB_M6,
         C_CM2_M6,
         C_D2_M6,
         C_DIU_M6,
         C_CM3_M6,
         C_D3_M6,
         C_BB_M6,
         C_CM4_M6,
         C_D4_M6,
         C_NIT_M6,
         C_CM6_M6,
         C_D6_M6,
         C_NDCCB_M6,
         C_CM7_M6,
         C_D7_M6,
         C_DCCB_M6,
         C_CM8_M6,
         C_D8_M6,
         C_AB_M6,
         C_CM9_M6,
         C_D9_M6,
         C_MNX_M6,
         C_CM10_M6,
         C_D10_M6,
         C_HT_O_M6,
         C_CM11_M6,
         C_D11_M6,
         C_HT_O1_M6,
         C_CM12_M6,
         C_D12_M6,
         C_AHTN_NO_Y1,
         C_ACEI_Y1,
         C_CM1_Y1,
         C_D1_Y1,
         C_ARB_Y1,
         C_CM2_Y1,
         C_D2_Y1,
         C_DIU_Y1,
         C_CM3_Y1,
         C_D3_Y1,
         C_BB_Y1,
         C_CM4_Y1,
         C_D4_Y1,
         C_NIT_Y1,
         C_CM6_Y1,
         C_D6_Y1,
         C_NDCCB_Y1,
         C_CM7_Y1,
         C_D7_Y1,
         C_DCCB_Y1,
         C_CM8_Y1,
         C_D8_Y1,
         C_AB_Y1,
         C_CM9_Y1,
         C_D9_Y1,
         C_MNX_Y1,
         C_CM10_Y1,
         C_D10_Y1,
         C_HT_O_Y1,
         C_CM11_Y1,
         C_D11_Y1,
         C_HT_O1_Y1,
         C_CM12_Y1,
         C_D12_Y1,
         C_AHTN_NO_Y2,
         C_ACEI_Y2,
         C_CM1_Y2,
         C_D1_Y2,
         C_ARB_Y2,
         C_CM2_Y2,
         C_D2_Y2,
         C_DIU_Y2,
         C_CM3_Y2,
         C_D3_Y2,
         C_BB_Y2,
         C_CM4_Y2,
         C_D4_Y2,
         C_NIT_Y2,
         C_CM6_Y2,
         C_D6_Y2,
         C_NDCCB_Y2,
         C_CM7_Y2,
         C_D7_Y2,
         C_DCCB_Y2,
         C_CM8_Y2,
         C_D8_Y2,
         C_AB_Y2,
         C_CM9_Y2,
         C_D9_Y2,
         C_MNX_Y2,
         C_CM10_Y2,
         C_D10_Y2,
         C_HT_O_Y2,
         C_CM11_Y2,
         C_D11_Y2,
         C_HT_O1_Y2,
         C_CM12_Y2,
         C_D12_Y2,
         C_AHTN_NO_Y3,
         C_ACEI_Y3,
         C_CM1_Y3,
         C_D1_Y3,
         C_ARB_Y3,
         C_CM2_Y3,
         C_D2_Y3,
         C_DIU_Y3,
         C_CM3_Y3,
         C_D3_Y3,
         C_BB_Y3,
         C_CM4_Y3,
         C_D4_Y3,
         C_NIT_Y3,
         C_CM6_Y3,
         C_D6_Y3,
         C_NDCCB_Y3,
         C_CM7_Y3,
         C_D7_Y3,
         C_DCCB_Y3,
         C_CM8_Y3,
         C_D8_Y3,
         C_AB_Y3,
         C_CM9_Y3,
         C_D9_Y3,
         C_MNX_Y3,
         C_CM10_Y3,
         C_D10_Y3,
         C_HT_O_Y3,
         C_CM11_Y3,
         C_D11_Y3,
         C_HT_O1_Y3,
         C_CM12_Y3,
         C_D12_Y3,
         C_AHTN_NO_Y4,
         C_ACEI_Y4,
         C_CM1_Y4,
         C_D1_Y4,
         C_ARB_Y4,
         C_CM2_Y4,
         C_D2_Y4,
         C_DIU_Y4,
         C_CM3_Y4,
         C_D3_Y4,
         C_BB_Y4,
         C_CM4_Y4,
         C_D4_Y4,
         C_NIT_Y4,
         C_CM6_Y4,
         C_D6_Y4,
         C_NDCCB_Y4,
         C_CM7_Y4,
         C_D7_Y4,
         C_DCCB_Y4,
         C_CM8_Y4,
         C_D8_Y4,
         C_AB_Y4,
         C_CM9_Y4,
         C_D9_Y4,
         C_MNX_Y4,
         C_CM10_Y4,
         C_D10_Y4,
         C_HT_O_Y4,
         C_CM11_Y4,
         C_D11_Y4,
         C_HT_O1_Y4,
         C_CM12_Y4,
         C_D12_Y4,
         
         
         #DB10
         SUBJECT_NO,
         C_AHTN_NO_Y5,
         C_ACEI_Y5,
         C_CM1_Y5,
         C_D1_Y5,
         C_ARB_Y5,
         C_CM2_Y5,
         C_D2_Y5,
         C_DIU_Y5,
         C_CM3_Y5,
         C_D3_Y5,
         C_BB_Y5,
         C_CM4_Y5,
         C_D4_Y5,
         C_NIT_Y5,
         C_CM6_Y5,
         C_D6_Y5,
         C_NDCCB_Y5,
         C_CM7_Y5,
         C_D7_Y5,
         C_DCCB_Y5,
         C_CM8_Y5,
         C_D8_Y5,
         C_AB_Y5,
         C_CM9_Y5,
         C_D9_Y5,
         C_MNX_Y5,
         C_CM10_Y5,
         C_D10_Y5,
         C_HT_O_Y5,
         C_CM11_Y5,
         C_D11_Y5,
         C_HT_O1_Y5,
         C_CM12_Y5,
         C_D12_Y5,
         C_AHTN_NO_Y6,
         C_ACEI_Y6,
         C_CM1_Y6,
         C_D1_Y6,
         C_ARB_Y6,
         C_CM2_Y6,
         C_D2_Y6,
         C_DIU_Y6,
         C_CM3_Y6,
         C_D3_Y6,
         C_BB_Y6,
         C_CM4_Y6,
         C_D4_Y6,
         C_NIT_Y6,
         C_CM6_Y6,
         C_D6_Y6,
         C_NDCCB_Y6,
         C_CM7_Y6,
         C_D7_Y6,
         C_DCCB_Y6,
         C_CM8_Y6,
         C_D8_Y6,
         C_AB_Y6,
         C_CM9_Y6,
         C_D9_Y6,
         C_MNX_Y6,
         C_CM10_Y6,
         C_D10_Y6,
         C_HT_O_Y6,
         C_CM11_Y6,
         C_D11_Y6,
         C_HT_O1_Y6,
         C_CM12_Y6,
         C_D12_Y6,
         C_AHTN_NO_Y7,
         C_ACEI_Y7,
         C_CM1_Y7,
         C_D1_Y7,
         C_ARB_Y7,
         C_CM2_Y7,
         C_D2_Y7,
         C_DIU_Y7,
         C_CM3_Y7,
         C_D3_Y7,
         C_BB_Y7,
         C_CM4_Y7,
         C_D4_Y7,
         C_NIT_Y7,
         C_CM6_Y7,
         C_D6_Y7,
         C_NDCCB_Y7,
         C_CM7_Y7,
         C_D7_Y7,
         C_DCCB_Y7,
         C_CM8_Y7,
         C_D8_Y7,
         C_AB_Y7,
         C_CM9_Y7,
         C_D9_Y7,
         C_MNX_Y7,
         C_CM10_Y7,
         C_D10_Y7,
         C_HT_O_Y7,
         C_CM11_Y7,
         C_D11_Y7,
         C_HT_O1_Y7,
         C_CM12_Y7,
         C_D12_Y7,
         C_AHTN_NO_Y8,
         C_ACEI_Y8,
         C_CM1_Y8,
         C_D1_Y8,
         C_ARB_Y8,
         C_CM2_Y8,
         C_D2_Y8,
         C_DIU_Y8,
         C_CM3_Y8,
         C_D3_Y8,
         C_BB_Y8,
         C_CM4_Y8,
         C_D4_Y8,
         C_NIT_Y8,
         C_CM6_Y8,
         C_D6_Y8,
         C_NDCCB_Y8,
         C_CM7_Y8,
         C_D7_Y8,
         C_DCCB_Y8,
         C_CM8_Y8,
         C_D8_Y8,
         C_AB_Y8,
         C_CM9_Y8,
         C_D9_Y8,
         C_MNX_Y8,
         C_CM10_Y8,
         C_D10_Y8,
         C_HT_O_Y8,
         C_CM11_Y8,
         C_D11_Y8,
         C_HT_O1_Y8,
         C_CM12_Y8,
         C_D12_Y8,
         C_AHTN_NO_Y9,
         C_ACEI_Y9,
         C_CM1_Y9,
         C_D1_Y9,
         C_ARB_Y9,
         C_CM2_Y9,
         C_D2_Y9,
         C_DIU_Y9,
         C_CM3_Y9,
         C_D3_Y9,
         C_BB_Y9,
         C_CM4_Y9,
         C_D4_Y9,
         C_NIT_Y9,
         C_CM6_Y9,
         C_D6_Y9,
         C_NDCCB_Y9,
         C_CM7_Y9,
         C_D7_Y9,
         C_DCCB_Y9,
         C_CM8_Y9,
         C_D8_Y9,
         C_AB_Y9,
         C_CM9_Y9,
         C_D9_Y9,
         C_MNX_Y9,
         C_CM10_Y9,
         C_D10_Y9,
         C_HT_O_Y9,
         C_CM11_Y9,
         C_D11_Y9,
         C_HT_O1_Y9,
         C_CM12_Y9,
         C_D12_Y9,
         
         
         #DB11
         SUBJECT_NO,
         C_ACA_NONE_B0,
         C_ASA_B0,
         C_CM21_B0,
         C_D21_B0,
         C_WAR_B0,
         C_CM22_B0,
         C_D22_B0,
         C_TIC_B0,
         C_CM23_B0,
         C_D23_B0,
         C_CLOP_B0,
         C_CM24_B0,
         C_D24_B0,
         C_NOAC_B0,
         C_CM27_B0,
         C_D27_B0,
         C_COA_O_B0,
         C_CM25_B0,
         C_D25_B0,
         C_COA_O1_B0,
         C_CM26_B0,
         C_D26_B0,
         C_ACA_NONE_M6,
         C_ASA_M6,
         C_CM21_M6,
         C_D21_M6,
         C_WAR_M6,
         C_CM22_M6,
         C_D22_M6,
         C_TIC_M6,
         C_CM23_M6,
         C_D23_M6,
         C_CLOP_M6,
         C_CM24_M6,
         C_D24_M6,
         C_NOAC_M6,
         C_CM27_M6,
         C_D27_M6,
         C_COA_O_M6,
         C_CM25_M6,
         C_D25_M6,
         C_COA_O1_M6,
         C_CM26_M6,
         C_D26_M6,
         C_ACA_NONE_Y1,
         C_ASA_Y1,
         C_CM21_Y1,
         C_D21_Y1,
         C_WAR_Y1,
         C_CM22_Y1,
         C_D22_Y1,
         C_TIC_Y1,
         C_CM23_Y1,
         C_D23_Y1,
         C_CLOP_Y1,
         C_CM24_Y1,
         C_D24_Y1,
         C_NOAC_Y1,
         C_CM27_Y1,
         C_D27_Y1,
         C_COA_O_Y1,
         C_CM25_Y1,
         C_D25_Y1,
         C_COA_O1_Y1,
         C_CM26_Y1,
         C_D26_Y1,
         C_ACA_NONE_Y2,
         C_ASA_Y2,
         C_CM21_Y2,
         C_D21_Y2,
         C_WAR_Y2,
         C_CM22_Y2,
         C_D22_Y2,
         C_TIC_Y2,
         C_CM23_Y2,
         C_D23_Y2,
         C_CLOP_Y2,
         C_CM24_Y2,
         C_D24_Y2,
         C_NOAC_Y2,
         C_CM27_Y2,
         C_D27_Y2,
         C_COA_O_Y2,
         C_CM25_Y2,
         C_D25_Y2,
         C_COA_O1_Y2,
         C_CM26_Y2,
         C_D26_Y2,
         C_ACA_NONE_Y3,
         C_ASA_Y3,
         C_CM21_Y3,
         C_D21_Y3,
         C_WAR_Y3,
         C_CM22_Y3,
         C_D22_Y3,
         C_TIC_Y3,
         C_CM23_Y3,
         C_D23_Y3,
         C_CLOP_Y3,
         C_CM24_Y3,
         C_D24_Y3,
         C_NOAC_Y3,
         C_CM27_Y3,
         C_D27_Y3,
         C_COA_O_Y3,
         C_CM25_Y3,
         C_D25_Y3,
         C_COA_O1_Y3,
         C_CM26_Y3,
         C_D26_Y3,
         C_ACA_NONE_Y4,
         C_ASA_Y4,
         C_CM21_Y4,
         C_D21_Y4,
         C_WAR_Y4,
         C_CM22_Y4,
         C_D22_Y4,
         C_TIC_Y4,
         C_CM23_Y4,
         C_D23_Y4,
         C_CLOP_Y4,
         C_CM24_Y4,
         C_D24_Y4,
         C_NOAC_Y4,
         C_CM27_Y4,
         C_D27_Y4,
         C_COA_O_Y4,
         C_CM25_Y4,
         C_D25_Y4,
         C_COA_O1_Y4,
         C_CM26_Y4,
         C_D26_Y4,
         C_ACA_NONE_Y5,
         C_ASA_Y5,
         C_CM21_Y5,
         C_D21_Y5,
         C_WAR_Y5,
         C_CM22_Y5,
         C_D22_Y5,
         C_TIC_Y5,
         C_CM23_Y5,
         C_D23_Y5,
         C_CLOP_Y5,
         C_CM24_Y5,
         C_D24_Y5,
         C_NOAC_Y5,
         C_CM27_Y5,
         C_D27_Y5,
         C_COA_O_Y5,
         C_CM25_Y5,
         C_D25_Y5,
         C_COA_O1_Y5,
         C_CM26_Y5,
         C_D26_Y5,
         C_ACA_NONE_Y6,
         C_ASA_Y6,
         C_CM21_Y6,
         C_D21_Y6,
         C_WAR_Y6,
         C_CM22_Y6,
         C_D22_Y6,
         C_TIC_Y6,
         C_CM23_Y6,
         C_D23_Y6,
         C_CLOP_Y6,
         C_CM24_Y6,
         C_D24_Y6,
         C_NOAC_Y6,
         C_CM27_Y6,
         C_D27_Y6,
         C_COA_O_Y6,
         C_CM25_Y6,
         C_D25_Y6,
         C_COA_O1_Y6,
         C_CM26_Y6,
         C_D26_Y6,
         C_ACA_NONE_Y7,
         C_ASA_Y7,
         C_CM21_Y7,
         C_D21_Y7,
         C_WAR_Y7,
         C_CM22_Y7,
         C_D22_Y7,
         C_TIC_Y7,
         C_CM23_Y7,
         C_D23_Y7,
         C_CLOP_Y7,
         C_CM24_Y7,
         C_D24_Y7,
         C_NOAC_Y7,
         C_CM27_Y7,
         C_D27_Y7,
         C_COA_O_Y7,
         C_CM25_Y7,
         C_D25_Y7,
         C_COA_O1_Y7,
         C_CM26_Y7,
         C_D26_Y7,
         C_ACA_NONE_Y8,
         C_ASA_Y8,
         C_CM21_Y8,
         C_D21_Y8,
         C_WAR_Y8,
         C_CM22_Y8,
         C_D22_Y8,
         C_TIC_Y8,
         C_CM23_Y8,
         C_D23_Y8,
         C_CLOP_Y8,
         C_CM24_Y8,
         C_D24_Y8,
         C_NOAC_Y8,
         C_CM27_Y8,
         C_D27_Y8,
         C_COA_O_Y8,
         C_CM25_Y8,
         C_D25_Y8,
         C_COA_O1_Y8,
         C_CM26_Y8,
         C_D26_Y8,
         C_ACA_NONE_Y9,
         C_ASA_Y9,
         C_CM21_Y9,
         C_D21_Y9,
         C_WAR_Y9,
         C_CM22_Y9,
         C_D22_Y9,
         C_TIC_Y9,
         C_CM23_Y9,
         C_D23_Y9,
         C_CLOP_Y9,
         C_CM24_Y9,
         C_D24_Y9,
         C_NOAC_Y9,
         C_CM27_Y9,
         C_D27_Y9,
         C_COA_O_Y9,
         C_CM25_Y9,
         C_D25_Y9,
         C_COA_O1_Y9,
         C_CM26_Y9,
         C_D26_Y9,
         
         
         
         #DB12
         SUBJECT_NO,
         C_LLA_NO_B0,
         C_STAT_B0,
         C_CM31_B0,
         C_D31_B0,
         C_EZE_B0,
         C_CM32_B0,
         C_D32_B0,
         C_FIB_B0,
         C_CM33_B0,
         C_D33_B0,
         C_NIC_B0,
         C_CM34_B0,
         C_D34_B0,
         C_LL_O_B0,
         C_CM35_B0,
         C_D35_B0,
         C_LL_O1_B0,
         C_CM36_B0,
         C_D36_B0,
         C_LLA_NO_M6,
         C_STAT_M6,
         C_CM31_M6,
         C_D31_M6,
         C_EZE_M6,
         C_CM32_M6,
         C_D32_M6,
         C_FIB_M6,
         C_CM33_M6,
         C_D33_M6,
         C_NIC_M6,
         C_CM34_M6,
         C_D34_M6,
         C_LL_O_M6,
         C_CM35_M6,
         C_D35_M6,
         C_LL_O1_M6,
         C_CM36_M6,
         C_D36_M6,
         C_LLA_NO_Y1,
         C_STAT_Y1,
         C_CM31_Y1,
         C_D31_Y1,
         C_EZE_Y1,
         C_CM32_Y1,
         C_D32_Y1,
         C_FIB_Y1,
         C_CM33_Y1,
         C_D33_Y1,
         C_NIC_Y1,
         C_CM34_Y1,
         C_D34_Y1,
         C_LL_O_Y1,
         C_CM35_Y1,
         C_D35_Y1,
         C_LL_O1_Y1,
         C_CM36_Y1,
         C_D36_Y1,
         C_LLA_NO_Y2,
         C_STAT_Y2,
         C_CM31_Y2,
         C_D31_Y2,
         C_EZE_Y2,
         C_CM32_Y2,
         C_D32_Y2,
         C_FIB_Y2,
         C_CM33_Y2,
         C_D33_Y2,
         C_NIC_Y2,
         C_CM34_Y2,
         C_D34_Y2,
         C_LL_O_Y2,
         C_CM35_Y2,
         C_D35_Y2,
         C_LL_O1_Y2,
         C_CM36_Y2,
         C_D36_Y2,
         C_LLA_NO_Y3,
         C_STAT_Y3,
         C_CM31_Y3,
         C_D31_Y3,
         C_EZE_Y3,
         C_CM32_Y3,
         C_D32_Y3,
         C_FIB_Y3,
         C_CM33_Y3,
         C_D33_Y3,
         C_NIC_Y3,
         C_CM34_Y3,
         C_D34_Y3,
         C_LL_O_Y3,
         C_CM35_Y3,
         C_D35_Y3,
         C_LL_O1_Y3,
         C_CM36_Y3,
         C_D36_Y3,
         C_LLA_NO_Y4,
         C_STAT_Y4,
         C_CM31_Y4,
         C_D31_Y4,
         C_EZE_Y4,
         C_CM32_Y4,
         C_D32_Y4,
         C_FIB_Y4,
         C_CM33_Y4,
         C_D33_Y4,
         C_NIC_Y4,
         C_CM34_Y4,
         C_D34_Y4,
         C_LL_O_Y4,
         C_CM35_Y4,
         C_D35_Y4,
         C_LL_O1_Y4,
         C_CM36_Y4,
         C_D36_Y4,
         C_LLA_NO_Y5,
         C_STAT_Y5,
         C_CM31_Y5,
         C_D31_Y5,
         C_EZE_Y5,
         C_CM32_Y5,
         C_D32_Y5,
         C_FIB_Y5,
         C_CM33_Y5,
         C_D33_Y5,
         C_NIC_Y5,
         C_CM34_Y5,
         C_D34_Y5,
         C_LL_O_Y5,
         C_CM35_Y5,
         C_D35_Y5,
         C_LL_O1_Y5,
         C_CM36_Y5,
         C_D36_Y5,
         C_LLA_NO_Y6,
         C_STAT_Y6,
         C_CM31_Y6,
         C_D31_Y6,
         C_EZE_Y6,
         C_CM32_Y6,
         C_D32_Y6,
         C_FIB_Y6,
         C_CM33_Y6,
         C_D33_Y6,
         C_NIC_Y6,
         C_CM34_Y6,
         C_D34_Y6,
         C_LL_O_Y6,
         C_CM35_Y6,
         C_D35_Y6,
         C_LL_O1_Y6,
         C_CM36_Y6,
         C_D36_Y6,
         C_LLA_NO_Y7,
         C_STAT_Y7,
         C_CM31_Y7,
         C_D31_Y7,
         C_EZE_Y7,
         C_CM32_Y7,
         C_D32_Y7,
         C_FIB_Y7,
         C_CM33_Y7,
         C_D33_Y7,
         C_NIC_Y7,
         C_CM34_Y7,
         C_D34_Y7,
         C_LL_O_Y7,
         C_CM35_Y7,
         C_D35_Y7,
         C_LL_O1_Y7,
         C_CM36_Y7,
         C_D36_Y7,
         C_LLA_NO_Y8,
         C_STAT_Y8,
         C_CM31_Y8,
         C_D31_Y8,
         C_EZE_Y8,
         C_CM32_Y8,
         C_D32_Y8,
         C_FIB_Y8,
         C_CM33_Y8,
         C_D33_Y8,
         C_NIC_Y8,
         C_CM34_Y8,
         C_D34_Y8,
         C_LL_O_Y8,
         C_CM35_Y8,
         C_D35_Y8,
         C_LL_O1_Y8,
         C_CM36_Y8,
         C_D36_Y8,
         C_LLA_NO_Y9,
         C_STAT_Y9,
         C_CM31_Y9,
         C_D31_Y9,
         C_EZE_Y9,
         C_CM32_Y9,
         C_D32_Y9,
         C_FIB_Y9,
         C_CM33_Y9,
         C_D33_Y9,
         C_NIC_Y9,
         C_CM34_Y9,
         C_D34_Y9,
         C_LL_O_Y9,
         C_CM35_Y9,
         C_D35_Y9,
         C_LL_O1_Y9,
         C_CM36_Y9,
         C_D36_Y9,
         
         
         #DB13
         SUBJECT_NO,
         C_VIT_NO_B0,
         C_VTDR_B0,
         C_CM441_B0,
         C_D441_B0,
         C_AVD_B0,
         C_CM48_B0,
         C_D448_B0,
         C_VTDA_B0,
         C_CM442_B0,
         C_D442_B0,
         C_CPB_B0,
         C_CM443_B0,
         C_D443_B0,
         C_CCME_B0,
         C_CM446_B0,
         C_D446_B0,
         C_APB_B0,
         C_CM444_B0,
         C_D444_B0,
         C_PB_B0,
         C_CM445_B0,
         C_D445_B0,
         C_DC_O_B0,
         C_CM447_B0,
         C_D447_B0,
         C_DC_O1_B0,
         C_CM448_B0,
         C_D48_B0,
         C_IRONA_B0,
         C_ESA_B0,
         C_ESA_D_B0,
         C_ESA_U_B0,
         DRUG_IRONA_YN_B0,
         DRUG_ESA_YN_B0,
         C_VIT_NO_M6,
         C_VTDR_M6,
         C_CM441_M6,
         C_D441_M6,
         C_AVD_M6,
         C_CM48_M6,
         C_D448_M6,
         C_VTDA_M6,
         C_CM442_M6,
         C_D442_M6,
         C_CPB_M6,
         C_CM443_M6,
         C_D443_M6,
         C_CCME_M6,
         C_CM446_M6,
         C_D446_M6,
         C_APB_M6,
         C_CM444_M6,
         C_D444_M6,
         C_PB_M6,
         C_CM445_M6,
         C_D445_M6,
         C_DC_O_M6,
         C_CM447_M6,
         C_D447_M6,
         C_DC_O1_M6,
         C_CM448_M6,
         C_D48_M6,
         C_IRONA_M6,
         C_ESA_M6,
         C_ESA_D_M6,
         C_ESA_U_M6,
         DRUG_IRONA_YN_M6,
         DRUG_ESA_YN_M6,
         C_VIT_NO_Y1,
         C_VTDR_Y1,
         C_CM441_Y1,
         C_D441_Y1,
         C_AVD_Y1,
         C_CM48_Y1,
         C_D448_Y1,
         C_VTDA_Y1,
         C_CM442_Y1,
         C_D442_Y1,
         C_CPB_Y1,
         C_CM443_Y1,
         C_D443_Y1,
         C_CCME_Y1,
         C_CM446_Y1,
         C_D446_Y1,
         C_APB_Y1,
         C_CM444_Y1,
         C_D444_Y1,
         C_PB_Y1,
         C_CM445_Y1,
         C_D445_Y1,
         C_DC_O_Y1,
         C_CM447_Y1,
         C_D447_Y1,
         C_DC_O1_Y1,
         C_CM448_Y1,
         C_D48_Y1,
         C_IRONA_Y1,
         C_ESA_Y1,
         C_ESA_D_Y1,
         C_ESA_U_Y1,
         DRUG_IRONA_YN_Y1,
         DRUG_ESA_YN_Y1,
         C_VIT_NO_Y2,
         C_VTDR_Y2,
         C_CM441_Y2,
         C_D441_Y2,
         C_AVD_Y2,
         C_CM48_Y2,
         C_D448_Y2,
         C_VTDA_Y2,
         C_CM442_Y2,
         C_D442_Y2,
         C_CPB_Y2,
         C_CM443_Y2,
         C_D443_Y2,
         C_CCME_Y2,
         C_CM446_Y2,
         C_D446_Y2,
         C_APB_Y2,
         C_CM444_Y2,
         C_D444_Y2,
         C_PB_Y2,
         C_CM445_Y2,
         C_D445_Y2,
         C_DC_O_Y2,
         C_CM447_Y2,
         C_D447_Y2,
         C_DC_O1_Y2,
         C_CM448_Y2,
         C_D48_Y2,
         C_IRONA_Y2,
         C_ESA_Y2,
         C_ESA_D_Y2,
         C_ESA_U_Y2,
         DRUG_IRONA_YN_Y2,
         DRUG_ESA_YN_Y2,
         C_VIT_NO_Y3,
         C_VTDR_Y3,
         C_CM441_Y3,
         C_D441_Y3,
         C_AVD_Y3,
         C_CM48_Y3,
         C_D448_Y3,
         C_VTDA_Y3,
         C_CM442_Y3,
         C_D442_Y3,
         C_CPB_Y3,
         C_CM443_Y3,
         C_D443_Y3,
         C_CCME_Y3,
         C_CM446_Y3,
         C_D446_Y3,
         C_APB_Y3,
         C_CM444_Y3,
         C_D444_Y3,
         C_PB_Y3,
         C_CM445_Y3,
         C_D445_Y3,
         C_DC_O_Y3,
         C_CM447_Y3,
         C_D447_Y3,
         C_DC_O1_Y3,
         C_CM448_Y3,
         C_D48_Y3,
         C_IRONA_Y3,
         C_ESA_Y3,
         C_ESA_D_Y3,
         C_ESA_U_Y3,
         DRUG_IRONA_YN_Y3,
         DRUG_ESA_YN_Y3,
         C_VIT_NO_Y4,
         C_VTDR_Y4,
         C_CM441_Y4,
         C_D441_Y4,
         C_AVD_Y4,
         C_CM48_Y4,
         C_D448_Y4,
         C_VTDA_Y4,
         C_CM442_Y4,
         C_D442_Y4,
         C_CPB_Y4,
         C_CM443_Y4,
         C_D443_Y4,
         C_CCME_Y4,
         C_CM446_Y4,
         C_D446_Y4,
         C_APB_Y4,
         C_CM444_Y4,
         C_D444_Y4,
         C_PB_Y4,
         C_CM445_Y4,
         C_D445_Y4,
         C_DC_O_Y4,
         C_CM447_Y4,
         C_D447_Y4,
         C_DC_O1_Y4,
         C_CM448_Y4,
         C_D48_Y4,
         C_IRONA_Y4,
         C_ESA_Y4,
         C_ESA_D_Y4,
         C_ESA_U_Y4,
         DRUG_IRONA_YN_Y4,
         DRUG_ESA_YN_Y4,
         
         
         
         #DB14
         SUBJECT_NO,
         C_ULA_NO_B0,
         C_ALL_B0,
         C_ALL_N_B0,
         C_ALL_D_B0,
         C_FEBUX_B0,
         C_FEBUX_N_B0,
         C_FEBUX_D_B0,
         C_BENZ_B0,
         C_BENZ_N_B0,
         C_BENZ_D_B0,
         C_UAL_O1_B0,
         C_ULA_O_N_B0,
         C_ULA_O_D_B0,
         C_ULA_NO_M6,
         C_ALL_M6,
         C_ALL_N_M6,
         C_ALL_D_M6,
         C_FEBUX_M6,
         C_FEBUX_N_M6,
         C_FEBUX_D_M6,
         C_BENZ_M6,
         C_BENZ_N_M6,
         C_BENZ_D_M6,
         C_UAL_O1_M6,
         C_ULA_O_N_M6,
         C_ULA_O_D_M6,
         C_ULA_NO_Y1,
         C_ALL_Y1,
         C_ALL_N_Y1,
         C_ALL_D_Y1,
         C_FEBUX_Y1,
         C_FEBUX_N_Y1,
         C_FEBUX_D_Y1,
         C_BENZ_Y1,
         C_BENZ_N_Y1,
         C_BENZ_D_Y1,
         C_UAL_O1_Y1,
         C_ULA_O_N_Y1,
         C_ULA_O_D_Y1,
         C_ULA_NO_Y2,
         C_ALL_Y2,
         C_ALL_N_Y2,
         C_ALL_D_Y2,
         C_FEBUX_Y2,
         C_FEBUX_N_Y2,
         C_FEBUX_D_Y2,
         C_BENZ_Y2,
         C_BENZ_N_Y2,
         C_BENZ_D_Y2,
         C_UAL_O1_Y2,
         C_ULA_O_N_Y2,
         C_ULA_O_D_Y2,
         C_ULA_NO_Y3,
         C_ALL_Y3,
         C_ALL_N_Y3,
         C_ALL_D_Y3,
         C_FEBUX_Y3,
         C_FEBUX_N_Y3,
         C_FEBUX_D_Y3,
         C_BENZ_Y3,
         C_BENZ_N_Y3,
         C_BENZ_D_Y3,
         C_UAL_O1_Y3,
         C_ULA_O_N_Y3,
         C_ULA_O_D_Y3,
         C_ULA_NO_Y4,
         C_ALL_Y4,
         C_ALL_N_Y4,
         C_ALL_D_Y4,
         C_FEBUX_Y4,
         C_FEBUX_N_Y4,
         C_FEBUX_D_Y4,
         C_BENZ_Y4,
         C_BENZ_N_Y4,
         C_BENZ_D_Y4,
         C_UAL_O1_Y4,
         C_ULA_O_N_Y4,
         C_ULA_O_D_Y4,
         C_ULA_NO_Y5,
         C_ALL_Y5,
         C_ALL_N_Y5,
         C_ALL_D_Y5,
         C_FEBUX_Y5,
         C_FEBUX_N_Y5,
         C_FEBUX_D_Y5,
         C_BENZ_Y5,
         C_BENZ_N_Y5,
         C_BENZ_D_Y5,
         C_UAL_O1_Y5,
         C_ULA_O_N_Y5,
         C_ULA_O_D_Y5,
         C_ULA_NO_Y6,
         C_ALL_Y6,
         C_ALL_N_Y6,
         C_ALL_D_Y6,
         C_FEBUX_Y6,
         C_FEBUX_N_Y6,
         C_FEBUX_D_Y6,
         C_BENZ_Y6,
         C_BENZ_N_Y6,
         C_BENZ_D_Y6,
         C_UAL_O1_Y6,
         C_ULA_O_N_Y6,
         C_ULA_O_D_Y6,
         C_ULA_NO_Y7,
         C_ALL_Y7,
         C_ALL_N_Y7,
         C_ALL_D_Y7,
         C_FEBUX_Y7,
         C_FEBUX_N_Y7,
         C_FEBUX_D_Y7,
         C_BENZ_Y7,
         C_BENZ_N_Y7,
         C_BENZ_D_Y7,
         C_UAL_O1_Y7,
         C_ULA_O_N_Y7,
         C_ULA_O_D_Y7,
         C_ULA_NO_Y8,
         C_ALL_Y8,
         C_ALL_N_Y8,
         C_ALL_D_Y8,
         C_FEBUX_Y8,
         C_FEBUX_N_Y8,
         C_FEBUX_D_Y8,
         C_BENZ_Y8,
         C_BENZ_N_Y8,
         C_BENZ_D_Y8,
         C_UAL_O1_Y8,
         C_ULA_O_N_Y8,
         C_ULA_O_D_Y8,
         C_ULA_NO_Y9,
         C_ALL_Y9,
         C_ALL_N_Y9,
         C_ALL_D_Y9,
         C_FEBUX_Y9,
         C_FEBUX_N_Y9,
         C_FEBUX_D_Y9,
         C_BENZ_Y9,
         C_BENZ_N_Y9,
         C_BENZ_D_Y9,
         C_UAL_O1_Y9,
         C_ULA_O_N_Y9,
         C_ULA_O_D_Y9,
         
         
         
         #DB15
         SUBJECT_NO,
         C_DMD1,
         C_DMD2,
         C_DMD3,
         C_DMD4,
         C_DMD5,
         C_DMD6,
         C_DMD7,
         C_DMD8,
         C_DMD9,
         DM_DRUG,
         C_DMD1_Y1,
         C_DMD2_Y1,
         C_DMD3_Y1,
         C_DMD4_Y1,
         C_DMD5_Y1,
         C_DMD6_Y1,
         C_DMD7_Y1,
         C_DMD8_Y1,
         C_DMD9_Y1,
         C_DMD1_Y2,
         C_DMD2_Y2,
         C_DMD3_Y2,
         C_DMD4_Y2,
         C_DMD5_Y2,
         C_DMD6_Y2,
         C_DMD7_Y2,
         C_DMD8_Y2,
         C_DMD9_Y2,
         C_DMD1_Y3,
         C_DMD2_Y3,
         C_DMD3_Y3,
         C_DMD4_Y3,
         C_DMD5_Y3,
         C_DMD6_Y3,
         C_DMD7_Y3,
         C_DMD8_Y3,
         C_DMD9_Y3,
         C_DMD1_Y4,
         C_DMD2_Y4,
         C_DMD3_Y4,
         C_DMD4_Y4,
         C_DMD5_Y4,
         C_DMD6_Y4,
         C_DMD7_Y4,
         C_DMD8_Y4,
         C_DMD9_Y4,
         C_DMD1_Y5,
         C_DMD2_Y5,
         C_DMD3_Y5,
         C_DMD4_Y5,
         C_DMD5_Y5,
         C_DMD6_Y5,
         C_DMD7_Y5,
         C_DMD8_Y5,
         C_DMD9_Y5,
         C_DMD1_Y6,
         C_DMD2_Y6,
         C_DMD3_Y6,
         C_DMD4_Y6,
         C_DMD5_Y6,
         C_DMD6_Y6,
         C_DMD7_Y6,
         C_DMD8_Y6,
         C_DMD9_Y6,
         C_DMD1_Y7,
         C_DMD2_Y7,
         C_DMD3_Y7,
         C_DMD4_Y7,
         C_DMD5_Y7,
         C_DMD6_Y7,
         C_DMD7_Y7,
         C_DMD8_Y7,
         C_DMD9_Y7,
         C_DMD1_Y8,
         C_DMD2_Y8,
         C_DMD3_Y8,
         C_DMD4_Y8,
         C_DMD5_Y8,
         C_DMD6_Y8,
         C_DMD7_Y8,
         C_DMD8_Y8,
         C_DMD9_Y8,
         C_DMD1_Y9,
         C_DMD2_Y9,
         C_DMD3_Y9,
         C_DMD4_Y9,
         C_DMD5_Y9,
         C_DMD6_Y9,
         C_DMD7_Y9,
         C_DMD8_Y9,
         C_DMD9_Y9,
         
         
         
         #DB16
         SUBJECT_NO,
         RABP,
         LABP,
         RBBP,
         LBBP,
         RABI,
         LABI,
         MABI,
         HPWV,
         RPWV,
         LPWV,
         MPWV,
         RABP_Y4,
         LABP_Y4,
         RBBP_Y4,
         LBBP_Y4,
         RABI_Y4,
         LABI_Y4,
         MABI_Y4,
         HPWV_Y4,
         RPWV_Y4,
         LPWV_Y4,
         MPWV_Y4,
         L1T_B0,
         L1_Z_B0,
         L1_BMD_B0,
         TH_B0,
         TH_Z_B0,
         TH_BMD_B0,
         FN_B0,
         FN_Z_B0,
         FN_BMD_B0,
         L1T_Y4,
         L1_Z_Y4,
         L1_BMD_Y4,
         TH_Y4,
         TH_Z_Y4,
         TH_BMD_Y4,
         FN_Y4,
         FN_Z_Y4,
         FN_BMD_Y4,
         STENT1.X,
         STENT2.X,
         STENT3.X,
         STENT4.X,
         STENT5.X,
         C_HR_B0,
         C_LVH_B0,
         C_CMEG_B0,
         C_CCAS_B0,
         C_CCAS_B0_RE,
         CCAS_C_B0_RE,
         C_HR_Y1,
         C_HR_Y2,
         C_LVH_Y2,
         C_CMEG_Y2,
         C_HR_Y3,
         C_HR_Y4,
         C_LVH_Y4,
         C_CMEG_Y4,
         C_CCAS_Y4,
         C_CCAS_Y4_RE,
         CCAS_C_Y4_RE,
         C_HR_Y5,
         C_HR_Y6,
         C_LVH_Y6,
         C_CMEG_Y6,
         C_HR_Y7,
         C_HR_Y8,
         C_HR_Y9,
         C_LAD_B0,
         C_RWMA_B0,
         C_VC_B0,
         LVMI_B0,
         EF_B0,
         PWT_B0,
         SWT_B0,
         LVID_B0,
         LVESD_B0,
         C_LAD_Y4,
         C_RWMA_Y4,
         C_VC_Y4,
         LVMI_Y4,
         EF_Y4,
         PWT_Y4,
         SWT_Y4,
         LVID_Y4,
         LVESD_Y4,
         AACSCORE,
         AAC_C,
         AACSCORE_Y4,
         AAC_C_Y4,
         LVM_B0,
         LVMI_N_B0,
         LVMI_C_B0,
         RWT,
         RWT_C,
         LVG,
         LVM_Y4,
         LVMI_N_Y4,
         LVMI_C_Y4,
         DIFF_PWV,
         DIFF_CCAS_RE,
         DIFF_LVMI,
         DIFF_EF,
         
         
         
         #DB17
         SUBJECT_NO,
         C_FH_NO,
         C_S_NO,
         C_C_NO,
         C_FF1,
         C_FM1,
         C_FS1,
         C_FC1,
         C_FF1Y,
         C_FM1Y,
         C_FS1Y,
         C_FC1Y,
         C_FF2,
         C_FM2,
         C_FS2,
         C_FC2,
         C_FF2Y,
         C_FM2Y,
         C_FS2Y,
         C_FC2Y,
         C_FF3,
         C_FM3,
         C_FS3,
         C_FC3,
         C_FF3Y,
         C_FM3Y,
         C_FS3Y,
         C_FC3Y,
         C_FF4,
         C_FM4,
         C_FS4,
         C_FC4,
         C_FF4Y,
         C_FM4Y,
         C_FS4Y,
         C_FC4Y,
         C_FF5,
         C_FM5,
         C_FS5,
         C_FC5,
         C_FF5Y,
         C_FM5Y,
         C_FS5Y,
         C_FC5Y,
         C_FFF6,
         C_FFM6,
         C_FFS6,
         C_FFC6,
         C_FF6Y,
         C_FM6Y,
         C_FS6Y,
         C_FC6Y,
         C_FFF7,
         C_FFM7,
         C_FFS7,
         C_FFC7,
         C_FF7Y,
         C_FM7Y,
         C_FS7Y,
         C_FC7Y,
         C_FFF8,
         C_FFM8,
         C_FFS8,
         C_FFC8,
         C_FF8Y,
         C_FM8Y,
         C_FS8Y,
         C_FC8Y,
         C_FFF9,
         C_FFM9,
         C_FFS9,
         C_FFC9,
         C_FF9Y,
         C_FM9Y,
         C_FS9Y,
         C_FC9Y,
         C_FFF10,
         C_FFM10,
         C_FFS10,
         C_FFC10,
         C_FF10Y,
         C_FM10Y,
         C_FS10Y,
         C_FC10Y,
         C_FH0_1,
         C_FF11_1,
         C_FM11_1,
         C_FS11_1,
         C_FC11_1,
         C_FH0_2,
         C_FF11_2,
         C_FM11_2,
         C_FS11_2,
         C_FC11_2,
         C_FH0_3,
         C_FF11_3,
         C_FM11_3,
         C_FS11_3,
         C_FC11_3,
         C_FH0_4,
         C_FF11_4,
         C_FM11_4,
         C_FS11_4,
         C_FC11_4,
         FH4,
         FH10,
         
         
         
         #DB18
         SUBJECT_NO,
         C_PKD_Y,
         C_CCDX,
         C_FHDX,
         C_GENO,
         
         
         
         #DB19
         SUBJECT_NO,
         C_CMY,
         C_DM35,
         C_TX,
         C_DTX,
         C_INSUL,
         C_INSULY,
         C_DMRETI,
         C_IMAGE,
         C_EC1,
         C_EC2,
         C_EC3,
         C_EC4,
         C_EC5,
         C_EC6,
         C_EC7,
         C_EC8,
         C_EC12,
         C_EC13,
         C_GRP1,
         C_GRP2,
         C_GRP,
         C_GNI1,
         C_GNI2,
         C_GNDXD,
         C_GNDY,
         C_GNDM,
         C_GNDD,
         C_IGAN,
         C_MCD,
         C_MN,
         C_FSGS,
         C_MPGN,
         C_CRGN,
         C_LUPN,
         C_HBGN,
         C_HCGN,
         C_OBXGN,
         C_GNI3,
         C_GNE1,
         C_GNE2,
         C_GNE3,
         C_GNE4,
         C_GNE6,
         C_GNE7,
         C_GNE8,
         C_GNE9,
         C_GNE10,
         C_GNE11,
         N_IGAN,
         IGAN_YN,
         C_HTI1,
         C_HTI2_1,
         C_HTI3,
         C_HTI4,
         C_HTI5,
         C_HTE1,
         C_HTE2,
         C_HTE3,
         C_HTE4,
         C_HTE5,
         C_IGG_B0,
         C_IGA_B0,
         C_IGM_B0,
         C_C3_B0,
         C_C4_B0,
         C_P_ANCA_B0,
         C_C_ANCA_B0,
         C_ANCAP_B0,
         C_ANCAM_B0,
         C_FANA_B0,
         C_ADNA_B0,
         C_VDRL_B0,
         C_RF_B0,
         C_CRY_G_B0,
         C_SAG_B0,
         C_SAB_B0,
         C_EAG_B0,
         C_EAB_B0,
         C_HCV_B0,
         C_HIV_B0,
         C_IGG_Y1,
         C_IGA_Y1,
         C_IGM_Y1,
         C_C3_Y1,
         C_C4_Y1,
         C_P_ANCA_Y1,
         C_C_ANCA_Y1,
         C_ANCAP_Y1,
         C_ANCAM_Y1,
         C_FANA_Y1,
         C_ADNA_Y1,
         C_VDRL_Y1,
         C_RF_Y1,
         C_CRY_G_Y1,
         C_SAG_Y1,
         C_SAB_Y1,
         C_EAG_Y1,
         C_EAB_Y1,
         C_HCV_Y1,
         C_HIV_Y1,
         
         
         
         #DB20
         SUBJECT_NO,
         DEATH_EVENT,
         DEATH_YEAR,
         DEATH_CAUSE,
         CV_EVENT,
         CV_YEAR,
         CV_TYPE,
         CV_TYPE0,
         CVT0_YEAR,
         CV_TYPE1,
         CVT1_YEAR,
         CV_TYPE2,
         CVT2_YEAR,
         CV_TYPE3,
         CVT3_YEAR,
         CV_TYPE4,
         CVT4_YEAR,
         CV_TYPE5,
         CVT5_YEAR,
         CV_TYPE6,
         CVT6_YEAR,
         CV_TYPE7,
         CVT7_YEAR,
         CV_TYPE8,
         CVT8_YEAR,
         CV_TYPE9,
         CVT9_YEAR,
         CV_TYPE10,
         CVT10_YEAR,
         FCV_EVENT,
         FCV_YEAR,
         FCV_TYPE,
         FCV_TYPE1,
         FCVT1_YEAR,
         FCV_TYPE2,
         FCVT2_YEAR,
         FCV_TYPE3,
         FCVT3_YEAR,
         FCV_TYPE4,
         FCVT4_YEAR,
         FCV_TYPE5,
         FCVT5_YEAR,
         FCV_TYPE6,
         FCVT6_YEAR,
         FCV_TYPE7,
         FCVT7_YEAR,
         FCV_TYPE8,
         FCVT8_YEAR,
         FCV_TYPE9,
         FCVT9_YEAR,
         FCV_TYPE10,
         FCVT10_YEAR,
         FCV_TYPE11,
         FCVT11_YEAR,
         F_NCV_EVENT,
         F_NCV_YEAR,
         F_NCV_TYPE,
         F_NCV_TYPE0,
         F_NCVT0_YEAR,
         F_NCV_TYPE1,
         F_NCVT1_YEAR,
         F_NCV_TYPE2,
         F_NCVT2_YEAR,
         F_NCV_TYPE3,
         F_NCVT3_YEAR,
         F_NCV_TYPE4,
         F_NCVT4_YEAR,
         F_NCV_TYPE5,
         F_NCVT5_YEAR,
         F_NCV_TYPE6,
         F_NCVT6_YEAR,
         F_NCV_TYPE7,
         F_NCVT7_YEAR,
         F_NCV_TYPE8,
         F_NCVT8_YEAR,
         F_NCV_TYPE9,
         F_NCVT9_YEAR,
         F_NCV_TYPE10,
         F_NCVT10_YEAR,
         F_NCV_TYPE11,
         F_NCVT11_YEAR,
         RE_EVENT,
         RE_YEAR,
         G_EVENT,
         G_YEAR,
         K_EVENT,
         K_YEAR,
         MACE3_EVENT,
         MACE3_YEAR,
         MACE4_EVENT,
         MACE4_YEAR,
         MACE6_EVENT,
         MACE6_YEAR,
         TOTAL_EVENT,
         T_YEAR,
         MI_EVENT,
         MI_YEAR,
         ANG_EVENT,
         ANG_YEAR,
         HF_EVENT,
         HF_YEAR,
         STRK_EVENT,
         STRK_YEAR,
         HS_EVENT,
         HS_YEAR,
         ARR_EVENT,
         ARR_YEAR,
         FIN_DATE,
         
         
         #DB21
         SUBJECT_NO,
         LAB_DATE1,
         LAB_DATE2,
         SAM_NO,
         CCR,
         HT_INCH,
         IBW_N,
         ONEDAY_PROT,
         NEAP,
         FBS_C,
         WST_C,
         TG_C,
         HDL_C,
         MS1_C,
         MS2_C,
         MS3_C,
         MS4_C,
         MS5_C,
         MS_SUM,
         MS_YN,
         BIR_Y,
         BIR_M,
         BIR_D,
         DIAG_AGE,
         HYPER_UA,
         SAG,
         ASAG,
         EDPI,
         DPI,
         DSO,
         DSA,
         STAGE_CVD,
         P_Q,
         VIT_D_Q,
         CA_Q,
         CA_P,
         CA_P_Q,
         
         
         
         #DB22
         SUBJECT_NO,
         TRANS_STENT,
         ORG_STENT,
         STENT1.X,
         STENT2.X,
         STENT3.X,
         STENT4.X,
         STENT5.X,
         CABG1,
         CABG2,
         CABG3,
         CABG4,
         CABG5,
         SCREW,
         
         
         
         #DB23
         SUBJECT_NO,
        
         C_QOL,
         C_QSD,
         QOL_CKD1,
         QOL_CKD2,
         QOL_CKD3,
         QOL_CKD4,
         QOL_CKD5,
         QOL_CKD6,
         QOL_CKD7,
         QOL_CKD8,
         QOL_CKD9,
         QOL_CKD10,
         QOL_CKD11,
         SF_PF,
         SF_RP,
         SF_P,
         SF_GH,
         SF_EW,
         SF_RE,
         SF_SF,
         SF_EN,
         KDCS,
         PCS,
         MCS,
         QSD_COMM_BASE,
         REMOVE_YN_BASE,
         C_QOL_FU,
         C_QSD_FU,
         QOL_CKD1_FU,
         QOL_CKD2_FU,
         QOL_CKD3_FU,
         QOL_CKD4_FU,
         QOL_CKD5_FU,
         QOL_CKD6_FU,
         QOL_CKD7_FU,
         QOL_CKD8_FU,
         QOL_CKD9_FU,
         QOL_CKD10_FU,
         QOL_CKD11_FU,
         SF_PF_FU,
         SF_RP_FU,
         SF_P_FU,
         SF_GH_FU,
         SF_EW_FU,
         SF_RE_FU,
         SF_SF_FU,
         SF_EN_FU,
         KDCS_FU,
         PCS_FU,
         MCS_FU,
         QSD_COMM_FU,
         REMOVE_YN_FU,
         C_BIRTH,
         C_BIR_Y,
         C_BIR_M,
         C_BIR_D,
         C_MARI2,
         C_MARI3,
         C_INS,
         C_NEED,
         C_HOUSE,
         C_COST_Y,
         C_COST_M,
         C_COST,
         C_EDU1,
         C_WORK2,
         C_WORK2_1,
         C_WORK2_1C,
         C_WORK3,
         C_WORK4,
         C_WORK9_H,
         C_WORK_DT,
         C_WORK_DTC,
         C_QD1,
         C_QD2,
         C_ILLD,
         C_QD3,
         C_QD4,
         C_HTN1,
         C_HTN2,
         C_HTN_DX,
         C_HTN_ON,
         C_HTN_TX,
         C_HCL1,
         C_HCL2,
         C_HCL_DX,
         C_HCL_ON,
         C_HCL_TX,
         C_CVA11,
         C_CVA22,
         C_CVA_DX,
         C_CVA_ON,
         C_CVA_TX,
         C_MI1,
         C_MI2,
         C_MI_DX,
         C_MI_ON,
         C_MI_TX,
         C_AP1,
         C_AP2,
         C_AP_DX,
         C_AP_ON,
         C_AP_TX,
         C_HTN_D,
         C_HCL_D,
         C_CVA_N,
         C_DS1,
         C_DS11,
         C_DS1_DX,
         C_DS1_ON,
         C_DS1_TX,
         C_DS2,
         C_DS22,
         C_DS2_DX,
         C_DS2_ON,
         C_DS2_TX,
         C_DS3,
         C_DS33,
         C_DS3_DX,
         C_DS3_ON,
         C_DS3_TX,
         C_DS4,
         C_DS44,
         C_DS4_DX,
         C_DS4_ON,
         C_DS4_TX,
         C_DS5,
         C_DS55,
         C_DS5_DX,
         C_DS5_ON,
         C_DS5_TX,
         C_DS6,
         C_DS66,
         C_DS6_DX,
         C_DS6_ON,
         C_DS6_TX,
       
         C_CAN1,
         C_CA_O1,
        
         C_CAN2,
         C_CA_O2,
         C_CAN3,
         C_CA_O3,
         
 
         C_H_USE1,
         C_H_USE1_1,
         C_H_USE1_1C,
         C_ADM,
         C_ADM_NO,
         C_ADM_CODE,
      
         C_H_NAME,
         C_H_USE,
         C_DS,
         C_DS_CODE,
         C_H_NAME1,
         C_ADM_M,
         C_ADM_D,
         C_OPD,
         C_OPD_NO,
         C_OPD_CODE,
         C_OPD_CODEC)
         
         
         
         
         
head (data)


# Recode variables_baseline
# DB1
data$Age <- data$AGE_N
data$Sex <- ifelse(data$SEX == "1",1,0)


data$Smoking = ifelse(data$C_SMK_B0 == "1",0,1) #(1 = Never, 2 = current, 3=Former)
data$DM = ifelse(data$MH_DM == "1",1,0)
data$HTN = ifelse(data$MH_HTN == "1",1,0)
data$CAD <- ifelse(data$MH_CAD == "1",1,0)
data$CVD <- data$MH_C   #baseline의 질환이 CVD(CAD, PVD, CVD, CHF, ARR)인 경우

data$GN <- data$C_GNI2
data$GN[is.na(data$GN)] <- 0
data$GN = ifelse(data$GN == "1", 1, 0)


data$eGFR <- data$EPI_CR_B0
data$eGFR_CYS <- data$EPI_CYS_B0
data$eGFR_CYS_CR <- data$EPI_CRCYS_B0



data$Ht <- data$BMI1_HT_B0
data$Wt <- data$BMI1_WT_B0

data$WST <- data$WST_B0
data$HIP <- data$HIP_B0
data$WHR <- data$WHR_B0
data$BMI <- data$BMI1_B0


data$SBP <- data$SBP_B0
data$DBP <- data$DBP_B0
data$PP <- data$PP_B0
data$MBP <- data$MBP_B0
data$LVMI <- data$LVMI_B0
data$EF <- data$EF_B0


data$FN <- data$FN_B0
data$NEAP <- data$NEAP


data$CCAS <- data$C_CCAS_B0
data$CCAS_Y4 <- data$C_CCAS_Y4


## DB6 : 24hr urine lab & Spot urine lab ; Spot urine 은 local urine lab 이면서 UPCR_B0/UPCR_M6/UPCR_Y1만 있음 
## DB6의 Spot urine lab은 Urine pH, WBC, RBC가 Main (UPCR은 B0, M6, Y1만 있음)

data$UPCR_Local <- data$UPCR_B0
data$UACR_Local <- data$UACR_B0





# Staging of 24hr urine protein excretion_baseline

data$UPE_24 <- data$C_UPROT1_B0
data$UPE24_G = ifelse(data$UPE_24 <300,0, ifelse(data$UPE_24 <1000,1,2))


data$UNA_24 <- data$C_UNA_B0
data$UK_24 <- data$C_UK_B0
data$UCL_24 <- data$C_UCL_B0
data$UCA_24 <- data$C_UAC1_B0
data$UPHO_24 <- data$C_UPHO1_B0
data$UUN_24 <- data$C_UUN_B0
data$UUA_24 <- data$C_UUA_B0
data$UV_24 <- data$C_UV_B0



###  Spot Urine : Central lab : DB8 

#  spot urine Na, K
data$UNA <- data$VAL_NA_URINE
data$UK <- data$VAL_K_URINE
data$UCR <- data$VAL_CR_URINE

data$UNA_CR <- data$UNA *10 / data$UCR # mmol/mg
data$UK_CR <- data$UK *10 / data$UCR    # mmol/mg


# Spot urine protein/creatinine ratio 

data$UPCR <- (data$VAL_PROT_URINE)/(data$VAL_CR_URINE)
data$UACR <- (data$VAL_ALB_URINE)/(data$VAL_CR_URINE)




data$ACEI <- ifelse(data$C_ACEI_B0 == "1",1,0)
data$ARB <- ifelse(data$C_ARB_B0 == "1",1,0)
data$RAS = ifelse(data$DRUG_ANTHTN_YN_B0 == "1", 1,0)

data$DIU <- ifelse(data$C_DIU_B0 =="1", 1, 0)

data$NDCCB <- ifelse(data$C_NDCCB_B0 == "1",1,0)
data$DCCB <- ifelse(data$C_DCCB_B0 == "1",1,0)
data$CCB = ifelse(data$C_NDCCB_B0 == "1", 1, ifelse(data$C_DCCB_B0 == "1", 1, 0))

data$BB = ifelse(data$C_BB_B0 == "1", 1, ifelse(data$C_BB_B0 == "1", 1, 0))
data$Statin = ifelse(data$C_STAT_B0 == "1", 1,0)

data$Aspirin <- ifelse(data$C_ASA_B0 == "1", 1,0)
data$C_D21_B0[is.na(data$C_D21_B0)] <- 0
data$Aspirin_dose <- ifelse(data$C_D21_B0 == 0, 0, data$C_D21_B0)

data$Hb <- data$HG_B0

data$Alb <- data$C_ALB_B0
data$Chole <- data$C_TC_B0
data$TG <- data$C_TG_B0
data$LDL <- data$C_LDL_B0
data$HDL <- data$C_HDL_B0

data$UA <- data$C_UA_B0
data$IRON <- data$IRON_B0
data$TIBC <- data$TIBC_B0
data$TF_S <- data$TF_S_B0
data$FERR <- data$C_FERR_B0



data$hsCRP <- data$CRP_B0
data$Ca <- data$C_CA_B0 #uncorrected calcium
data$P <- data$C_P_B0
data$ALP <- data$C_AP_B0


data$TB <- data$C_TB_B0
data$FBS <- data$C_FBS_B0
data$HbA1c <- data$C_HBA1C_B0


data$VD25 <- data$C_25VD_B0
data$VD125 <- data$C_125VD_B0
data$PTH <- data$C_PTH_B0
data$FGF23 <- data$FGF23 #RU/ml
data$Klotho <- data$KLO_SERUM
data$FEP <- data$FEP
data$DPI <- data$DPI

data$OPG <- data$OP_SERUM
data$Hepcidin <- data$HP_SERUM
data$ADN <- data$AD_SERUM
data$AGT <- data$AN_UR
data$AGTCR <- data$ANCR_UR


data$CCI <- data$CCI_S2


data$EPI_stage <- ifelse(data$STAGE_CR_B0 <= 1, 1, 
                         ifelse(data$STAGE_CR_B0 <= 2, 2,
                                ifelse(data$STAGE_CR_B0 <=4, 3,
                                       ifelse(data$STAGE_CR_B0 <=5, 4,
                                              ifelse(data$STAGE_CR_B0 <=6, 5)))))


data$Na <- data$C_NA_B0
data$K <- data$C_K_B0
data$CL <- data$C_CL_B0

data$TCO2 <- data$C_TCO2_B0



#Death: 1(yes), 0(no),  NA(drop out)
data$Event_Death <- ifelse (data$DEATH_EVENT == 1, 1, 0)
data$DEATH_TIME <- as.numeric(data$DEATH_YEAR)
data$Month_Death <- with (data, DEATH_TIME*12)


#Nonfatal CV_Event: 1(yes), 0(no), NA(drop out)
data$Event_CVE <- ifelse (data$CV_EVENT == 1, 1, 0)
data$CV_TIME <- as.numeric(data$CV_YEAR)
data$Month_CVE <- ifelse(data$CV_EVENT == 1, data$CV_TIME*12, data$DEATH_TIME*12)


#3-point MACE Event: 1(yes), 0(no), NA(drop out)
data$Event_MACE3 <- ifelse (data$MACE3_EVENT == 1, 1, 0)
data$MACE3_TIME <- as.numeric(data$MACE3_YEAR)
data$Month_MACE3 <- ifelse(data$MACE3_EVENT == 1, data$MACE3_TIME*12, data$DEATH_TIME*12)

#4-point MACE Event: 1(yes), 0(no), NA(drop out)
data$Event_MACE4 <- ifelse (data$MACE4_EVENT == 1, 1, 0)
data$MACE4_TIME <- as.numeric(data$MACE4_YEAR)
data$Month_MACE4 <- ifelse(data$MACE4_EVENT == 1, data$MACE4_TIME*12, data$DEATH_TIME*12)

#6-point MACE Event: 1(yes), 0(no), NA(drop out)
data$Event_MACE6 <- ifelse (data$MACE6_EVENT == 1, 1, 0)
data$MACE6_TIME <- as.numeric(data$MACE6_YEAR)
data$Month_MACE6 <- ifelse(data$MACE6_EVENT == 1, data$MACE6_TIME*12, data$DEATH_TIME*12)



#Renal Event: 1(yes), 0(no), NA(drop out) 
data$Event_RE <- ifelse(data$RE_EVENT == 1, 1, 0)
data$RE_TIME <- as.numeric(data$RE_YEAR)
data$Month_RE <- ifelse(data$RE_EVENT == 1, data$RE_TIME*12, data$DEATH_TIME*12)


data$Event_G <- ifelse(data$G_EVENT == 1, 1, 0) #eGFR halving or Cr doubling (G_EVENT)
data$G_TIME <- as.numeric(data$G_YEAR)
data$Month_G <- ifelse(data$G_EVENT == 1, data$G_TIME*12, data$DEATH_TIME*12)

data$Event_K <- ifelse(data$K_EVENT == 1, 1, 0) #ESKD: Dialysis or transplantation (K_EVENT)
data$K_TIME <- as.numeric(data$K_YEAR)
data$Month_K <- ifelse(data$K_EVENT == 1, data$K_TIME*12, data$DEATH_TIME*12)


#Composite: Total composite Event(Death, CV, Renal events)
data$Event_Composite <- ifelse(data$TOTAL_EVENT == 1, 1, 0)
data$T_TIME <- as.numeric(data$T_YEAR)
data$Month_Composite <- ifelse(data$TOTAL_EVENT == 1, data$T_TIME*12, data$DEATH_TIME*12)



###################################################################################################
#Longitudinal data - addition (time varying variables): 1yr(spot urine), 3yr(2hr urine), 7yr(24hr urine)
#24hr urine : 0/3/7yr,   
#Random urine (UPCR) : 0/6M(missing 2176)/1/2(missing 2181)/3/5(missing 2225)/7yr,   
# CCAS/PWV : 0/4yr


# M6

data$eGFR_M6 <- data$EPI_CR_M
data$eGFR_CYS_M6 <- data$EPI_CYS_M6
data$eGFR_CYS_CR_M6 <- data$EPI_CRCYS_M6


data$Ht_M6 <- data$BMI1_HT_M6
data$Wt_M6 <- data$BMI1_WT_M6
data$BMI_M6 <- data$BMI1_M6

data$WST_M6 <- data$WST_M6
data$HIP_M6 <- data$HIP_M6
data$WHR_M6 <- data$WHR_M6


data$SBP_M6 <- data$SBP_M6
data$DBP_M6 <- data$DBP_M6
data$PP_M6 <- data$PP_M6
data$MBP_M6 <- data$MBP_M6


data$UPCR_Local_M6 <- data$UPCR_M6
data$UACR_Local_M6 <- data$UACR_M6


data$UNA_M6 <- data$VAL_NA_URINE_M6
data$UK_M6 <- data$VAL_K_URINE_M6
data$UCR_M6 <- data$VAL_CR_URINE_M6

data$UNA_CR_M6 <- data$UNA_M6 *10 / data$UCR_M6 # mmol/mg
data$UK_CR_M6 <- data$UK_M6 *10 / data$UCR_M6    # mmol/mg

data$UPCR_M6 <- (data$VAL_PROT_URINE_M6)/(data$VAL_CR_URINE_M6)
data$UACR_M6 <- (data$VAL_ALB_URINE_M6)/(data$VAL_CR_URINE_M6)



data$ACEI_M6 <- ifelse(data$C_ACEI_M6 == "1",1,0)
data$ARB_M6 <- ifelse(data$C_ARB_M6 == "1",1,0)

data$DIU_M6 <- ifelse(data$C_DIU_M6 =="1", 1, 0)

data$NDCCB_M6 <- ifelse(data$C_NDCCB_M6 == "1",1,0)
data$DCCB_M6 <- ifelse(data$C_DCCB_M6 == "1",1,0)
data$CCB_M6 = ifelse(data$C_NDCCB_M6 == "1", 1, ifelse(data$C_DCCB_M6 == "1", 1, 0))

data$BB_M6 = ifelse(data$C_BB_M6 == "1", 1, ifelse(data$C_BB_M6 == "1", 1, 0))
data$Statin_M6 = ifelse(data$C_STAT_M6 == "1", 1,0)

data$Aspirin_M6 <- ifelse(data$C_ASA_M6 == "1", 1,0)
data$C_D21_M6[is.na(data$C_D21_M6)] <- 0
data$Aspirin_dose_M6 <- ifelse(data$C_D21_M6 == 0, 0, data$C_D21_M6)


data$Hb_M6 <- data$HG_M6

data$Alb_M6 <- data$C_ALB_M6

data$UA_M6 <- data$C_UA_M6
data$IRON_M6 <- data$IRON_M6
data$TIBC_M6 <- data$TIBC_M6
data$TF_S_M6 <- data$TF_S_M6


data$Ca_M6 <- data$C_CA_M6 #uncorrected calcium
data$P_M6 <- data$C_P_M6
data$ALP_M6 <- data$C_AP_M6

data$TB_M6 <- data$C_TB_M6
data$FBS_M6 <- data$C_FBS_M6
data$HbA1c_M6 <- data$C_HBA1C_M6


data$Na_M6 <- data$C_NA_M6
data$K_M6 <- data$C_K_M6
data$CL_M6 <- data$C_CL_M6

data$TCO2_M6 <- data$C_TCO2_M6



#1yr

data$eGFR_Y1 <- data$EPI_CR_Y1
data$eGFR_CYS_Y1 <- data$EPI_CYS_Y1
data$eGFR_CYS_CR_Y1 <- data$EPI_CRCYS_Y1


data$Ht_Y1 <- data$BMI1_HT_Y1
data$Wt_Y1 <- data$BMI1_WT_Y1
data$BMI_Y1 <- data$BMI1_Y1

data$WST_Y1 <- data$WST_Y1
data$HIP_Y1 <- data$HIP_Y1
data$WHR_Y1 <- data$WHR_Y1


data$SBP_Y1 <- data$SBP_Y1
data$DBP_Y1 <- data$DBP_Y1
data$PP_Y1 <- data$PP_Y1
data$MBP_Y1 <- data$MBP_Y1


data$UPCR_Local_Y1 <- data$UPCR_Y1
data$UACR_Local_Y1 <- data$UACR_Y1


data$UNA_Y1 <- data$VAL_NA_URINE_Y1
data$UK_Y1 <- data$VAL_K_URINE_Y1
data$UCR_Y1 <- data$VAL_CR_URINE_Y1

data$UNA_CR_Y1 <- data$UNA_Y1 *10 / data$UCR_Y1 # mmol/mg
data$UK_CR_Y1 <- data$UK_Y1 *10 / data$UCR_Y1    # mmol/mg

data$UPCR_Y1 <- (data$VAL_PROT_URINE_Y1)/(data$VAL_CR_URINE_Y1)
data$UACR_Y1 <- (data$VAL_ALB_URINE_Y1)/(data$VAL_CR_URINE_Y1)



data$ACEI_Y1 <- ifelse(data$C_ACEI_Y1 == "1",1,0)
data$ARB_Y1 <- ifelse(data$C_ARB_Y1 == "1",1,0)

data$DIU_Y1 <- ifelse(data$C_DIU_Y1 =="1", 1, 0)

data$NDCCB_Y1 <- ifelse(data$C_NDCCB_Y1 == "1",1,0)
data$DCCB_Y1 <- ifelse(data$C_DCCB_Y1 == "1",1,0)
data$CCB_Y1 = ifelse(data$C_NDCCB_Y1 == "1", 1, ifelse(data$C_DCCB_Y1 == "1", 1, 0))

data$BB_Y1 = ifelse(data$C_BB_Y1 == "1", 1, ifelse(data$C_BB_Y1 == "1", 1, 0))
data$Statin_Y1 = ifelse(data$C_STAT_Y1 == "1", 1,0)

data$Aspirin_Y1 <- ifelse(data$C_ASA_Y1 == "1", 1,0)
data$C_D21_Y1[is.na(data$C_D21_Y1)] <- 0
data$Aspirin_dose_Y1 <- ifelse(data$C_D21_Y1 == 0, 0, data$C_D21_Y1)


data$Hb_Y1 <- data$HG_Y1

data$Alb_Y1 <- data$C_ALB_Y1
data$Chole_Y1 <- data$C_TC_Y1
data$TG_Y1 <- data$C_TG_Y1
data$LDL_Y1 <- data$C_LDL_Y1
data$HDL_Y1 <- data$C_HDL_Y1

data$UA_Y1 <- data$C_UA_Y1
data$IRON_Y1 <- data$IRON_Y1
data$TIBC_Y1 <- data$TIBC_Y1
data$TF_S_Y1 <- data$TF_S_Y1
data$FERR_Y1 <- data$C_FERR_Y1

data$hsCRP_Y1 <- data$CRP_Y1
data$Ca_Y1 <- data$C_CA_Y1 #uncorrected calcium
data$P_Y1 <- data$C_P_Y1
data$ALP_Y1 <- data$C_AP_Y1

data$TB_Y1 <- data$C_TB_Y1
data$FBS_Y1 <- data$C_FBS_Y1
data$HbA1c_Y1 <- data$C_HBA1C_Y1


data$VD25_Y1 <- data$C_25VD_Y1
data$VD125_Y1 <- data$C_125VD_Y1
data$PTH_Y1 <- data$C_PTH_Y1


data$Na_Y1 <- data$C_NA_Y1
data$K_Y1 <- data$C_K_Y1
data$CL_Y1 <- data$C_CL_Y1

data$TCO2_Y1 <- data$C_TCO2_Y1




#2yr

data$eGFR_Y2 <- data$EPI_CR_Y2
data$eGFR_CYS_Y2 <- data$EPI_CYS_Y2
data$eGFR_CYS_CR_Y2 <- data$EPI_CRCYS_Y2


data$Ht_Y2 <- data$BMI1_HT_Y2
data$Wt_Y2 <- data$BMI1_WT_Y2
data$BMI_Y2 <- data$BMI1_Y2

data$WST_Y2 <- data$WST_Y2
data$HIP_Y2 <- data$HIP_Y2
data$WHR_Y2 <- data$WHR_Y2


data$SBP_Y2 <- data$SBP_Y2
data$DBP_Y2 <- data$DBP_Y2
data$PP_Y2 <- data$PP_Y2
data$MBP_Y2 <- data$MBP_Y2



data$UNA_Y2 <- data$VAL_NA_URINE_Y2
data$UK_Y2 <- data$VAL_K_URINE_Y2
data$UCR_Y2 <- data$VAL_CR_URINE_Y2

data$UNA_CR_Y2 <- data$UNA_Y2 *10 / data$UCR_Y2 # mmol/mg
data$UK_CR_Y2 <- data$UK_Y2 *10 / data$UCR_Y2    # mmol/mg

data$UPCR_Y2 <- (data$VAL_PROT_URINE_Y2)/(data$VAL_CR_URINE_Y2)
data$UACR_Y2 <- (data$VAL_ALB_URINE_Y2)/(data$VAL_CR_URINE_Y2)



data$ACEI_Y2 <- ifelse(data$C_ACEI_Y2 == "1",1,0)
data$ARB_Y2 <- ifelse(data$C_ARB_Y2 == "1",1,0)

data$DIU_Y2 <- ifelse(data$C_DIU_Y2 =="1", 1, 0)

data$NDCCB_Y2 <- ifelse(data$C_NDCCB_Y2 == "1",1,0)
data$DCCB_Y2 <- ifelse(data$C_DCCB_Y2 == "1",1,0)
data$CCB_Y2 = ifelse(data$C_NDCCB_Y2 == "1", 1, ifelse(data$C_DCCB_Y2 == "1", 1, 0))

data$BB_Y2 = ifelse(data$C_BB_Y2 == "1", 1, ifelse(data$C_BB_Y2 == "1", 1, 0))
data$Statin_Y2 = ifelse(data$C_STAT_Y2 == "1", 1,0)

data$Aspirin_Y2 <- ifelse(data$C_ASA_Y2 == "1", 1,0)
data$C_D21_Y2[is.na(data$C_D21_Y2)] <- 0
data$Aspirin_dose_Y2 <- ifelse(data$C_D21_Y2 == 0, 0, data$C_D21_Y2)


data$Hb_Y2 <- data$HG_Y2

data$Alb_Y2 <- data$C_ALB_Y2

data$UA_Y2 <- data$C_UA_Y2


data$Ca_Y2 <- data$C_CA_Y2 #uncorrected calcium
data$P_Y2 <- data$C_P_Y2
data$ALP_Y2 <- data$C_AP_Y2

data$TB_Y2 <- data$C_TB_Y2
data$FBS_Y2 <- data$C_FBS_Y2
data$HbA1c_Y2 <- data$C_HBA1C_Y2


data$Na_Y2 <- data$C_NA_Y2
data$K_Y2 <- data$C_K_Y2
data$CL_Y2 <- data$C_CL_Y2

data$TCO2_Y2 <- data$C_TCO2_Y2





#3yr

data$eGFR_Y3 <- data$EPI_CR_Y3
data$eGFR_CYS_Y3 <- data$EPI_CYS_Y3
data$eGFR_CYS_CR_Y3 <- data$EPI_CRCYS_Y3


data$Ht_Y3 <- data$BMI1_HT_Y3
data$Wt_Y3 <- data$BMI1_WT_Y3
data$BMI_Y3 <- data$BMI1_Y3

data$WST_Y3 <- data$WST_Y3
data$HIP_Y3 <- data$HIP_Y3
data$WHR_Y3 <- data$WHR_Y3


data$SBP_Y3 <- data$SBP_Y3
data$DBP_Y3 <- data$DBP_Y3
data$PP_Y3 <- data$PP_Y3
data$MBP_Y3 <- data$MBP_Y3


data$UPE_24_Y3 <- data$C_UPROT1_Y3
data$UPE24_G_Y3 = ifelse(data$UPE_24_Y3 <300,0, ifelse(data$UPE_24_Y3 <1000,1,2))


data$UNA_24_Y3 <- data$C_UNA_Y3
data$UK_24_Y3 <- data$C_UK_Y3
data$UCL_24_Y3 <- data$C_UCL_Y3
data$UCA_24_Y3 <- data$C_UAC1_Y3
data$UPHO_24_Y3 <- data$C_UPHO1_Y3
data$UUN_24_Y3 <- data$C_UUN_Y3
data$UUA_24_Y3 <- data$C_UUA_Y3
data$UV_24_Y3 <- data$C_UV_Y3


data$UNA_Y3 <- data$VAL_NA_URINE_Y3
data$UK_Y3 <- data$VAL_K_URINE_Y3
data$UCR_Y3 <- data$VAL_CR_URINE_Y3

data$UNA_CR_Y3 <- data$UNA_Y3 *10 / data$UCR_Y3 # mmol/mg
data$UK_CR_Y3 <- data$UK_Y3 *10 / data$UCR_Y3    # mmol/mg

data$UPCR_Y3 <- (data$VAL_PROT_URINE_Y3)/(data$VAL_CR_URINE_Y3)
data$UACR_Y3 <- (data$VAL_ALB_URINE_Y3)/(data$VAL_CR_URINE_Y3)



data$ACEI_Y3 <- ifelse(data$C_ACEI_Y3 == "1",1,0)
data$ARB_Y3 <- ifelse(data$C_ARB_Y3 == "1",1,0)

data$DIU_Y3 <- ifelse(data$C_DIU_Y3 =="1", 1, 0)

data$NDCCB_Y3 <- ifelse(data$C_NDCCB_Y3 == "1",1,0)
data$DCCB_Y3 <- ifelse(data$C_DCCB_Y3 == "1",1,0)
data$CCB_Y3 = ifelse(data$C_NDCCB_Y3 == "1", 1, ifelse(data$C_DCCB_Y3 == "1", 1, 0))

data$BB_Y3 = ifelse(data$C_BB_Y3 == "1", 1, ifelse(data$C_BB_Y3 == "1", 1, 0))
data$Statin_Y3 = ifelse(data$C_STAT_Y3 == "1", 1,0)

data$Aspirin_Y3 <- ifelse(data$C_ASA_Y3 == "1", 1,0)
data$C_D21_Y3[is.na(data$C_D21_Y3)] <- 0
data$Aspirin_dose_Y3 <- ifelse(data$C_D21_Y3 == 0, 0, data$C_D21_Y3)


data$Hb_Y3 <- data$HG_Y3

data$Alb_Y3 <- data$C_ALB_Y3
data$Chole_Y3 <- data$C_TC_Y3
data$TG_Y3 <- data$C_TG_Y3
data$LDL_Y3 <- data$C_LDL_Y3
data$HDL_Y3 <- data$C_HDL_Y3

data$UA_Y3 <- data$C_UA_Y3
data$IRON_Y3 <- data$IRON_Y3
data$TIBC_Y3 <- data$TIBC_Y3
data$TF_S_Y3 <- data$TF_S_Y3
data$FERR_Y3 <- data$C_FERR_Y3

data$hsCRP_Y3 <- data$CRP_Y3
data$Ca_Y3 <- data$C_CA_Y3 #uncorrected calcium
data$P_Y3 <- data$C_P_Y3
data$ALP_Y3 <- data$C_AP_Y3

data$TB_Y3 <- data$C_TB_Y3
data$FBS_Y3 <- data$C_FBS_Y3
data$HbA1c_Y3 <- data$C_HBA1C_Y3


data$VD25_Y3 <- data$C_25VD_Y3
data$VD125_Y3 <- data$C_125VD_Y3
data$PTH_Y3 <- data$C_PTH_Y3


data$Na_Y3 <- data$C_NA_Y3
data$K_Y3 <- data$C_K_Y3
data$CL_Y3 <- data$C_CL_Y3

data$TCO2_Y3 <- data$C_TCO2_Y3




#4yr

data$eGFR_Y4 <- data$EPI_CR_Y4
data$eGFR_CYS_Y4 <- data$EPI_CYS_Y4
data$eGFR_CYS_CR_Y4 <- data$EPI_CRCYS_Y4


data$Ht_Y4 <- data$BMI1_HT_Y4
data$Wt_Y4 <- data$BMI1_WT_Y4
data$BMI_Y4 <- data$BMI1_Y4

data$WST_Y4 <- data$WST_Y4
data$HIP_Y4 <- data$HIP_Y4
data$WHR_Y4 <- data$WHR_Y4


data$SBP_Y4 <- data$SBP_Y4
data$DBP_Y4 <- data$DBP_Y4
data$PP_Y4 <- data$PP_Y4
data$MBP_Y4 <- data$MBP_Y4


data$ACEI_Y4 <- ifelse(data$C_ACEI_Y4 == "1",1,0)
data$ARB_Y4 <- ifelse(data$C_ARB_Y4 == "1",1,0)

data$DIU_Y4 <- ifelse(data$C_DIU_Y4 =="1", 1, 0)

data$NDCCB_Y4 <- ifelse(data$C_NDCCB_Y4 == "1",1,0)
data$DCCB_Y4 <- ifelse(data$C_DCCB_Y4 == "1",1,0)
data$CCB_Y4 = ifelse(data$C_NDCCB_Y4 == "1", 1, ifelse(data$C_DCCB_Y4 == "1", 1, 0))

data$BB_Y4 = ifelse(data$C_BB_Y4 == "1", 1, ifelse(data$C_BB_Y4 == "1", 1, 0))
data$Statin_Y4 = ifelse(data$C_STAT_Y4 == "1", 1,0)

data$Aspirin_Y4 <- ifelse(data$C_ASA_Y4 == "1", 1,0)
data$C_D21_Y4[is.na(data$C_D21_Y4)] <- 0
data$Aspirin_dose_Y4 <- ifelse(data$C_D21_Y4 == 0, 0, data$C_D21_Y4)


data$Hb_Y4 <- data$HG_Y4

data$Alb_Y4 <- data$C_ALB_Y4

data$UA_Y4 <- data$C_UA_Y4

data$Ca_Y4 <- data$C_CA_Y4 #uncorrected calcium
data$P_Y4 <- data$C_P_Y4
data$ALP_Y4 <- data$C_AP_Y4

data$TB_Y4 <- data$C_TB_Y4
data$FBS_Y4 <- data$C_FBS_Y4
data$HbA1c_Y4 <- data$C_HBA1C_Y4


data$Na_Y4 <- data$C_NA_Y4
data$K_Y4 <- data$C_K_Y4
data$CL_Y4 <- data$C_CL_Y4

data$TCO2_Y4 <- data$C_TCO2_Y4





#5yr

data$eGFR_Y5 <- data$EPI_CR_Y5
data$eGFR_CYS_Y5 <- data$EPI_CYS_Y5
data$eGFR_CYS_CR_Y5 <- data$EPI_CRCYS_Y5


data$Ht_Y5 <- data$BMI1_HT_Y5
data$Wt_Y5 <- data$BMI1_WT_Y5
data$BMI_Y5 <- data$BMI1_Y5

data$WST_Y5 <- data$WST_Y5
data$HIP_Y5 <- data$HIP_Y5
data$WHR_Y5 <- data$WHR_Y5


data$SBP_Y5 <- data$SBP_Y5
data$DBP_Y5 <- data$DBP_Y5
data$PP_Y5 <- data$PP_Y5
data$MBP_Y5 <- data$MBP_Y5


data$UNA_Y5 <- data$VAL_NA_URINE_Y5
data$UK_Y5 <- data$VAL_K_URINE_Y5
data$UCR_Y5 <- data$VAL_CR_URINE_Y5

data$UNA_CR_Y5 <- data$UNA_Y5 *10 / data$UCR_Y5 # mmol/mg
data$UK_CR_Y5 <- data$UK_Y5 *10 / data$UCR_Y5    # mmol/mg

data$UPCR_Y5 <- (data$VAL_PROT_URINE_Y5)/(data$VAL_CR_URINE_Y5)
data$UACR_Y5 <- (data$VAL_ALB_URINE_Y5)/(data$VAL_CR_URINE_Y5)



data$ACEI_Y5 <- ifelse(data$C_ACEI_Y5 == "1",1,0)
data$ARB_Y5 <- ifelse(data$C_ARB_Y5 == "1",1,0)

data$DIU_Y5 <- ifelse(data$C_DIU_Y5 =="1", 1, 0)

data$NDCCB_Y5 <- ifelse(data$C_NDCCB_Y5 == "1",1,0)
data$DCCB_Y5 <- ifelse(data$C_DCCB_Y5 == "1",1,0)
data$CCB_Y5 = ifelse(data$C_NDCCB_Y5 == "1", 1, ifelse(data$C_DCCB_Y5 == "1", 1, 0))

data$BB_Y5 = ifelse(data$C_BB_Y5 == "1", 1, ifelse(data$C_BB_Y5 == "1", 1, 0))
data$Statin_Y5 = ifelse(data$C_STAT_Y5 == "1", 1,0)

data$Aspirin_Y5 <- ifelse(data$C_ASA_Y5 == "1", 1,0)
data$C_D21_Y5[is.na(data$C_D21_Y5)] <- 0
data$Aspirin_dose_Y5 <- ifelse(data$C_D21_Y5 == 0, 0, data$C_D21_Y5)


data$Hb_Y5 <- data$HG_Y5

data$Alb_Y5 <- data$C_ALB_Y5

data$UA_Y5 <- data$C_UA_Y5

data$Ca_Y5 <- data$C_CA_Y5 #uncorrected calcium
data$P_Y5 <- data$C_P_Y5
data$ALP_Y5 <- data$C_AP_Y5

data$TB_Y5 <- data$C_TB_Y5
data$FBS_Y5 <- data$C_FBS_Y5
data$HbA1c_Y5 <- data$C_HBA1C_Y5


data$Na_Y5 <- data$C_NA_Y5
data$K_Y5 <- data$C_K_Y5
data$CL_Y5 <- data$C_CL_Y5

data$TCO2_Y5 <- data$C_TCO2_Y5




#6yr

data$eGFR_Y6 <- data$EPI_CR_Y6
data$eGFR_CYS_Y6 <- data$EPI_CYS_Y6
data$eGFR_CYS_CR_Y6 <- data$EPI_CRCYS_Y6


data$Ht_Y6 <- data$BMI1_HT_Y6
data$Wt_Y6 <- data$BMI1_WT_Y6
data$BMI_Y6 <- data$BMI1_Y6

data$WST_Y6 <- data$WST_Y6
data$HIP_Y6 <- data$HIP_Y6
data$WHR_Y6 <- data$WHR_Y6


data$SBP_Y6 <- data$SBP_Y6
data$DBP_Y6 <- data$DBP_Y6
data$PP_Y6 <- data$PP_Y6
data$MBP_Y6 <- data$MBP_Y6


data$ACEI_Y6 <- ifelse(data$C_ACEI_Y6 == "1",1,0)
data$ARB_Y6 <- ifelse(data$C_ARB_Y6 == "1",1,0)

data$DIU_Y6 <- ifelse(data$C_DIU_Y6 =="1", 1, 0)

data$NDCCB_Y6 <- ifelse(data$C_NDCCB_Y6 == "1",1,0)
data$DCCB_Y6 <- ifelse(data$C_DCCB_Y6 == "1",1,0)
data$CCB_Y6 = ifelse(data$C_NDCCB_Y6 == "1", 1, ifelse(data$C_DCCB_Y6 == "1", 1, 0))

data$BB_Y6 = ifelse(data$C_BB_Y6 == "1", 1, ifelse(data$C_BB_Y6 == "1", 1, 0))
data$Statin_Y6 = ifelse(data$C_STAT_Y6 == "1", 1,0)

data$Aspirin_Y6 <- ifelse(data$C_ASA_Y6 == "1", 1,0)
data$C_D21_Y6[is.na(data$C_D21_Y6)] <- 0
data$Aspirin_dose_Y6 <- ifelse(data$C_D21_Y6 == 0, 0, data$C_D21_Y6)


data$Hb_Y6 <- data$HG_Y6

data$Alb_Y6 <- data$C_ALB_Y6

data$UA_Y6 <- data$C_UA_Y6

data$Ca_Y6 <- data$C_CA_Y6 #uncorrected calcium
data$P_Y6 <- data$C_P_Y6
data$ALP_Y6 <- data$C_AP_Y6

data$TB_Y6 <- data$C_TB_Y6
data$FBS_Y6 <- data$C_FBS_Y6
data$HbA1c_Y6 <- data$C_HBA1C_Y6


data$Na_Y6 <- data$C_NA_Y6
data$K_Y6 <- data$C_K_Y6
data$CL_Y6 <- data$C_CL_Y6

data$TCO2_Y6 <- data$C_TCO2_Y6




#7yr

data$eGFR_Y7 <- data$EPI_CR_Y7
data$eGFR_CYS_Y7 <- data$EPI_CYS_Y7
data$eGFR_CYS_CR_Y7 <- data$EPI_CRCYS_Y7


data$Ht_Y7 <- data$BMI1_HT_Y7
data$Wt_Y7 <- data$BMI1_WT_Y7
data$BMI_Y7 <- data$BMI1_Y7

data$WST_Y7 <- data$WST_Y7
data$HIP_Y7 <- data$HIP_Y7
data$WHR_Y7 <- data$WHR_Y7


data$SBP_Y7 <- data$SBP_Y7
data$DBP_Y7 <- data$DBP_Y7
data$PP_Y7 <- data$PP_Y7
data$MBP_Y7 <- data$MBP_Y7


data$UPE_24_Y7 <- data$C_UPROT1_Y7
data$UPE24_G_Y7 = ifelse(data$UPE_24_Y7 <300,0, ifelse(data$UPE_24_Y7 <1000,1,2))


data$UNA_24_Y7 <- data$C_UNA_Y7
data$UK_24_Y7 <- data$C_UK_Y7
data$UCL_24_Y7 <- data$C_UCL_Y7
data$UCA_24_Y7 <- data$C_UAC1_Y7
data$UPHO_24_Y7 <- data$C_UPHO1_Y7
data$UUN_24_Y7 <- data$C_UUN_Y7
data$UUA_24_Y7 <- data$C_UUA_Y7
data$UV_24_Y7 <- data$C_UV_Y7


data$UNA_Y7 <- data$VAL_NA_URINE_Y7
data$UK_Y7 <- data$VAL_K_URINE_Y7
data$UCR_Y7 <- data$VAL_CR_URINE_Y7

data$UNA_CR_Y7 <- data$UNA_Y7 *10 / data$UCR_Y7 # mmol/mg
data$UK_CR_Y7 <- data$UK_Y7 *10 / data$UCR_Y7    # mmol/mg

data$UPCR_Y7 <- (data$VAL_PROT_URINE_Y7)/(data$VAL_CR_URINE_Y7)
data$UACR_Y7 <- (data$VAL_ALB_URINE_Y7)/(data$VAL_CR_URINE_Y7)



data$ACEI_Y7 <- ifelse(data$C_ACEI_Y7 == "1",1,0)
data$ARB_Y7 <- ifelse(data$C_ARB_Y7 == "1",1,0)

data$DIU_Y7 <- ifelse(data$C_DIU_Y7 =="1", 1, 0)

data$NDCCB_Y7 <- ifelse(data$C_NDCCB_Y7 == "1",1,0)
data$DCCB_Y7 <- ifelse(data$C_DCCB_Y7 == "1",1,0)
data$CCB_Y7 = ifelse(data$C_NDCCB_Y7 == "1", 1, ifelse(data$C_DCCB_Y7 == "1", 1, 0))

data$BB_Y7 = ifelse(data$C_BB_Y7 == "1", 1, ifelse(data$C_BB_Y7 == "1", 1, 0))
data$Statin_Y7 = ifelse(data$C_STAT_Y7 == "1", 1,0)

data$Aspirin_Y7 <- ifelse(data$C_ASA_Y7 == "1", 1,0)
data$C_D21_Y7[is.na(data$C_D21_Y7)] <- 0
data$Aspirin_dose_Y7 <- ifelse(data$C_D21_Y7 == 0, 0, data$C_D21_Y7)


data$Hb_Y7 <- data$HG_Y7

data$Alb_Y7 <- data$C_ALB_Y7
data$Chole_Y7 <- data$C_TC_Y7
data$TG_Y7 <- data$C_TG_Y7
data$LDL_Y7 <- data$C_LDL_Y7
data$HDL_Y7 <- data$C_HDL_Y7

data$UA_Y7 <- data$C_UA_Y7
data$IRON_Y7 <- data$IRON_Y7
data$TIBC_Y7 <- data$TIBC_Y7
data$TF_S_Y7 <- data$TF_S_Y7
data$FERR_Y7 <- data$C_FERR_Y7

data$hsCRP_Y7 <- data$CRP_Y7
data$Ca_Y7 <- data$C_CA_Y7 #uncorrected calcium
data$P_Y7 <- data$C_P_Y7
data$ALP_Y7 <- data$C_AP_Y7

data$TB_Y7 <- data$C_TB_Y7
data$FBS_Y7 <- data$C_FBS_Y7
data$HbA1c_Y7 <- data$C_HBA1C_Y7


data$VD25_Y7 <- data$C_25VD_Y7
data$VD125_Y7 <- data$C_125VD_Y7
data$PTH_Y7 <- data$C_PTH_Y7


data$Na_Y7 <- data$C_NA_Y7
data$K_Y7 <- data$C_K_Y7
data$CL_Y7 <- data$C_CL_Y7

data$TCO2_Y7 <- data$C_TCO2_Y7




#8yr

data$eGFR_Y8 <- data$EPI_CR_Y8
data$eGFR_CYS_Y8 <- data$EPI_CYS_Y8
data$eGFR_CYS_CR_Y8 <- data$EPI_CRCYS_Y8


data$Ht_Y8 <- data$BMI1_HT_Y8
data$Wt_Y8 <- data$BMI1_WT_Y8
data$BMI_Y8 <- data$BMI1_Y8

data$WST_Y8 <- data$WST_Y8
data$HIP_Y8 <- data$HIP_Y8
data$WHR_Y8 <- data$WHR_Y8


data$SBP_Y8 <- data$SBP_Y8
data$DBP_Y8 <- data$DBP_Y8
data$PP_Y8 <- data$PP_Y8
data$MBP_Y8 <- data$MBP_Y8


data$ACEI_Y8 <- ifelse(data$C_ACEI_Y8 == "1",1,0)
data$ARB_Y8 <- ifelse(data$C_ARB_Y8 == "1",1,0)

data$DIU_Y8 <- ifelse(data$C_DIU_Y8 =="1", 1, 0)

data$NDCCB_Y8 <- ifelse(data$C_NDCCB_Y8 == "1",1,0)
data$DCCB_Y8 <- ifelse(data$C_DCCB_Y8 == "1",1,0)
data$CCB_Y8 = ifelse(data$C_NDCCB_Y8 == "1", 1, ifelse(data$C_DCCB_Y8 == "1", 1, 0))

data$BB_Y8 = ifelse(data$C_BB_Y8 == "1", 1, ifelse(data$C_BB_Y8 == "1", 1, 0))
data$Statin_Y8 = ifelse(data$C_STAT_Y8 == "1", 1,0)

data$Aspirin_Y8 <- ifelse(data$C_ASA_Y8 == "1", 1,0)
data$C_D21_Y8[is.na(data$C_D21_Y8)] <- 0
data$Aspirin_dose_Y8 <- ifelse(data$C_D21_Y8 == 0, 0, data$C_D21_Y8)


data$Hb_Y8 <- data$HG_Y8

data$Alb_Y8 <- data$C_ALB_Y8


data$UA_Y8 <- data$C_UA_Y8

data$Ca_Y8 <- data$C_CA_Y8 #uncorrected calcium
data$P_Y8 <- data$C_P_Y8
data$ALP_Y8 <- data$C_AP_Y8

data$TB_Y8 <- data$C_TB_Y8
data$FBS_Y8 <- data$C_FBS_Y8
data$HbA1c_Y8 <- data$C_HBA1C_Y8

data$Na_Y8 <- data$C_NA_Y8
data$K_Y8 <- data$C_K_Y8
data$CL_Y8 <- data$C_CL_Y8

data$TCO2_Y8 <- data$C_TCO2_Y8



#9yr

data$eGFR_Y9 <- data$EPI_CR_Y9
data$eGFR_CYS_Y9 <- data$EPI_CYS_Y9
data$eGFR_CYS_CR_Y9 <- data$EPI_CRCYS_Y9


data$Ht_Y9 <- data$BMI1_HT_Y9
data$Wt_Y9 <- data$BMI1_WT_Y9
data$BMI_Y9 <- data$BMI1_Y9

data$WST_Y9 <- data$WST_Y9
data$HIP_Y9 <- data$HIP_Y9
data$WHR_Y9 <- data$WHR_Y9


data$SBP_Y9 <- data$SBP_Y9
data$DBP_Y9 <- data$DBP_Y9
data$PP_Y9 <- data$PP_Y9
data$MBP_Y9 <- data$MBP_Y9


data$ACEI_Y9 <- ifelse(data$C_ACEI_Y9 == "1",1,0)
data$ARB_Y9 <- ifelse(data$C_ARB_Y9 == "1",1,0)

data$DIU_Y9 <- ifelse(data$C_DIU_Y9 =="1", 1, 0)

data$NDCCB_Y9 <- ifelse(data$C_NDCCB_Y9 == "1",1,0)
data$DCCB_Y9 <- ifelse(data$C_DCCB_Y9 == "1",1,0)
data$CCB_Y9 = ifelse(data$C_NDCCB_Y9 == "1", 1, ifelse(data$C_DCCB_Y9 == "1", 1, 0))

data$BB_Y9 = ifelse(data$C_BB_Y9 == "1", 1, ifelse(data$C_BB_Y9 == "1", 1, 0))
data$Statin_Y9 = ifelse(data$C_STAT_Y9 == "1", 1,0)

data$Aspirin_Y9 <- ifelse(data$C_ASA_Y9 == "1", 1,0)
data$C_D21_Y9[is.na(data$C_D21_Y9)] <- 0
data$Aspirin_dose_Y9 <- ifelse(data$C_D21_Y9 == 0, 0, data$C_D21_Y9)


data$Hb_Y9 <- data$HG_Y9

data$Alb_Y9 <- data$C_ALB_Y9


data$UA_Y9 <- data$C_UA_Y9

data$Ca_Y9 <- data$C_CA_Y9 #uncorrected calcium
data$P_Y9 <- data$C_P_Y9
data$ALP_Y9 <- data$C_AP_Y9

data$TB_Y9 <- data$C_TB_Y9
data$FBS_Y9 <- data$C_FBS_Y9
data$HbA1c_Y9 <- data$C_HBA1C_Y9

data$Na_Y9 <- data$C_NA_Y9
data$K_Y9 <- data$C_K_Y9
data$CL_Y9 <- data$C_CL_Y9

data$TCO2_Y9 <- data$C_TCO2_Y9



#10yr

data$eGFR_Y10 <- data$EPI_CR_Y10
data$eGFR_CYS_Y10 <- data$EPI_CYS_Y10
data$eGFR_CYS_CR_Y10 <- data$EPI_CRCYS_Y10


data$Ht_Y10 <- data$BMI1_HT_Y10
data$Wt_Y10 <- data$BMI1_WT_Y10
data$BMI_Y10 <- data$BMI1_Y10

data$WST_Y10 <- data$WST_Y10
data$HIP_Y10 <- data$HIP_Y10
data$WHR_Y10 <- data$WHR_Y10


data$SBP_Y10 <- data$SBP_Y10
data$DBP_Y10 <- data$DBP_Y10
data$PP_Y10 <- data$PP_Y10
data$MBP_Y10 <- data$MBP_Y10


data$ACEI_Y10 <- ifelse(data$C_ACEI_Y10 == "1",1,0)
data$ARB_Y10 <- ifelse(data$C_ARB_Y10 == "1",1,0)

data$DIU_Y10 <- ifelse(data$C_DIU_Y10 =="1", 1, 0)

data$NDCCB_Y10 <- ifelse(data$C_NDCCB_Y10 == "1",1,0)
data$DCCB_Y10 <- ifelse(data$C_DCCB_Y10 == "1",1,0)
data$CCB_Y10 = ifelse(data$C_NDCCB_Y10 == "1", 1, ifelse(data$C_DCCB_Y10 == "1", 1, 0))

data$BB_Y10 = ifelse(data$C_BB_Y10 == "1", 1, ifelse(data$C_BB_Y10 == "1", 1, 0))
data$Statin_Y10 = ifelse(data$C_STAT_Y10 == "1", 1,0)

data$Aspirin_Y10 <- ifelse(data$C_ASA_Y10 == "1", 1,0)
data$C_D21_Y10[is.na(data$C_D21_Y10)] <- 0
data$Aspirin_dose_Y10 <- ifelse(data$C_D21_Y10 == 0, 0, data$C_D21_Y10)


data$Hb_Y10 <- data$HG_Y10

data$Alb_Y10 <- data$C_ALB_Y10

data$UA_Y10 <- data$C_UA_Y10


data$Ca_Y10 <- data$C_CA_Y10 #uncorrected calcium
data$P_Y10 <- data$C_P_Y10
data$ALP_Y10 <- data$C_AP_Y10

data$TB_Y10 <- data$C_TB_Y10
data$FBS_Y10 <- data$C_FBS_Y10
data$HbA1c_Y10 <- data$C_HBA1C_Y10

data$Na_Y10 <- data$C_NA_Y10
data$K_Y10 <- data$C_K_Y10
data$CL_Y10 <- data$C_CL_Y10

data$TCO2_Y10 <- data$C_TCO2_Y10






###################################################################################################
#Censoring data
#1. RE
data$Censor_RE_B0 <- ifelse(data$Month_RE == 0, "censored", "uncensored")
data$Censor_RE_Y1 <- ifelse(data$Month_Death <12, "censored", ifelse(data$Month_RE <12, "censored", "uncensored"))
data$Censor_RE_Y2 <- ifelse(data$Month_Death <24, "censored", ifelse(data$Month_RE <24, "censored", "uncensored"))
data$Censor_RE_Y3 <- ifelse(data$Month_Death <36, "censored", ifelse(data$Month_RE <36, "censored", "uncensored"))
data$Censor_RE_Y4 <- ifelse(data$Month_Death <48, "censored", ifelse(data$Month_RE <48, "censored", "uncensored"))
data$Censor_RE_Y5 <- ifelse(data$Month_Death <60, "censored", ifelse(data$Month_RE <60, "censored", "uncensored"))
data$Censor_RE_Y6 <- ifelse(data$Month_Death <72, "censored", ifelse(data$Month_RE <72, "censored", "uncensored"))
data$Censor_RE_Y7 <- ifelse(data$Month_Death <84, "censored", ifelse(data$Month_RE <84, "censored", "uncensored"))
data$Censor_RE_Y8 <- ifelse(data$Month_Death <96, "censored", ifelse(data$Month_RE <96, "censored", "uncensored"))
data$Censor_RE_Y9 <- ifelse(data$Month_Death <108, "censored", ifelse(data$Month_RE <108, "censored", "uncensored"))
data$Censor_RE_Y10 <- ifelse(data$Month_Death <120, "censored", ifelse(data$Month_RE <120, "censored", "uncensored"))

#1-1. G
data$Censor_G_B0 <- ifelse(data$Month_G == 0, "censored", "uncensored")
data$Censor_G_Y1 <- ifelse(data$Month_Death <12, "censored", ifelse(data$Month_G <12, "censored", "uncensored"))
data$Censor_G_Y2 <- ifelse(data$Month_Death <24, "censored", ifelse(data$Month_G <24, "censored", "uncensored"))
data$Censor_G_Y3 <- ifelse(data$Month_Death <36, "censored", ifelse(data$Month_G <36, "censored", "uncensored"))
data$Censor_G_Y4 <- ifelse(data$Month_Death <48, "censored", ifelse(data$Month_G <48, "censored", "uncensored"))
data$Censor_G_Y5 <- ifelse(data$Month_Death <60, "censored", ifelse(data$Month_G <60, "censored", "uncensored"))
data$Censor_G_Y6 <- ifelse(data$Month_Death <72, "censored", ifelse(data$Month_G <72, "censored", "uncensored"))
data$Censor_G_Y7 <- ifelse(data$Month_Death <84, "censored", ifelse(data$Month_G <84, "censored", "uncensored"))
data$Censor_G_Y8 <- ifelse(data$Month_Death <96, "censored", ifelse(data$Month_G <96, "censored", "uncensored"))
data$Censor_G_Y9 <- ifelse(data$Month_Death <108, "censored", ifelse(data$Month_G <108, "censored", "uncensored"))
data$Censor_G_Y10 <- ifelse(data$Month_Death <120, "censored", ifelse(data$Month_G <120, "censored", "uncensored"))

#1-2. K
data$Censor_K_B0 <- ifelse(data$Month_K == 0, "censored", "uncensored")
data$Censor_K_Y1 <- ifelse(data$Month_Death <12, "censored", ifelse(data$Month_K <12, "censored", "uncensored"))
data$Censor_K_Y2 <- ifelse(data$Month_Death <24, "censored", ifelse(data$Month_K <24, "censored", "uncensored"))
data$Censor_K_Y3 <- ifelse(data$Month_Death <36, "censored", ifelse(data$Month_K <36, "censored", "uncensored"))
data$Censor_K_Y4 <- ifelse(data$Month_Death <48, "censored", ifelse(data$Month_K <48, "censored", "uncensored"))
data$Censor_K_Y5 <- ifelse(data$Month_Death <60, "censored", ifelse(data$Month_K <60, "censored", "uncensored"))
data$Censor_K_Y6 <- ifelse(data$Month_Death <72, "censored", ifelse(data$Month_K <72, "censored", "uncensored"))
data$Censor_K_Y7 <- ifelse(data$Month_Death <84, "censored", ifelse(data$Month_K <84, "censored", "uncensored"))
data$Censor_K_Y8 <- ifelse(data$Month_Death <96, "censored", ifelse(data$Month_K <96, "censored", "uncensored"))
data$Censor_K_Y9 <- ifelse(data$Month_Death <108, "censored", ifelse(data$Month_K <108, "censored", "uncensored"))
data$Censor_K_Y10 <- ifelse(data$Month_Death <120, "censored", ifelse(data$Month_K <120, "censored", "uncensored"))

#2. CVE
data$Censor_CVE_B0 <- ifelse(data$Month_CVE == 0, "censored", "uncensored")
data$Censor_CVE_Y1 <- ifelse(data$Month_Death <12, "censored", ifelse(data$Month_CVE <12, "censored", "uncensored"))
data$Censor_CVE_Y2 <- ifelse(data$Month_Death <24, "censored", ifelse(data$Month_CVE <24, "censored", "uncensored"))
data$Censor_CVE_Y3 <- ifelse(data$Month_Death <36, "censored", ifelse(data$Month_CVE <36, "censored", "uncensored"))
data$Censor_CVE_Y4 <- ifelse(data$Month_Death <48, "censored", ifelse(data$Month_CVE <48, "censored", "uncensored"))
data$Censor_CVE_Y5 <- ifelse(data$Month_Death <60, "censored", ifelse(data$Month_CVE <60, "censored", "uncensored"))
data$Censor_CVE_Y6 <- ifelse(data$Month_Death <72, "censored", ifelse(data$Month_CVE <72, "censored", "uncensored"))
data$Censor_CVE_Y7 <- ifelse(data$Month_Death <84, "censored", ifelse(data$Month_CVE <84, "censored", "uncensored"))
data$Censor_CVE_Y8 <- ifelse(data$Month_Death <96, "censored", ifelse(data$Month_CVE <96, "censored", "uncensored"))
data$Censor_CVE_Y9 <- ifelse(data$Month_Death <108, "censored", ifelse(data$Month_CVE <108, "censored", "uncensored"))
data$Censor_CVE_Y10 <- ifelse(data$Month_Death <120, "censored", ifelse(data$Month_CVE <120, "censored", "uncensored"))

#3. MACE3, MACE4, MACE6
#3-1. MACE3
data$Censor_MACE3_B0 <- ifelse(data$Month_MACE3 == 0, "censored", "uncensored")
data$Censor_MACE3_Y1 <- ifelse(data$Month_Death <12, "censored", ifelse(data$Month_MACE3 <12, "censored", "uncensored"))
data$Censor_MACE3_Y2 <- ifelse(data$Month_Death <24, "censored", ifelse(data$Month_MACE3 <24, "censored", "uncensored"))
data$Censor_MACE3_Y3 <- ifelse(data$Month_Death <36, "censored", ifelse(data$Month_MACE3 <36, "censored", "uncensored"))
data$Censor_MACE3_Y4 <- ifelse(data$Month_Death <48, "censored", ifelse(data$Month_MACE3 <48, "censored", "uncensored"))
data$Censor_MACE3_Y5 <- ifelse(data$Month_Death <60, "censored", ifelse(data$Month_MACE3 <60, "censored", "uncensored"))
data$Censor_MACE3_Y6 <- ifelse(data$Month_Death <72, "censored", ifelse(data$Month_MACE3 <72, "censored", "uncensored"))
data$Censor_MACE3_Y7 <- ifelse(data$Month_Death <84, "censored", ifelse(data$Month_MACE3 <84, "censored", "uncensored"))
data$Censor_MACE3_Y8 <- ifelse(data$Month_Death <96, "censored", ifelse(data$Month_MACE3 <96, "censored", "uncensored"))
data$Censor_MACE3_Y9 <- ifelse(data$Month_Death <108, "censored", ifelse(data$Month_MACE3 <108, "censored", "uncensored"))
data$Censor_MACE3_Y10 <- ifelse(data$Month_Death <120, "censored", ifelse(data$Month_MACE3 <120, "censored", "uncensored"))

#3-2. MACE4
data$Censor_MACE4_B0 <- ifelse(data$Month_MACE4 == 0, "censored", "uncensored")
data$Censor_MACE4_Y1 <- ifelse(data$Month_Death <12, "censored", ifelse(data$Month_MACE4 <12, "censored", "uncensored"))
data$Censor_MACE4_Y2 <- ifelse(data$Month_Death <24, "censored", ifelse(data$Month_MACE4 <24, "censored", "uncensored"))
data$Censor_MACE4_Y3 <- ifelse(data$Month_Death <36, "censored", ifelse(data$Month_MACE4 <36, "censored", "uncensored"))
data$Censor_MACE4_Y4 <- ifelse(data$Month_Death <48, "censored", ifelse(data$Month_MACE4 <48, "censored", "uncensored"))
data$Censor_MACE4_Y5 <- ifelse(data$Month_Death <60, "censored", ifelse(data$Month_MACE4 <60, "censored", "uncensored"))
data$Censor_MACE4_Y6 <- ifelse(data$Month_Death <72, "censored", ifelse(data$Month_MACE4 <72, "censored", "uncensored"))
data$Censor_MACE4_Y7 <- ifelse(data$Month_Death <84, "censored", ifelse(data$Month_MACE4 <84, "censored", "uncensored"))
data$Censor_MACE4_Y8 <- ifelse(data$Month_Death <96, "censored", ifelse(data$Month_MACE4 <96, "censored", "uncensored"))
data$Censor_MACE4_Y9 <- ifelse(data$Month_Death <108, "censored", ifelse(data$Month_MACE4 <108, "censored", "uncensored"))
data$Censor_MACE4_Y10 <- ifelse(data$Month_Death <120, "censored", ifelse(data$Month_MACE4 <120, "censored", "uncensored"))

#3-3. MACE6
data$Censor_MACE6_B0 <- ifelse(data$Month_MACE6 == 0, "censored", "uncensored")
data$Censor_MACE6_Y1 <- ifelse(data$Month_Death <12, "censored", ifelse(data$Month_MACE6 <12, "censored", "uncensored"))
data$Censor_MACE6_Y2 <- ifelse(data$Month_Death <24, "censored", ifelse(data$Month_MACE6 <24, "censored", "uncensored"))
data$Censor_MACE6_Y3 <- ifelse(data$Month_Death <36, "censored", ifelse(data$Month_MACE6 <36, "censored", "uncensored"))
data$Censor_MACE6_Y4 <- ifelse(data$Month_Death <48, "censored", ifelse(data$Month_MACE6 <48, "censored", "uncensored"))
data$Censor_MACE6_Y5 <- ifelse(data$Month_Death <60, "censored", ifelse(data$Month_MACE6 <60, "censored", "uncensored"))
data$Censor_MACE6_Y6 <- ifelse(data$Month_Death <72, "censored", ifelse(data$Month_MACE6 <72, "censored", "uncensored"))
data$Censor_MACE6_Y7 <- ifelse(data$Month_Death <84, "censored", ifelse(data$Month_MACE6 <84, "censored", "uncensored"))
data$Censor_MACE6_Y8 <- ifelse(data$Month_Death <96, "censored", ifelse(data$Month_MACE6 <96, "censored", "uncensored"))
data$Censor_MACE6_Y9 <- ifelse(data$Month_Death <108, "censored", ifelse(data$Month_MACE6 <108, "censored", "uncensored"))
data$Censor_MACE6_Y10 <- ifelse(data$Month_Death <120, "censored", ifelse(data$Month_MACE6 <120, "censored", "uncensored"))


#4. Total Composite Outcomes
data$Censor_Composite_B0 <- ifelse(data$Month_Composite == 0, "censored", "uncensored")
data$Censor_Composite_Y1 <- ifelse(data$Month_Death <12, "censored", ifelse(data$Month_Composite <12, "censored", "uncensored"))
data$Censor_Composite_Y2 <- ifelse(data$Month_Death <24, "censored", ifelse(data$Month_Composite <24, "censored", "uncensored"))
data$Censor_Composite_Y3 <- ifelse(data$Month_Death <36, "censored", ifelse(data$Month_Composite <36, "censored", "uncensored"))
data$Censor_Composite_Y4 <- ifelse(data$Month_Death <48, "censored", ifelse(data$Month_Composite <48, "censored", "uncensored"))
data$Censor_Composite_Y5 <- ifelse(data$Month_Death <60, "censored", ifelse(data$Month_Composite <60, "censored", "uncensored"))
data$Censor_Composite_Y6 <- ifelse(data$Month_Death <72, "censored", ifelse(data$Month_Composite <72, "censored", "uncensored"))
data$Censor_Composite_Y7 <- ifelse(data$Month_Death <84, "censored", ifelse(data$Month_Composite <84, "censored", "uncensored"))
data$Censor_Composite_Y8 <- ifelse(data$Month_Death <96, "censored", ifelse(data$Month_Composite <96, "censored", "uncensored"))
data$Censor_Composite_Y9 <- ifelse(data$Month_Death <108, "censored", ifelse(data$Month_Composite <108, "censored", "uncensored"))
data$Censor_Composite_Y10 <- ifelse(data$Month_Death <120, "censored", ifelse(data$Month_Composite <120, "censored", "uncensored"))


###################################################################################################
#Event data_1Y
data$Event_Death_Y1 <- ifelse(data$Event_Death == 1 & data$Month_Death <12, 1, 0)

data$Event_CVE_Y1 <- ifelse(data$Event_CVE == 1 & data$Month_CVE <12, 1, 0)
data$Event_MACE3_Y1 <- ifelse (data$Event_MACE3 == 1 & data$Month_MACE3 <12, 1, 0)
data$Event_MACE4_Y1 <- ifelse (data$Event_MACE4 == 1 & data$Month_MACE4 <12, 1, 0)
data$Event_MACE6_Y1 <- ifelse (data$Event_MACE6 == 1 & data$Month_MACE6 <12, 1, 0)

data$Event_RE_Y1 <- ifelse (data$Event_RE == 1 & data$Month_RE <12, 1, 0)
data$Event_G_Y1 <- ifelse (data$Event_G == 1 & data$Month_G <12, 1, 0)
data$Event_K_Y1 <- ifelse (data$Event_K == 1 & data$Month_K <12, 1, 0)


#Composite: Total composite Event(Death, CV, Renal events)
data$Event_Composite_Y1 <- ifelse(data$Event_Composite == 1 & data$Month_Composite <12, 1, 0)


###################################################################################################
#Event data_2Y
data$Event_Death_Y2 <- ifelse(data$Event_Death == 1 & data$Month_Death <24, 1, 0)

data$Event_CVE_Y2 <- ifelse(data$Event_CVE == 1 & data$Month_CVE <24, 1, 0)
data$Event_MACE3_Y2 <- ifelse (data$Event_MACE3 == 1 & data$Month_MACE3 <24, 1, 0)
data$Event_MACE4_Y2 <- ifelse (data$Event_MACE4 == 1 & data$Month_MACE4 <24, 1, 0)
data$Event_MACE6_Y2 <- ifelse (data$Event_MACE6 == 1 & data$Month_MACE6 <24, 1, 0)

data$Event_RE_Y2 <- ifelse (data$Event_RE == 1 & data$Month_RE <24, 1, 0)
data$Event_G_Y2 <- ifelse (data$Event_G == 1 & data$Month_G <24, 1, 0)
data$Event_K_Y2 <- ifelse (data$Event_K == 1 & data$Month_K <24, 1, 0)


#Composite: Total composite Event(Death, CV, Renal events)
data$Event_Composite_Y2 <- ifelse(data$Event_Composite == 1 & data$Month_Composite <24, 1, 0)


###################################################################################################
#Event data_3Y
data$Event_Death_Y3 <- ifelse(data$Event_Death == 1 & data$Month_Death <36, 1, 0)

data$Event_CVE_Y3 <- ifelse(data$Event_CVE == 1 & data$Month_CVE <36, 1, 0)
data$Event_MACE3_Y3 <- ifelse (data$Event_MACE3 == 1 & data$Month_MACE3 <36, 1, 0)
data$Event_MACE4_Y3 <- ifelse (data$Event_MACE4 == 1 & data$Month_MACE4 <36, 1, 0)
data$Event_MACE6_Y3 <- ifelse (data$Event_MACE6 == 1 & data$Month_MACE6 <36, 1, 0)

data$Event_RE_Y3 <- ifelse (data$Event_RE == 1 & data$Month_RE <36, 1, 0)
data$Event_G_Y3 <- ifelse (data$Event_G == 1 & data$Month_G <36, 1, 0)
data$Event_K_Y3 <- ifelse (data$Event_K == 1 & data$Month_K <36, 1, 0)


#Composite: Total composite Event(Death, CV, Renal events)
data$Event_Composite_Y3 <- ifelse(data$Event_Composite == 1 & data$Month_Composite <36, 1, 0)


###################################################################################################
#Event data_4Y
data$Event_Death_Y4 <- ifelse(data$Event_Death == 1 & data$Month_Death <48, 1, 0)

data$Event_CVE_Y4 <- ifelse(data$Event_CVE == 1 & data$Month_CVE <48, 1, 0)
data$Event_MACE3_Y4 <- ifelse (data$Event_MACE3 == 1 & data$Month_MACE3 <48, 1, 0)
data$Event_MACE4_Y4 <- ifelse (data$Event_MACE4 == 1 & data$Month_MACE4 <48, 1, 0)
data$Event_MACE6_Y4 <- ifelse (data$Event_MACE6 == 1 & data$Month_MACE6 <48, 1, 0)

data$Event_RE_Y4 <- ifelse (data$Event_RE == 1 & data$Month_RE <48, 1, 0)
data$Event_G_Y4 <- ifelse (data$Event_G == 1 & data$Month_G <48, 1, 0)
data$Event_K_Y4 <- ifelse (data$Event_K == 1 & data$Month_K <48, 1, 0)


#Composite: Total composite Event(Death, CV, Renal events)
data$Event_Composite_Y4 <- ifelse(data$Event_Composite == 1 & data$Month_Composite <48, 1, 0)


###################################################################################################
#Event data_5Y
data$Event_Death_Y5 <- ifelse(data$Event_Death == 1 & data$Month_Death <60, 1, 0)

data$Event_CVE_Y5 <- ifelse(data$Event_CVE == 1 & data$Month_CVE <60, 1, 0)
data$Event_MACE3_Y5 <- ifelse (data$Event_MACE3 == 1 & data$Month_MACE3 <60, 1, 0)
data$Event_MACE4_Y5 <- ifelse (data$Event_MACE4 == 1 & data$Month_MACE4 <60, 1, 0)
data$Event_MACE6_Y5 <- ifelse (data$Event_MACE6 == 1 & data$Month_MACE6 <60, 1, 0)

data$Event_RE_Y5 <- ifelse (data$Event_RE == 1 & data$Month_RE <60, 1, 0)
data$Event_G_Y5 <- ifelse (data$Event_G == 1 & data$Month_G <60, 1, 0)
data$Event_K_Y5 <- ifelse (data$Event_K == 1 & data$Month_K <60, 1, 0)


#Composite: Total composite Event(Death, CV, Renal events)
data$Event_Composite_Y5 <- ifelse(data$Event_Composite == 1 & data$Month_Composite <60, 1, 0)


###################################################################################################
#Event data_6Y
data$Event_Death_Y6 <- ifelse(data$Event_Death == 1 & data$Month_Death <72, 1, 0)

data$Event_CVE_Y6 <- ifelse(data$Event_CVE == 1 & data$Month_CVE <72, 1, 0)
data$Event_MACE3_Y6 <- ifelse (data$Event_MACE3 == 1 & data$Month_MACE3 <72, 1, 0)
data$Event_MACE4_Y6 <- ifelse (data$Event_MACE4 == 1 & data$Month_MACE4 <72, 1, 0)
data$Event_MACE6_Y6 <- ifelse (data$Event_MACE6 == 1 & data$Month_MACE6 <72, 1, 0)

data$Event_RE_Y6 <- ifelse (data$Event_RE == 1 & data$Month_RE <72, 1, 0)
data$Event_G_Y6 <- ifelse (data$Event_G == 1 & data$Month_G <72, 1, 0)
data$Event_K_Y6 <- ifelse (data$Event_K == 1 & data$Month_K <72, 1, 0)


#Composite: Total composite Event(Death, CV, Renal events)
data$Event_Composite_Y6 <- ifelse(data$Event_Composite == 1 & data$Month_Composite <72, 1, 0)


###################################################################################################
#Event data_7Y
data$Event_Death_Y7 <- ifelse(data$Event_Death == 1 & data$Month_Death <84, 1, 0)

data$Event_CVE_Y7 <- ifelse(data$Event_CVE == 1 & data$Month_CVE <84, 1, 0)
data$Event_MACE3_Y7 <- ifelse (data$Event_MACE3 == 1 & data$Month_MACE3 <84, 1, 0)
data$Event_MACE4_Y7 <- ifelse (data$Event_MACE4 == 1 & data$Month_MACE4 <84, 1, 0)
data$Event_MACE6_Y7 <- ifelse (data$Event_MACE6 == 1 & data$Month_MACE6 <84, 1, 0)

data$Event_RE_Y7 <- ifelse (data$Event_RE == 1 & data$Month_RE <84, 1, 0)
data$Event_G_Y7 <- ifelse (data$Event_G == 1 & data$Month_G <84, 1, 0)
data$Event_K_Y7 <- ifelse (data$Event_K == 1 & data$Month_K <84, 1, 0)


#Composite: Total composite Event(Death, CV, Renal events)
data$Event_Composite_Y7 <- ifelse(data$Event_Composite == 1 & data$Month_Composite <84, 1, 0)


###################################################################################################
#Event data_8Y
data$Event_Death_Y8 <- ifelse(data$Event_Death == 1 & data$Month_Death <96, 1, 0)

data$Event_CVE_Y8 <- ifelse(data$Event_CVE == 1 & data$Month_CVE <96, 1, 0)
data$Event_MACE3_Y8 <- ifelse (data$Event_MACE3 == 1 & data$Month_MACE3 <96, 1, 0)
data$Event_MACE4_Y8 <- ifelse (data$Event_MACE4 == 1 & data$Month_MACE4 <96, 1, 0)
data$Event_MACE6_Y8 <- ifelse (data$Event_MACE6 == 1 & data$Month_MACE6 <96, 1, 0)

data$Event_RE_Y8 <- ifelse (data$Event_RE == 1 & data$Month_RE <96, 1, 0)
data$Event_G_Y8 <- ifelse (data$Event_G == 1 & data$Month_G <96, 1, 0)
data$Event_K_Y8 <- ifelse (data$Event_K == 1 & data$Month_K <96, 1, 0)


#Composite: Total composite Event(Death, CV, Renal events)
data$Event_Composite_Y8 <- ifelse(data$Event_Composite == 1 & data$Month_Composite <96, 1, 0)


###################################################################################################
#Event data_9Y
data$Event_Death_Y9 <- ifelse(data$Event_Death == 1 & data$Month_Death <108, 1, 0)

data$Event_CVE_Y9 <- ifelse(data$Event_CVE == 1 & data$Month_CVE <108, 1, 0)
data$Event_MACE3_Y9 <- ifelse (data$Event_MACE3 == 1 & data$Month_MACE3 <108, 1, 0)
data$Event_MACE4_Y9 <- ifelse (data$Event_MACE4 == 1 & data$Month_MACE4 <108, 1, 0)
data$Event_MACE6_Y9 <- ifelse (data$Event_MACE6 == 1 & data$Month_MACE6 <108, 1, 0)

data$Event_RE_Y9 <- ifelse (data$Event_RE == 1 & data$Month_RE <108, 1, 0)
data$Event_G_Y9 <- ifelse (data$Event_G == 1 & data$Month_G <108, 1, 0)
data$Event_K_Y9 <- ifelse (data$Event_K == 1 & data$Month_K <108, 1, 0)


#Composite: Total composite Event(Death, CV, Renal events)
data$Event_Composite_Y9 <- ifelse(data$Event_Composite == 1 & data$Month_Composite <108, 1, 0)


###################################################################################################
#Event data_10Y
data$Event_Death_Y10 <- ifelse(data$Event_Death == 1 & data$Month_Death <120, 1, 0)

data$Event_CVE_Y10 <- ifelse(data$Event_CVE == 1 & data$Month_CVE <120, 1, 0)
data$Event_MACE3_Y10 <- ifelse (data$Event_MACE3 == 1 & data$Month_MACE3 <120, 1, 0)
data$Event_MACE4_Y10 <- ifelse (data$Event_MACE4 == 1 & data$Month_MACE4 <120, 1, 0)
data$Event_MACE6_Y10 <- ifelse (data$Event_MACE6 == 1 & data$Month_MACE6 <120, 1, 0)

data$Event_RE_Y10 <- ifelse (data$Event_RE == 1 & data$Month_RE <120, 1, 0)
data$Event_G_Y10 <- ifelse (data$Event_G == 1 & data$Month_G <120, 1, 0)
data$Event_K_Y10 <- ifelse (data$Event_K == 1 & data$Month_K <120, 1, 0)


#Composite: Total composite Event(Death, CV, Renal events)
data$Event_Composite_Y10 <- ifelse(data$Event_Composite == 1 & data$Month_Composite <120, 1, 0)


###################################################################################################
#Creat a data set with just these variables, for simplicity
#New dataset (baseline)
mydata_B <- 
  data %>%
  select(ID,
         Age, Sex, Smoking, DM, HTN, CAD, CVD, GN, 
         eGFR, eGFR_CYS, eGFR_CYS_CR, 
         Ht, Wt, WST, HIP, WHR, BMI, 
         SBP, DBP, PP, MBP, LVMI, EF, 
         UPCR_Local, UACR_Local, 
         UPE_24, UPE24_G, UNA_24, UK_24, UCL_24, UCA_24, UPHO_24, UUN_24, UUA_24, UV_24, 
         UNA, UK, UCR, UNA_CR, UK_CR, UPCR, UACR, 
         ACEI, ARB, RAS, DIU, NDCCB, DCCB, CCB, BB, Statin, Aspirin, Aspirin_dose, 
         Hb, Alb, Chole, TG, LDL, HDL,
         WBC_B0, NEUT_B0,
         UA, IRON, TIBC, TF_S, FERR, 
         hsCRP, Ca, P, ALP, 
         TB, FBS, HbA1c, 
         VD25, VD125, PTH, FGF23, Klotho, FEP, DPI, OPG, Hepcidin, ADN, AGT, AGTCR,
         Na, K, CL, TCO2,
         CCI, EPI_stage, 
         Event_Death, Month_Death, Event_CVE, Month_CVE, 
         Event_MACE3, Month_MACE3, Event_MACE4, Month_MACE4, Event_MACE6, Month_MACE6, 
         Event_RE, Month_RE, Event_G, Month_G, Event_K, Month_K, 
         Event_Composite, Month_Composite) 





###################################################################################################
#Creat a data set with longitudinal time-varing variables, for simplicity
#New dataset (longitudinal)




mydata_L5  <- 
  data %>%
  select(ID,
         Age, Sex, Smoking, DM, HTN, CAD, CVD, GN, 
         eGFR, eGFR_CYS, eGFR_CYS_CR, 
         Ht, Wt, WST, HIP, WHR, BMI, 
         SBP, DBP, PP, MBP, LVMI, EF, 
         UPCR_Local, UACR_Local, 
         UPE_24, UPE24_G, UNA_24, UK_24, UCL_24, UCA_24, UPHO_24, UUN_24, UUA_24, UV_24, 
         UNA, UK, UCR, UNA_CR, UK_CR, UPCR, UACR, 
         ACEI, ARB, RAS, DIU, NDCCB, DCCB, CCB, BB, Statin, Aspirin, Aspirin_dose, 
         Hb, Alb, Chole, TG, LDL, HDL, 
         WBC_B0, NEUT_B0,
         UA, IRON, TIBC, TF_S, FERR, 
         hsCRP, Ca, P, ALP, 
         TB, FBS, HbA1c, 
         VD25, VD125, PTH, FGF23, Klotho, FEP, DPI, OPG, Hepcidin, ADN, AGT, AGTCR,
         Na, K, CL, TCO2, 
         CCI, EPI_stage, 
         HPWV, RPWV, LPWV, MPWV, 
         Event_Death, Month_Death, Event_CVE, Month_CVE, 
         Event_MACE3, Month_MACE3, Event_MACE4, Month_MACE4, Event_MACE6, Month_MACE6, 
         Event_RE, Month_RE, Event_G, Month_G, Event_K, Month_K, 
         Event_Composite, Month_Composite, 
         
         
         eGFR_M6, eGFR_CYS_M6, eGFR_CYS_CR_M6, 
         Ht_M6, Wt_M6, WST_M6, HIP_M6, WHR_M6, BMI_M6, 
         SBP_M6, DBP_M6, PP_M6, MBP_M6, 
         UPCR_Local_M6, UACR_Local_M6, 
         UNA_M6, UK_M6, UCR_M6, UNA_CR_M6, UK_CR_M6, UPCR_M6, UACR_M6, 
         ACEI_M6, ARB_M6, DIU_M6, NDCCB_M6, DCCB_M6, CCB_M6, BB_M6, Statin_M6, Aspirin_M6, Aspirin_dose_M6, 
         Hb_M6, Alb_M6, 
         WBC_M6, NEUT_M6,
         UA_M6, IRON_M6, TIBC_M6, TF_S_M6, 
         Ca_M6, P_M6, ALP_M6, 
         TB_M6, FBS_M6, HbA1c_M6, 
         Na_M6, K_M6, CL_M6, TCO2_M6, 
         
         
         eGFR_Y1, eGFR_CYS_Y1, eGFR_CYS_CR_Y1, 
         Ht_Y1, Wt_Y1, WST_Y1, HIP_Y1, WHR_Y1, BMI_Y1, 
         SBP_Y1, DBP_Y1, PP_Y1, MBP_Y1,
         UPCR_Local_Y1, UACR_Local_Y1, 
         UNA_Y1, UK_Y1, UCR_Y1, UNA_CR_Y1, UK_CR_Y1, UPCR_Y1, UACR_Y1, 
         ACEI_Y1, ARB_Y1, DIU_Y1, NDCCB_Y1, DCCB_Y1, CCB_Y1, BB_Y1, Statin_Y1, Aspirin_Y1, Aspirin_dose_Y1, 
         Hb_Y1, Alb_Y1, Chole_Y1, TG_Y1, LDL_Y1, HDL_Y1, 
         WBC_Y1, NEUT_Y1,
         UA_Y1, IRON_Y1, TIBC_Y1, TF_S_Y1, FERR_Y1, 
         hsCRP_Y1, Ca_Y1, P_Y1, ALP_Y1, 
         TB_Y1, FBS_Y1, HbA1c_Y1, 
         VD25_Y1, VD125_Y1, PTH_Y1, 
         Na_Y1, K_Y1, CL_Y1, TCO2_Y1, 
         
         
         eGFR_Y2, eGFR_CYS_Y2, eGFR_CYS_CR_Y2, 
         Ht_Y2, Wt_Y2, WST_Y2, HIP_Y2, WHR_Y2, BMI_Y2, 
         SBP_Y2, DBP_Y2, PP_Y2, MBP_Y2, 
         UNA_Y2, UK_Y2, UCR_Y2, UNA_CR_Y2, UK_CR_Y2, UPCR_Y2, UACR_Y2, 
         ACEI_Y2, ARB_Y2, DIU_Y2, NDCCB_Y2, DCCB_Y2, CCB_Y2, BB_Y2, Statin_Y2, Aspirin_Y2, Aspirin_dose_Y2, 
         Hb_Y2, Alb_Y2, 
         WBC_Y2, NEUT_Y2,
         UA_Y2,
         Ca_Y2, P_Y2, ALP_Y2, 
         TB_Y2, FBS_Y2, HbA1c_Y2, 
         Na_Y2, K_Y2, CL_Y2, TCO2_Y2, 
         
         
         eGFR_Y3, eGFR_CYS_Y3, eGFR_CYS_CR_Y3, 
         Ht_Y3, Wt_Y3, WST_Y3, HIP_Y3, WHR_Y3, BMI_Y3, 
         SBP_Y3, DBP_Y3, PP_Y3, MBP_Y3,
         UPE_24_Y3, UPE24_G_Y3, UNA_24_Y3, UK_24_Y3, UCL_24_Y3, UCA_24_Y3, UPHO_24_Y3, UUN_24_Y3, UUA_24_Y3, UV_24_Y3, 
         UNA_Y3, UK_Y3, UCR_Y3, UNA_CR_Y3, UK_CR_Y3, UPCR_Y3, UACR_Y3, 
         ACEI_Y3, ARB_Y3, DIU_Y3, NDCCB_Y3, DCCB_Y3, CCB_Y3, BB_Y3, Statin_Y3, Aspirin_Y3, Aspirin_dose_Y3, 
         Hb_Y3, Alb_Y3, Chole_Y3, TG_Y3, LDL_Y3, HDL_Y3, 
         WBC_Y3, NEUT_Y3,
         UA_Y3, IRON_Y3, TIBC_Y3, TF_S_Y3, FERR_Y3, 
         hsCRP_Y3, Ca_Y3, P_Y3, ALP_Y3, 
         TB_Y3, FBS_Y3, HbA1c_Y3, 
         VD25_Y3, VD125_Y3, PTH_Y3, 
         Na_Y3, K_Y3, CL_Y3, TCO2_Y3, 
         
         
         eGFR_Y4, eGFR_CYS_Y4, eGFR_CYS_CR_Y4, 
         Ht_Y4, Wt_Y4, WST_Y4, HIP_Y4, WHR_Y4, BMI_Y4, 
         SBP_Y4, DBP_Y4, PP_Y4, MBP_Y4,
         ACEI_Y4, ARB_Y4, DIU_Y4, NDCCB_Y4, DCCB_Y4, CCB_Y4, BB_Y4, Statin_Y4, Aspirin_Y4, Aspirin_dose_Y4, 
         Hb_Y4, Alb_Y4, 
         WBC_Y4, NEUT_Y4,
         UA_Y4,
         Ca_Y4, P_Y4, ALP_Y4, 
         TB_Y4, FBS_Y4, HbA1c_Y4, 
         Na_Y4, K_Y4, CL_Y4, TCO2_Y4, 
         HPWV_Y4, RPWV_Y4, LPWV_Y4, MPWV_Y4, 
         
         
         eGFR_Y5, eGFR_CYS_Y5, eGFR_CYS_CR_Y5, 
         Ht_Y5, Wt_Y5, WST_Y5, HIP_Y5, WHR_Y5, BMI_Y5, 
         SBP_Y5, DBP_Y5, PP_Y5, MBP_Y5,
         UNA_Y5, UK_Y5, UCR_Y5, UNA_CR_Y5, UK_CR_Y5, UPCR_Y5, UACR_Y5, 
         ACEI_Y5, ARB_Y5, DIU_Y5, NDCCB_Y5, DCCB_Y5, CCB_Y5, BB_Y5, Statin_Y5, Aspirin_Y5, Aspirin_dose_Y5, 
         Hb_Y5, Alb_Y5, 
         WBC_Y5, NEUT_Y5,
         UA_Y5,
         Ca_Y5, P_Y5, ALP_Y5, 
         TB_Y5, FBS_Y5, HbA1c_Y5, 
         Na_Y5, K_Y5, CL_Y5, TCO2_Y5, 
         
         
         eGFR_Y6, eGFR_CYS_Y6, eGFR_CYS_CR_Y6, 
         Ht_Y6, Wt_Y6, WST_Y6, HIP_Y6, WHR_Y6, BMI_Y6, 
         SBP_Y6, DBP_Y6, PP_Y6, MBP_Y6,
         ACEI_Y6, ARB_Y6, DIU_Y6, NDCCB_Y6, DCCB_Y6, CCB_Y6, BB_Y6, Statin_Y6, Aspirin_Y6, Aspirin_dose_Y6, 
         Hb_Y6, Alb_Y6, 
         WBC_Y6, NEUT_Y6,
         UA_Y6,
         Ca_Y6, P_Y6, ALP_Y6, 
         TB_Y6, FBS_Y6, HbA1c_Y6, 
         Na_Y6, K_Y6, CL_Y6, TCO2_Y6, 
         
         
         eGFR_Y7, eGFR_CYS_Y7, eGFR_CYS_CR_Y7, 
         Ht_Y7, Wt_Y7, WST_Y7, HIP_Y7, WHR_Y7, BMI_Y7, 
         SBP_Y7, DBP_Y7, PP_Y7, MBP_Y7,
         UPE_24_Y7, UPE24_G_Y7, UNA_24_Y7, UK_24_Y7, UCL_24_Y7, UCA_24_Y7, UPHO_24_Y7, UUN_24_Y7, UUA_24_Y7, UV_24_Y7, 
         UNA_Y7, UK_Y7, UCR_Y7, UNA_CR_Y7, UK_CR_Y7, UPCR_Y7, UACR_Y7, 
         ACEI_Y7, ARB_Y7, DIU_Y7, NDCCB_Y7, DCCB_Y7, CCB_Y7, BB_Y7, Statin_Y7, Aspirin_Y7, Aspirin_dose_Y7, 
         Hb_Y7, Alb_Y7, Chole_Y7, TG_Y7, LDL_Y7, HDL_Y7, 
         WBC_Y7, NEUT_Y7,
         UA_Y7, IRON_Y7, TIBC_Y7, TF_S_Y7, FERR_Y7, 
         hsCRP_Y7, Ca_Y7, P_Y7, ALP_Y7, 
         TB_Y7, FBS_Y7, HbA1c_Y7, 
         VD25_Y7, VD125_Y7, PTH_Y7, 
         Na_Y7, K_Y7, CL_Y7, TCO2_Y7, 
         
         
         eGFR_Y8, eGFR_CYS_Y8, eGFR_CYS_CR_Y8, 
         Ht_Y8, Wt_Y8, WST_Y8, HIP_Y8, WHR_Y8, BMI_Y8, 
         SBP_Y8, DBP_Y8, PP_Y8, MBP_Y8,
         ACEI_Y8, ARB_Y8, DIU_Y8, NDCCB_Y8, DCCB_Y8, CCB_Y8, BB_Y8, Statin_Y8, Aspirin_Y8, Aspirin_dose_Y8, 
         Hb_Y8, Alb_Y8, 
         WBC_Y8, NEUT_Y8,
         UA_Y8,
         Ca_Y8, P_Y8, ALP_Y8, 
         TB_Y8, FBS_Y8, HbA1c_Y8, 
         Na_Y8, K_Y8, CL_Y8, TCO2_Y8, 
         
         
         eGFR_Y9, eGFR_CYS_Y9, eGFR_CYS_CR_Y9, 
         Ht_Y9, Wt_Y9, WST_Y9, HIP_Y9, WHR_Y9, BMI_Y9, 
         SBP_Y9, DBP_Y9, PP_Y9, MBP_Y9,
         ACEI_Y9, ARB_Y9, DIU_Y9, NDCCB_Y9, DCCB_Y9, CCB_Y9, BB_Y9, Statin_Y9, Aspirin_Y9, Aspirin_dose_Y9, 
         Hb_Y9, Alb_Y9, 
         WBC_Y9, NEUT_Y9,
         UA_Y9,
         Ca_Y9, P_Y9, ALP_Y9, 
         TB_Y9, FBS_Y9, HbA1c_Y9, 
         Na_Y9, K_Y9, CL_Y9, TCO2_Y9, 
         
         
         eGFR_Y10, eGFR_CYS_Y10, eGFR_CYS_CR_Y10, 
         Ht_Y10, Wt_Y10, WST_Y10, HIP_Y10, WHR_Y10, BMI_Y10, 
         SBP_Y10, DBP_Y10, PP_Y10, MBP_Y10,
         ACEI_Y10, ARB_Y10, DIU_Y10, NDCCB_Y10, DCCB_Y10, CCB_Y10, BB_Y10, Statin_Y10, Aspirin_Y10, Aspirin_dose_Y10, 
         Hb_Y10, Alb_Y10, 
         WBC_Y10, NEUT_Y10,
         UA_Y10,
         Ca_Y10, P_Y10, ALP_Y10, 
         TB_Y10, FBS_Y10, HbA1c_Y10, 
         Na_Y10, K_Y10, CL_Y10, TCO2_Y10, 
         
         
         Event_Death_Y1, Event_CVE_Y1, Event_MACE3_Y1, Event_MACE4_Y1, Event_MACE6_Y1,
         Event_RE_Y1, Event_G_Y1, Event_K_Y1, Event_Composite_Y1,
         
         Event_Death_Y2, Event_CVE_Y2, Event_MACE3_Y2, Event_MACE4_Y2, Event_MACE6_Y2,
         Event_RE_Y2, Event_G_Y2, Event_K_Y2, Event_Composite_Y2,
         
         Event_Death_Y3, Event_CVE_Y3, Event_MACE3_Y3, Event_MACE4_Y3, Event_MACE6_Y3,
         Event_RE_Y3, Event_G_Y3, Event_K_Y3, Event_Composite_Y3,
         
         Event_Death_Y4, Event_CVE_Y4, Event_MACE3_Y4, Event_MACE4_Y4, Event_MACE6_Y4,
         Event_RE_Y4, Event_G_Y4, Event_K_Y4, Event_Composite_Y4,
         
         Event_Death_Y5, Event_CVE_Y5, Event_MACE3_Y5, Event_MACE4_Y5, Event_MACE6_Y5,
         Event_RE_Y5, Event_G_Y5, Event_K_Y5, Event_Composite_Y5,
         
         Event_Death_Y6, Event_CVE_Y6, Event_MACE3_Y6, Event_MACE4_Y6, Event_MACE6_Y6,
         Event_RE_Y6, Event_G_Y6, Event_K_Y6, Event_Composite_Y6,
         
         Event_Death_Y7, Event_CVE_Y7, Event_MACE3_Y7, Event_MACE4_Y7, Event_MACE6_Y7,
         Event_RE_Y7, Event_G_Y7, Event_K_Y7, Event_Composite_Y7,
         
         Event_Death_Y8, Event_CVE_Y8, Event_MACE3_Y8, Event_MACE4_Y8, Event_MACE6_Y8,
         Event_RE_Y8, Event_G_Y8, Event_K_Y8, Event_Composite_Y8,
         
         Event_Death_Y9, Event_CVE_Y9, Event_MACE3_Y9, Event_MACE4_Y9, Event_MACE6_Y9,
         Event_RE_Y9, Event_G_Y9, Event_K_Y9, Event_Composite_Y9,
         
         Event_Death_Y10, Event_CVE_Y10, Event_MACE3_Y10, Event_MACE4_Y10, Event_MACE6_Y10,
         Event_RE_Y10, Event_G_Y10, Event_K_Y10, Event_Composite_Y10,
         
         
         Censor_RE_B0, Censor_RE_Y1, Censor_RE_Y2, Censor_RE_Y3, Censor_RE_Y4, Censor_RE_Y5,
         Censor_RE_Y6, Censor_RE_Y7, Censor_RE_Y8, Censor_RE_Y8, Censor_RE_Y9, Censor_RE_Y10, 
         
         Censor_G_B0, Censor_G_Y1, Censor_G_Y2, Censor_G_Y3, Censor_G_Y4, Censor_G_Y5,
         Censor_G_Y6, Censor_G_Y7, Censor_G_Y8, Censor_G_Y8, Censor_G_Y9, Censor_G_Y10, 
         
         Censor_K_B0, Censor_K_Y1, Censor_K_Y2, Censor_K_Y3, Censor_K_Y4, Censor_K_Y5,
         Censor_K_Y6, Censor_K_Y7, Censor_K_Y8, Censor_K_Y8, Censor_K_Y9, Censor_K_Y10, 
         
         Censor_CVE_B0, Censor_CVE_Y1, Censor_CVE_Y2, Censor_CVE_Y3, Censor_CVE_Y4, Censor_CVE_Y5,
         Censor_CVE_Y6, Censor_CVE_Y7, Censor_CVE_Y8, Censor_CVE_Y8, Censor_CVE_Y9, Censor_CVE_Y10, 
         
         Censor_MACE3_B0, Censor_MACE3_Y1, Censor_MACE3_Y2, Censor_MACE3_Y3, Censor_MACE3_Y4, Censor_MACE3_Y5,
         Censor_MACE3_Y6, Censor_MACE3_Y7, Censor_MACE3_Y8, Censor_MACE3_Y8, Censor_MACE3_Y9, Censor_MACE3_Y10, 
         
         Censor_MACE4_B0, Censor_MACE4_Y1, Censor_MACE4_Y2, Censor_MACE4_Y3, Censor_MACE4_Y4, Censor_MACE4_Y5,
         Censor_MACE4_Y6, Censor_MACE4_Y7, Censor_MACE4_Y8, Censor_MACE4_Y8, Censor_MACE4_Y9, Censor_MACE4_Y10, 
         
         Censor_MACE6_B0, Censor_MACE6_Y1, Censor_MACE6_Y2, Censor_MACE6_Y3, Censor_MACE6_Y4, Censor_MACE6_Y5,
         Censor_MACE6_Y6, Censor_MACE6_Y7, Censor_MACE6_Y8, Censor_MACE6_Y8, Censor_MACE6_Y9, Censor_MACE6_Y10, 
         
         
         C_QOL, C_QSD, 
         QOL_CKD1, QOL_CKD2, QOL_CKD3, QOL_CKD4, QOL_CKD5, QOL_CKD6, QOL_CKD7, QOL_CKD8, QOL_CKD9, QOL_CKD10, QOL_CKD11,
         SF_PF, SF_RP, SF_P, SF_GH,
         SF_EW, SF_EW, SF_SF,  SF_EN,
         KDCS, PCS, MCS,
         C_QOL_FU,  C_QSD_FU,
         QOL_CKD1_FU, QOL_CKD2_FU, QOL_CKD3_FU, QOL_CKD4_FU, QOL_CKD5_FU, QOL_CKD6_FU, QOL_CKD7_FU, QOL_CKD8_FU, QOL_CKD9_FU, QOL_CKD10_FU, QOL_CKD11_FU,
         SF_PF_FU, SF_RP_FU, SF_P_FU, SF_GH_FU,
         SF_EW_FU, SF_EW_FU, SF_SF_FU,  SF_EN_FU,
         KDCS_FU, PCS_FU, MCS_FU)


# Create output data table
write.csv(mydata_L5, file="data_L5.csv", row.names = FALSE)




