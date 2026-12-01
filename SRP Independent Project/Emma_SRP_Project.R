########################
# SRP Project
# Date: 4/6/2026; Updated: 10/6/2026
# Author: Emma Lambert
#######################

# Importing packages
library(tidyverse)
library(stats)
library(EnvStats)
library(ggplot2)
library(broom)
library(stringr)
library(psych)

# Setting data path
pathway <- "Insert/Path/Here"

###############################
# Selecting and Cleaning Data
###############################

gen_path <- file.path(pathway,"abcd_general")

# Reading in Visit/Demographic tsv files
SRP_Data <- read_tsv(paste0(gen_path, '/ab_g_dyn.tsv'))
SRP_Data <-  SRP_Data %>%
  select(participant_id, 
         session_id, 
         ab_g_dyn__visit_age, # Participant age @ each session
         ab_g_dyn__design_mr__manufact) # Scanner Manufacturer
SRP_Data <- filter(SRP_Data, session_id == "ses-00A") # Filtering for only Baseline data
SRP_Data <- SRP_Data %>%
  rename(age = ab_g_dyn__visit_age,
         scanner_manufact = ab_g_dyn__design_mr__manufact)

stc <- read_tsv(paste0(gen_path, '/ab_g_stc.tsv'))
stc <- stc %>%
  select(participant_id, 
         ab_g_stc__cohort_sex, # Participant sex
         ab_g_stc__cohort_ethnrace__leg, # Participant ethnicity 
         ab_g_stc__design_famrel) # Relationship of the participant in their family
SRP_Data <-  merge(SRP_Data, stc, by = "participant_id")
SRP_Data <- SRP_Data[SRP_Data$ab_g_stc__design_famrel < 2,] # Removed all twins and triples (n = 2164)
SRP_Data <- SRP_Data %>%
  rename(sex = ab_g_stc__cohort_sex,
         ethnrace = ab_g_stc__cohort_ethnrace__leg)
SRP_Data <- SRP_Data %>%
  mutate(sex = recode(sex,
                      '1' = 'Male',
                      '2' = 'Female'))
SRP_Data <- SRP_Data %>%
  mutate(ethnrace = recode(ethnrace, 
                           '1'= 'Hispanic',
                           '2' = 'White',
                           '3' = 'Black',
                           '4' = 'Asian',
                           '13' = 'Other'))

demo <- read_tsv(paste0(gen_path, '/ab_p_demo.tsv'))
demo <- demo %>%
  select(participant_id,
         session_id,
         ab_p_demo__income__hhold_001) # Total combined family income for the past 12 months
SRP_Data <- merge(SRP_Data, demo, by = c("participant_id", "session_id"), all.x = TRUE)
SRP_Data <- SRP_Data %>%
  rename(fam_income = ab_p_demo__income__hhold_001)
SRP_Data <- SRP_Data %>%
  mutate(fam_income = na_if(fam_income, 'n/a'),
         fam_income = na_if(fam_income, '999'),
         fam_income = na_if(fam_income, '777'))
SRP_Data <- SRP_Data %>%
  mutate(fam_income = factor(SRP_Data$fam_income, 
                             levels = c("1","2","3","4","5","6","7","8","9","10"), 
                             labels = c("Less than $5,000",
                                        "$5,000 through $11,999",
                                        "$12,000 through $15,999", 
                                        "$16,000 through $24,999", 
                                        "$25,000 through $34,999", 
                                        "$35,000 through $49,999", 
                                        "$50,000 through $74,999", 
                                        "$75,000 through $99,999", 
                                        "$100,000 through $199,999", 
                                        "$200,000 and greater"), ordered=TRUE))


####################################
# Reading in project-specific  files
####################################

#########################
# Obstetric Complications
########################

# OCs path
oc_path <- "Insert/Path/Here"

# Obstetric Complications (Selecting, Renaming, Recoding)
OCs <- read_csv(paste0(oc_path, '/Obstetric_Complications_9_12_25.csv'))
OCs <- OCs %>%
  select(participant_id,
         C_Section_Y1N0,
         Bleeding_Preg_Y1N0,
         Pre_Eclampsia_Y1N0,
         Blue_at_Birth_Y1N0,
         Required_Resusc_Y1N0,
         Neonatal_Apnea_Y1N0,
         Planned_Preg_Y1N0,
         UTI_Y1N0,
         Rubella_Y1N0,
         Relevant_Med_1_Y1N0,
         Relevant_Med_2_Y1N0,
         Relevant_Med_3_Y1N0,
         Relevant_Med_4_Y1N0,
         Relevant_Med_5_Y1N0,
         Relevant_Med_6_Y1N0,
         Relevant_Med_7_Y1N0,
         Relevant_Med_8_Y1N0,
         All_Relevant_Med_Count,
         Hypoxia_Flag,
         Infection_Flag,
         Stress_Flag)
SRP_Data <- merge(SRP_Data, OCs, by = "participant_id", all.x = TRUE)
SRP_Data <- SRP_Data %>% # Recoding "Don't Know' values to NA to aid in future Summing
  mutate(C_Section_Y1N0 = na_if(C_Section_Y1N0, 999),
         Bleeding_Preg_Y1N0 = na_if(Bleeding_Preg_Y1N0, 999),
         Blue_at_Birth_Y1N0 = na_if(Blue_at_Birth_Y1N0, 999),
         Required_Resusc_Y1N0 = na_if(Required_Resusc_Y1N0, 999),
         Neonatal_Apnea_Y1N0 = na_if(Neonatal_Apnea_Y1N0, 999),
         Planned_Preg_Y1N0 = na_if(Planned_Preg_Y1N0, 999),
         UTI_Y1N0 = na_if(UTI_Y1N0, 999),
         Rubella_Y1N0 = na_if(Rubella_Y1N0, 999))

SRP_Data <- SRP_Data %>% # Recoding Maternal Stress as a factor
  mutate(Maternal_Stress_Total = factor(Stress_Flag,
                                        levels = c("0", "1"),
                                        labels = c(0,1), ordered = TRUE))



# PH path
ph_path <- file.path(pathway, "Physical_Health")
    
# Substance Abuse/Other Obstetric Complications
Add_OCs <- read_tsv(paste0(ph_path, '/ph_p_dhx.tsv'))
Add_OCs <- Add_OCs %>%
  select(participant_id,
         session_id,
         ph_p_dhx__alc_001a, # Before: Alcohol?
         ph_p_dhx__alc_001b, # After: Alcohol?
         ph_p_dhx__mj_001a, # Before: MJ
         ph_p_dhx__mj_001b, # After: MJ   
         ph_p_dhx__nic_001a, # Before: Nic
         ph_p_dhx__nic_001b) # After: Nic

SRP_Data <- merge(SRP_Data, Add_OCs, by = c("participant_id", 'session_id'), all.x = TRUE)
SRP_Data <- SRP_Data %>%
  rename(alc_before = ph_p_dhx__alc_001a,
         alc_after = ph_p_dhx__alc_001b,
         mj_before = ph_p_dhx__mj_001a,
         mj_after = ph_p_dhx__mj_001b,
         nic_before = ph_p_dhx__nic_001a,
         nic_after = ph_p_dhx__nic_001b)

SRP_Data <- SRP_Data %>%
  mutate(alc_before = na_if(alc_before, "n/a"),
         alc_before = na_if(alc_before, "999"),
         alc_after = na_if(alc_after, "n/a"),
         alc_after = na_if(alc_after, "999"),
         mj_before = na_if(mj_before, "n/a"),
         mj_before = na_if(mj_before, "999"),
         mj_after = na_if(mj_after, "n/a"),
         mj_after = na_if(mj_after, "999"),
         nic_before = na_if(nic_before, "n/a"),
         nic_before = na_if(nic_before, "999"),
         nic_after = na_if(nic_after, "n/a"),
         nic_after = na_if(nic_after, "999"))

SRP_Data <- SRP_Data %>%
  mutate_at(c('alc_before',
              'alc_after',
              'mj_before',
              'mj_after',
              'nic_before',
              'nic_after'), as.numeric)

SRP_Data <- SRP_Data %>%
  mutate(alc_exposure = if_else(alc_before == 1 | alc_after == 1, 1, 0),
         mj_exposure = if_else(mj_before == 1 | mj_after == 1, 1, 0),
         nic_exposure = if_else(nic_before == 1 | nic_after == 1, 1, 0))



###########################
# Psychopathology Measures
###########################

# MH Path
mh_path <- file.path(pathway, "Mental_Health")

# CBCL Int and Ext Scores (Selecting, Renaming, Recoding)
cbcl <- read_tsv(paste0(mh_path, '/mh_p_cbcl.tsv'))
cbcl <- cbcl %>%
  select(participant_id,
         session_id,
         mh_p_cbcl__synd__tho_sum)   # Sum of Thought Problems
SRP_Data <- merge(SRP_Data, cbcl, by = c("participant_id","session_id"), all.x = TRUE)
SRP_Data <- SRP_Data %>%
  rename(thought_sum = mh_p_cbcl__synd__tho_sum)


# PLE Scores (Selecting, Renaming, Recoding)
PLEs <- read_tsv(paste0(mh_path, '/mh_y_pps.tsv'))
PLEs <- PLEs %>%
  select(participant_id,
         session_id,
         mh_y_pps__severity_score) #PPS Severity Score
SRP_Data <- merge(SRP_Data, PLEs, by = c("participant_id", "session_id"), all.x = TRUE)
SRP_Data <- SRP_Data %>%
  rename(ple_severity = mh_y_pps__severity_score)

######################
# Hippocampal Volumes
######################

# Hippo Path
hippo_path <- file.path(pathway, "Imaging", "Structural_MRI")

# Selecting relevant variables
hippo_vol <- read_tsv(paste0(hippo_path, '/mr_y_smri__vol__aseg.tsv'))
hippo_vol <- hippo_vol %>%
  select(participant_id,
         session_id,
         mr_y_smri__vol__aseg__hc__lh_sum, # Total volume of Subcortical ROI: hippocampus (left hemisphere)
         mr_y_smri__vol__aseg__hc__rh_sum, # Total volume of Subcortical ROI: hippocampus (right hemisphere)
         mr_y_smri__vol__aseg__whb_sum) # Total volume of Subcortical ROI: whole brain

SRP_Data <- merge(SRP_Data, hippo_vol, by = c("participant_id", "session_id"), all.x = TRUE)

# Creating whole hippocampal volumes
SRP_Data <- SRP_Data %>%
  mutate(hippo_vol = mr_y_smri__vol__aseg__hc__lh_sum + mr_y_smri__vol__aseg__hc__rh_sum)

# Renaming for readability
SRP_Data <- SRP_Data %>%
  rename(whb_volume = mr_y_smri__vol__aseg__whb_sum)

###################
# Editing the Data
###################

# Creating Categories and Totals for OCs 
SRP_Data <- SRP_Data %>%
  mutate(Hypoxia_Total = rowSums(cbind(C_Section_Y1N0, 
                                       Bleeding_Preg_Y1N0,
                                       Pre_Eclampsia_Y1N0,
                                       Blue_at_Birth_Y1N0,
                                       Required_Resusc_Y1N0,
                                       Neonatal_Apnea_Y1N0), na.rm = TRUE),
         Prenatal_Infec_Total = rowSums(cbind(UTI_Y1N0,
                                              Rubella_Y1N0,
                                              All_Relevant_Med_Count), na.rm =  TRUE),
         Substance_Exposure_Total = rowSums(cbind(alc_exposure,
                                                  mj_exposure,
                                                  nic_exposure,
                                                  Stress_Flag), na.rm = TRUE),
         OCs_Total = rowSums(cbind(Hypoxia_Total,
                                   Stress_Flag,
                                   Prenatal_Infec_Total), na.rm = TRUE),
         OCs_SE_Total = rowSums(cbind(Hypoxia_Total,
                                   Prenatal_Infec_Total,
                                   Stress_Flag,
                                   Substance_Exposure_Total), na.rm = TRUE))

# Yes No Columns
SRP_Data <- SRP_Data %>%
  mutate(total_ocs_yn = if_else(OCs_Total > 0, 1, 0),
         hypoxia_yn = if_else(Hypoxia_Total > 0, 1, 0),
         pre_inf_yn = if_else(Prenatal_Infec_Total > 0, 1, 0),
         substance_yn = if_else(Substance_Exposure_Total > 0, 1, 0))


# Z-Scores for CBCL/PLEs/OCs/Hippo/Age
SRP_Data <- SRP_Data %>%
  mutate(Thought_ZScore = as.numeric(scale(thought_sum)),
         PLE_Zscore = as.numeric(scale(ple_severity)),
         OC_ZScore = as.numeric(scale(OCs_Total)),
         Hypoxia_ZScore = as.numeric(scale(Hypoxia_Total)),
         Prenatal_ZScore = as.numeric(scale(Prenatal_Infec_Total)),
         Substance_ZScore = as.numeric(scale(Substance_Exposure_Total)),
         Hippo_ZScore = as.numeric(scale(hippo_vol)),
         WHB_ZScore = as.numeric(scale(whb_volume)),
         Age_ZScore = as.numeric(scale(age)))

# Demographics Tables #
SRP_Tables <- SRP_Data %>%
  drop_na() %>%
  mutate(Maternal_Stress_Numeric = as.numeric(Maternal_Stress_Total))
  

describe(SRP_Tables) # Variable / Mean (SD) #

table(SRP_Tables$sex)


table(SRP_Tables$ethnrace)


SRP_Tables_1 <- filter(SRP_Tables, OCs_Total > 0)
describe(SRP_Tables_1)
table(SRP_Tables_1$OCs_Total)


###########
# Analysis
###########

# Aim 1. Determine if the burden of obstetric complications results in higher rates of psychotic-like experiences (PLEs) compared to other symptoms of psychopathology. 

# Relationship between OC Burden and PLE Severity (***)
summary(lm(formula = PLE_Zscore ~ OC_ZScore + Age_ZScore + sex + ethnrace + fam_income, data = SRP_Data))

# Relationship between OC Type and PLE Severity (Hypoxia, Maternal Stress)
summary(lm(formula = PLE_Zscore ~ Hypoxia_ZScore + Maternal_Stress_Total + Prenatal_ZScore + Substance_ZScore + Age_ZScore + sex + ethnrace + fam_income, data = SRP_Data))

# Relationship between OC Burden and Thought Problems (***)
summary(lm(formula = Thought_ZScore ~ OC_ZScore + Age_ZScore + sex + ethnrace + fam_income, data = SRP_Data))

# Relationship between OC Type and Thought Problems (Hypoxia, Maternal Stress, Prenatal Infection, Substance Exposure)
summary(lm(formula = Thought_ZScore ~ Hypoxia_ZScore + Maternal_Stress_Total + Prenatal_ZScore + Substance_ZScore + Age_ZScore + sex + ethnrace + fam_income, data = SRP_Data))


# Aim 3. Determine if hippocampal volume interacts with prenatal complications to predict psychotic-like experiences (PLEs) and thought problems. 

# Relationship between OC Burden + Hippo Vol to Predict PLEs
summary(lm(formula = PLE_Zscore ~ OC_ZScore*Hippo_ZScore + WHB_ZScore + Age_ZScore + sex + ethnrace + fam_income, data = SRP_Data))

# Relationship between OC Burden + Hippo Vol to Predict Thought Problems
summary(lm(formula = Thought_ZScore ~ OC_ZScore*Hippo_ZScore + WHB_ZScore + Age_ZScore + sex + ethnrace + fam_income, data = SRP_Data))


#############
# Graphing!!!
#############
# Relationship between OC Burden and PLE Severity (***)
ggplot(SRP_Data, aes(x = OCs_Total, y = PLE_Zscore)) +
  stat_smooth(method = "lm", col = "black") + 
  theme(axis.text = element_text(size = 20),
        axis.title.x = element_blank(),
        axis.title.y = element_blank())

# Relationship between OC Burden and Thought Problems (***)
ggplot(SRP_Data, aes(x = OCs_Total, y = Thought_ZScore)) +
    stat_smooth(method = "lm", col = "black") + 
  theme(axis.text = element_text(size = 20),
        axis.title.x = element_blank(),
        axis.title.y = element_blank())


# Creating seperate long-form DF to plot PC type
plotting_data <- SRP_Data %>%
  select(participant_id,
         Thought_ZScore,
         PLE_Zscore,
         total_ocs_yn, 
         hypoxia_yn, 
         Stress_Flag, # Maternal Stress
         pre_inf_yn,
         substance_yn) %>%
  pivot_longer(
    cols = c(total_ocs_yn, 
             hypoxia_yn, 
             Stress_Flag,
             pre_inf_yn,
             substance_yn),
    names_to = "OC_Type",
    values_to = "Exposure") %>%
  mutate(Exposure = factor(
    Exposure,
    levels = c(0,1),
    labels = c("No", "Yes"))) # Making Exposure a factor, so it actually plottable


# Thought Problems - OCs
ggplot(plotting_data,
       aes(
  x = OC_Type,
  y = Thought_ZScore)) +
  stat_summary( # Creating error bars
    aes(group = Exposure),
    fun.data = mean_se,
    geom = "errorbar",
    color = "black",
    width = 0.25,
    position = position_dodge(width = 0.4)) +
  stat_summary(
    aes(
      color = Exposure,
      group = Exposure),
    fun = mean,
    geom = "point",
    size = 10.5,
    position = position_dodge(width = 0.4)) +
  scale_color_manual(
    values = c(
      "No" = "darkgreen",
      "Yes" = "darkorange")) +
  scale_x_discrete(
    labels = c(
      total_ocs_yn = "Total PCs", 
      hypoxia_yn = "Hypoxia",
      Stress_Flag = "Maternal Stress",
      pre_inf_yn = "Prenatal Infection",
      substance_yn = "Substance Exposure")) +
  theme(axis.title.x = element_blank(),
        axis.text = element_text(size = 25),
        axis.text.x = element_text(color = "black"),
        axis.text.y = element_text(color = "black"),
        axis.title.y = element_blank(),
        legend.position = "none")

# Save greater than 1610

# PLEs - OCs
plotting_data <- plotting_data%>%
  filter(!is.na(Exposure))

ggplot(plotting_data,
       aes(
         x = OC_Type,
         y = PLE_Zscore)) +
  stat_summary( # Creating error bars
    aes(group = Exposure),
    fun.data = mean_se,
    geom = "errorbar",
    color = "black",
    width = 0.25,
    position = position_dodge(width = 0.4)) +
  stat_summary(
    aes(
      color = Exposure,
      group = Exposure),
    fun = mean,
    geom = "point",
    size = 9,
    position = position_dodge(width = 0.4)) +
  scale_color_manual(
    values = c(
      "No" = "darkgreen",
      "Yes" = "darkorange")) +
  scale_x_discrete(
    labels = c(
      total_ocs_yn = "Total PCs", 
      hypoxia_yn = "Hypoxia",
      Stress_Flag = "Maternal Stress",
      pre_inf_yn = "Prenatal Infection",
      substance_yn = "Substance Exposure")) +
  theme(axis.title.x = element_blank(),
        axis.text = element_text(size = 25),
        axis.text.x = element_text(color = "black"),
        axis.text.y = element_text(color = "black"),
        axis.title.y = element_blank(),
        legend.position = "none")

