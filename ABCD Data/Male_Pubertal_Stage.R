##############################
# Pubertal_Stage_Males.R
# Emma Lambert
# 11/16/26
##############################

# The purpose of this code is to calculate the number of males at each pubertal stage.

library(tidyverse)
library(dplyr)

sourcepath <- "Insert/Path/Here"  

sex <- read_tsv(paste0(sourcepath, "/abcd_general/ab_g_stc.tsv"))
pds <- read_tsv(paste0(sourcepath, "/Physical_Health/ph_y_pds.tsv"))

#########################
# IN THE BELOW CODE BLOCK
# Clean and Prepare Data
#########################

# Select only relevant columns
sex <- sex %>%
  select(participant_id, ab_g_stc__cohort_sex) %>% # Biological Sex
  rename(sex = ab_g_stc__cohort_sex)

# Rename for readability
sex <- sex %>%
  mutate(sex = case_when(
    sex == 1 ~ "M",
    sex == 2 ~ "F"))

# Select only relevant columns
pds <- pds %>%
  select(participant_id,   # subject ID
         session_id,       # visit
         ph_y_pds_dtt,     # interview datetime
         ph_y_pds_age,     # age at interview (in years)
         ph_y_pds_001,     # Growth in Height: Has not yet begun to spurt (spurt means grow faster than usual) = 1; Has barely started = 2; Is definitely underway (has definitely started) = 3; Seems complete = 4; I don't know = 999; Decline to answer = 777
         ph_y_pds_002,     # Body Hair Growth: Has not yet begun to grow = 1; Has barely started = 2; Is definitely underway (has definitely started) = 3; Seems complete = 4; I don't know = 999; Decline to answer = 777
         ph_y_pds_003,     # Skin changes/Pimples: skin has not yet started changing = 1; skin has barely started changing = 2; skin changes are definitely underway (has definitely started) = 3; skin changes seem complete = 4; I don't know = 999; Decline to answer = 777
         ph_y_pds__m_001,  # (Male) Deepening Voice? : voice has not yet started changing = 1; voice has barely started changing = 2; voice changes are definitely underway (has definitely started) = 3; voice changes seem complete = 4; I don't know = 999; Decline to answer = 777
         ph_y_pds__m_002,  # (Male) Facial Hair Growth? : Facial hair not yet started growing = 1; Facial hair has barely started growing = 2; Facial hair has definitely started = 3; Facial hair growth seems complete = 4; I don't know = 999; Decline to answer = 777
         ph_y_pds__m_categ, # (Male) Approximate Pubertal/Tanner Stage: Pre-pubertal = 1; Early pubertal = 2; Mid pubertal = 3; Late pubertal = 4; Post pubertal = 5 
         ph_y_pds__m_mean) # (Male) PDS Value : mean of ph_y_pds 001, 002, 003 and m_001 & m_002

# make human readable
pds <- pds %>%
  rename(interview_datetime = ph_y_pds_dtt,
         interview_age_yrs = ph_y_pds_age,
         growth_spurt = ph_y_pds_001,
         body_hair = ph_y_pds_002,
         skin_pimples = ph_y_pds_003,
         voice_deep = ph_y_pds__m_001,
         facial_hair = ph_y_pds__m_002,
         male_pubertal_stage = ph_y_pds__m_categ,
         male_PDS = ph_y_pds__m_mean)

# merge in sex data
pds_merge <- pds %>%
  left_join(sex, by = "participant_id")


# Set 999s, 777s, and n/a to NA
pds_clean <- pds_merge %>%
  mutate(across(c(growth_spurt, 
                  body_hair, 
                  skin_pimples, 
                  voice_deep, 
                  facial_hair,
                  male_pubertal_stage,
                  male_PDS,
  ), ~case_when(
    . == 999 ~ NA,
    . == 777 ~ NA,
    . == 'n/a' ~ NA,
    TRUE ~ as.numeric(.))))



# Filter for only 10-13 year old males
pds_clean <- pds_clean %>%
  filter(sex == "M",
         interview_age_yrs >= 10,
         interview_age_yrs < 14)

# Create pubertal grouping variable
pds_clean <- pds_clean %>%
  mutate(pubertal_group = ifelse(male_pubertal_stage >= 4.0, "Late/Post", "Early/Mid"))

# Round age up/down for table
pds_clean <- pds_clean %>%
  mutate(interview_age_yrs = floor(interview_age_yrs)) 


#########################
# IN THE BELOW CODE BLOCK
# Count and Export Data
#########################

# Quick table count
table(pds_clean$interview_age_yrs, pds_clean$pubertal_group)

# Age  Early/Mid  Late/Post
table(pds_clean$session_id, pds_clean$pubertal_group)



# Create table dataframe
male_stage_counts <- pds_clean %>%
  count(pubertal_group, interview_age_yrs,name = "n")

# Write to .csv
devpath <- "Insert/Path/Here"
write_csv(male_stage_counts, paste0(devpath, "Male_Pubertal_Stages_6.0.csv"))

