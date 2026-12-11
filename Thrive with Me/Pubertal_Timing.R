###################################
# Pubertal_Timing.R
# Date: 12/11/2026
# Author: Emma Lambert
####################################

# This code is designed to retrospectively assess Thrive with Me participant's pubertal timing. 

# Importing packages
library(tidyverse)
library(quest)
library(psych)

# Setting Working Directory
setwd("Insert/Path/Here")

# Reading in TWM Part 1 Data (This will need to be updated with each new data report)
TWM_Data <- read_csv("")


##################################
# Selecting and Cleaning TWM Data
###################################

# Selecting relevant Demographic columns
sex <- TWM_Data %>%
  select(participant_id, 
         demographics_q9_sex) %>%
  rename(sex = demographics_q9_sex) # Biological Sex

# Make human readable
sex <- sex %>%
  mutate(sex = case_when(
    sex == 1 ~ "F",
    sex == 2 ~ "M"))

# Selecting relevant rPDS columns
rPDS <- TWM_Data %>%
  select(participant_id, 
         rpds_q1_height, # Compared to your peers, would you say that your growth in height was: 1 - Very Late, 2 - Somewhat late, 3 - About Average, 4 - Somewhat early, 5 - Very early
         rpds_q1_confidence, # How confident are you in the accuracy of your above answer? (1 - Not at all confident, 2 - Somewhat confident, 3 - Neutral, 4 - Confident, 5 - Very confident)
         rpds_q2_body_hair, # Compared to your peers, would you say that your body hair ("body hair" means hair any place other than your head, such as under your arms) growth was: 1 - Very Late, 2 - Somewhat late, 3 - About Average, 4 - Somewhat early, 5 - Very early
         rpds_q2_confidence, # How confident are you in the accuracy of your above answer? (1 - Not at all confident, 2 - Somewhat confident, 3 - Neutral, 4 - Confident, 5 - Very confident)
         rpds_q3_puberty, # Compared to your peers, how quickly would you say that you completed puberty? 1 - Very Late, 2 - Somewhat late, 3 - About Average, 4 - Somewhat early, 5 - Very early
         rpds_q3_confidence,# How confident are you in the accuracy of your above answer? (1 - Not at all confident, 2 - Somewhat confident, 3 - Neutral, 4 - Confident, 5 - Very confident)
         berg_kelly_body_devl, # Considering your bodily development, how would you rate yourself compared to your peers: 1 - Very Late, 2 - Somewhat late, 3 - About Average, 4 - Somewhat early, 5 - Very early
         berg_kelly_confidence, # How confident are you in the accuracy of your above answer? (1 - Not at all confident, 2 - Somewhat confident, 3 - Neutral, 4 - Confident, 5 - Very confident)
         rpds_q4_acne, # How old were you when you noticed any skin changes, especially pimples?
         rpds_q4_confidence, # How confident are you in the accuracy of your above answer? (1 - Not at all confident, 2 - Somewhat confident, 3 - Neutral, 4 - Confident, 5 - Very confident)
         rpds_q5_breast_growth, # Females Only: How old were you when your breasts began to grow?
         rpds_q5_confidence,# How confident are you in the accuracy of your above answer? (1 - Not at all confident, 2 - Somewhat confident, 3 - Neutral, 4 - Confident, 5 - Very confident)
         rpds_q6_menarche, # Females Only: How old were you when you started to menstruate?
         rpds_q6_confidence, # How confident are you in the accuracy of your above answer? (1 - Not at all confident, 2 - Somewhat confident, 3 - Neutral, 4 - Confident, 5 - Very confident)
         rpds_q7_reg_cycle, # Females Only: How old were you when you first began to cycle regularly (e.g., a monthly 28-30 day cycle)?
         rpds_q7_confidence, # How confident are you in the accuracy of your above answer? (1 - Not at all confident, 2 - Somewhat confident, 3 - Neutral, 4 - Confident, 5 - Very confident)
         rpds_q8_voice_change, # Males Only: How old were you when you noticed a deepening of your voice?
         rpds_q8_confidence, # How confident are you in the accuracy of your above answer? (1 - Not at all confident, 2 - Somewhat confident, 3 - Neutral, 4 - Confident, 5 - Very confident)
         rpds_q9_facial_hair, # Males Only: How old were you when you began to grow hair on your face?
         rpds_q9_confidence) # How confident are you in the accuracy of your above answer? (1 - Not at all confident, 2 - Somewhat confident, 3 - Neutral, 4 - Confident, 5 - Very confident)

# Make human readable
rPDS <- rPDS %>%
  rename(height_growth = rpds_q1_height,
         height_conf = rpds_q1_confidence,
         body_hair = rpds_q2_body_hair,
         hair_conf = rpds_q2_confidence,
         pubertal_growth = rpds_q3_puberty,
         puberty_conf = rpds_q3_confidence,
         body_devl = berg_kelly_body_devl,
         body_conf = berg_kelly_confidence,
         acne_age = rpds_q4_acne,
         acne_conf = rpds_q4_confidence,
         thelarche_age = rpds_q5_breast_growth,
         thelarche_conf = rpds_q5_confidence,
         menarche_age = rpds_q6_menarche,
         menarche_conf = rpds_q6_confidence,
         reg_cycle_age = rpds_q7_reg_cycle,
         reg_cycle_conf = rpds_q7_confidence,
         voice_change_age = rpds_q8_voice_change,
         voice_conf = rpds_q8_confidence,
         facial_hair_age = rpds_q9_facial_hair,
         facial_hair_conf = rpds_q9_confidence)

# Merge Sex and Pubertal Data
pubertal_timing <- sex %>%
  left_join(rPDS, by = "participant_id")

# Set 999s and 0s to NA
pubertal_timing <- pubertal_timing %>%
  mutate(across(c(acne_age, 
                  menarche_age, 
                  thelarche_age, 
                  reg_cycle_age, 
                  voice_change_age, 
                  facial_hair_age),
    ~case_when(
    . == 999 ~ NA,
    . == 0 ~ NA,
    TRUE ~ as.numeric(.))))

# Set Items with Low Confidence to NA
pubertal_timing <- pubertal_timing %>%
  mutate(height_growth = case_when(height_conf == 1 | is.na(height_conf) ~ NA,
                                   TRUE ~ height_growth),
         body_hair = case_when(hair_conf == 1 | is.na(hair_conf) ~ NA,
                                   TRUE ~ body_hair),
         pubertal_growth = case_when(puberty_conf == 1 | is.na(puberty_conf) ~ NA,
                                   TRUE ~ pubertal_growth),
         body_devl = case_when(body_conf == 1 | is.na(body_conf) ~ NA,
                                   TRUE ~ body_devl),
         acne_age = case_when(acne_conf == 1 | is.na(acne_conf) ~ NA,
                                   TRUE ~ acne_age),
         thelarche_age = case_when(thelarche_conf == 1 | is.na(thelarche_conf) ~ NA,
                                   TRUE ~ thelarche_age),
         menarche_age = case_when(menarche_conf == 1 | is.na(menarche_conf) ~ NA,
                                   TRUE ~ menarche_age),
         reg_cycle_age = case_when(reg_cycle_conf == 1 | is.na(reg_cycle_conf) ~ NA,
                                   TRUE ~ reg_cycle_age),
         voice_change_age = case_when(voice_conf == 1 | is.na(voice_conf) ~ NA,
                                   TRUE ~ voice_change_age),
         facial_hair_age = case_when(facial_hair_conf == 1 | is.na(facial_hair_conf) ~ NA,
                                   TRUE ~ facial_hair_age))

# Counting NAs per Item
table(is.na(pubertal_timing$height_growth))
# n = 1
table(is.na(pubertal_timing$body_hair))
# n = 0
table(is.na(pubertal_timing$pubertal_growth))
# n = 2
table(is.na(pubertal_timing$body_devl))
# n = 3
table(is.na(pubertal_timing$acne_age))
# n = 4
table(pubertal_timing$thelarche_age[pubertal_timing$sex == "F"], useNA = "always")
# n = 10
table(pubertal_timing$menarche_age[pubertal_timing$sex == "F"], useNA = "always")
# n = 4
table(pubertal_timing$reg_cycle_age[pubertal_timing$sex == "F"], useNA = "always")
# n = 13
table(pubertal_timing$voice_change_age[pubertal_timing$sex == "M"], useNA = "always")
# n = 3
table(pubertal_timing$facial_hair_age[pubertal_timing$sex == "M"], useNA = "always")
# n = 0

# Reverse coding perceived items (e.g., higher scores indicate later timing)
per_cols <- c('height_growth', 
              'body_hair', 
              'pubertal_growth', 
              'body_devl')  
  
pubertal_timing <- pubertal_timing %>%
  mutate(across(all_of(per_cols), ~ 6 - .))


##########################
# Calculating rPDS values
##########################

# Perceived Pubertal Timing
pubertal_timing <- pubertal_timing %>%
  rowwise() %>%
  mutate(perceived_timing = sum(height_growth, body_hair, pubertal_growth, body_devl)) %>%
  mutate(num_items = sum(!is.na(height_growth),
                         !is.na(body_hair),
                         !is.na(pubertal_growth),
                         !is.na(body_devl))) %>%
  mutate(perceived_timing = perceived_timing / num_items) %>%
  mutate(perceived_timing = if_else(is.nan(perceived_timing), NA, perceived_timing))

# Sample Relative Pubertal Timing 

# Calculating Cronbach's Alpha of Relative Timing Scale
rel_tim_scale_f <- pubertal_timing %>%
  select(acne_age,
         thelarche_age,
         menarche_age) %>%
   drop_na()
alpha(rel_tim_scale_f)
# variable        raw_alpha
# acne_age        0.72
# thelarche_age   0.54
# menarche_age    0.63

rel_tim_scale_m <- pubertal_timing %>%
  select(acne_age,
         voice_change_age,
         facial_hair_age) %>%
  drop_na()
alpha(rel_tim_scale_m)
# variable           raw_alpha
# acne_age           0.53
# voice_change_age   0.57
# facial_hair_age    0.82

# Z-Scoring Milestone Ages
pubertal_timing <- pubertal_timing %>%
  group_by(sex) %>%
    mutate(acne_zscore = as.numeric(scale(acne_age)))

pubertal_timing <- pubertal_timing %>%
  mutate(thelarche_zscore = as.numeric(scale(thelarche_age)),
         menarche_zscore = as.numeric(scale(menarche_age)),
         reg_cycle_zscore = as.numeric(scale(reg_cycle_age)),
         voice_change_zscore = as.numeric(scale(voice_change_age)),
         facial_hair_zscore = as.numeric(scale(facial_hair_age)))

# Creating Sex-Specific Relative Timing Scores
pubertal_timing <- pubertal_timing %>%
  mutate(relative_timing_f = acne_zscore + thelarche_zscore + menarche_zscore / 3)

pubertal_timing <- pubertal_timing %>%
  mutate(relative_timing_m = acne_zscore + voice_change_zscore + facial_hair_zscore / 3)


################################
# Pubertal Timing Categorization
################################

# Mean and SD Variables
mean_f <- mean(pubertal_timing$relative_timing_f, na.rm = TRUE)
sd_f <- sd(pubertal_timing$relative_timing_f, na.rm = TRUE)

# Female Pubertal Categorization
pubertal_timing <- pubertal_timing %>%
  mutate(pubertal_categorization_f = case_when(
    is.na(relative_timing_f) ~ NA,
    relative_timing_f <= mean_f - sd_f ~ "Early",
    relative_timing_f >= mean_f + sd_f ~ "Late",
    TRUE ~ "Average"))

# Counts of each Time Category
table(pubertal_timing$pubertal_categorization_f)
# Average   Early    Late 
#    67      16      16 

# Missing 13 females, why?
# NA Values for Acne: n = 3
# NA Values for Thelarche: n = 10

# Mean and SD Variables
mean_m <- mean(pubertal_timing$relative_timing_m, na.rm = TRUE)
sd_m <- sd(pubertal_timing$relative_timing_m, na.rm = TRUE)

# Male Pubertal Categorization
pubertal_timing <- pubertal_timing %>%
  mutate(pubertal_categorization_m = case_when(
    is.na(relative_timing_m) ~ NA,
    relative_timing_m <= mean_m - sd_m ~ "Early",
    relative_timing_m >= mean_m + sd_m ~ "Late",
    TRUE ~ "Average"))

# Counts of each Time Category
table(pubertal_timing$pubertal_categorization_m)
# Average   Early    Late 
#    26       5       6 

# Missing 3 males, why?
# NA Values for Voice Change: n = 3

#################
# Writing to CSV
#################

# Setting Output Directory
setwd("Insert/Path/Here")

# Female Timing CSV
pubertal_timing_f <- pubertal_timing %>%
  filter(sex == "F") %>%
  select(participant_id, 
         sex,
         height_growth,
         height_conf,
         body_hair,
         hair_conf,
         pubertal_growth,
         puberty_conf,
         body_devl,
         body_conf,
         acne_age,
         acne_conf,
         thelarche_age,
         thelarche_conf,
         menarche_age,
         menarche_conf,
         reg_cycle_age,
         reg_cycle_conf,
         perceived_timing,
         acne_zscore,
         thelarche_zscore,
         menarche_zscore,
         reg_cycle_zscore,
         relative_timing_f,
         pubertal_categorization_f)

write_csv(pubertal_timing_f,'')

# Male Timing CSV
pubertal_timing_m <- pubertal_timing %>%
  filter(sex == "M") %>%
  select(participant_id, 
         sex,
         height_growth,
         height_conf,
         body_hair,
         hair_conf,
         pubertal_growth,
         puberty_conf,
         body_devl,
         body_conf,
         acne_age,
         acne_conf,
         acne_zscore,
         voice_change_age,
         voice_conf,
         voice_change_zscore,
         facial_hair_age,
         facial_hair_conf,
         facial_hair_zscore,
         relative_timing_m,
         pubertal_categorization_m)

write_csv(pubertal_timing_m,'')


 
