##############################
# Exercise Plotting
# Author: Emma Lambert
# Date: 10/22/2026
##############################

# Import libraries 
library(tidyverse)
library(metaviz)
library(psych)


# Define path
pathway <- "Insert/Path/Here"

# Read in .csv
ex_review <- read_csv(paste0(pathway, 'exercise_review.csv'))

# Creating seperate data frames
pos_symp <- ex_review %>%
     filter(Outcome == "Positive Symptoms")
neg_symp <- ex_review %>%
     filter(Outcome == "Negative Symptoms")
cognition <- ex_review %>%
     filter(Outcome == "Cognition")
neurodev <- ex_review %>%
  filter(!is.na(Neurodevelopmental_Function))
dyscon <- ex_review %>%
  filter(Outcome %in% c("Connectivity", "Dysconnectivity"))
cogdys <- ex_review %>%
  filter(!is.na(Cognitive_Function))

# Building numeric vector for viz_forest
posdata <-as.matrix(pos_symp[,c("Z", "SE")])
negdata <- as.matrix(neg_symp[, c("Z","SE")])
cogdata <- as.matrix(cognition[,c("Z", "SE")])
devdata <- as.matrix(neurodev[,c("Z", "SE")])
dysdata <- as.matrix(dyscon[,c("Z", "SE")])
cogdysdata <- as.matrix(cogdys[,c("Z", "SE")])

# Calculating average effect size for each outcome

################ Positive (All Populations) ################
describe(pos_symp)
mean(pos_symp$Z)
# Fisher's Z Mean (SD): -0.15 (0.26)

pos_symp_aero <- pos_symp %>%
  filter(Exercise_Type == "Aerobic")
mean(pos_symp_aero$Z)
# Fisher's Z Mean: -0.1930338 (0.24)

pos_symp_yoga <- pos_symp %>%
  filter(Exercise_Type == "Yoga")
mean(pos_symp_yoga$Z)
# Fisher's Z Mean (SD): -0.1375183 (0.33)

pos_symp_endu <- pos_symp %>%
  filter(Exercise_Type == "Endurance")
mean(pos_symp_endu$Z)
# Fisher's Z Mean (SD): -0.366738 (0.08)

pos_symp_pha <- pos_symp %>%
  filter(Exercise_Type == "Physical Activity Level")
mean(pos_symp_pha$Z)
# Fisher's Z Mean (SD): -0.07427664 (0.12)

pos_symp_res <- pos_symp %>%
  filter(Exercise_Type == "Resistance Training")
mean(pos_symp_res$Z)
# Fisher's Z Mean (SD): 0.1845945 (0.14)


# CHR #
pos_symp_chr <- pos_symp %>%
  filter(Diagnosis == "CHR")
mean(pos_symp_chr$Z)
# Fisher's Z Mean: -0.1928262 

# FEP #
pos_symp_fep <- pos_symp %>%
  filter(Diagnosis == "FEP")
mean(pos_symp_fep$Z)
# Fisher's Z Mean: -0.2826572

# SCZ #
pos_symp_scz <- pos_symp %>%
  filter(Diagnosis == "Schizophrenia")
mean(pos_symp_scz$Z)
# Fisher's Z Mean: -0.1253008


########### Negative (All Populations ###############
describe(neg_symp)
# Fisher's Z Mean (SD): -0.29 (0.27)

neg_symp_aero <- neg_symp %>%
  filter(Exercise_Type == "Aerobic")
describe(neg_symp_aero)
# Fisher's Z Mean (SD): -0.25 (0.27)

neg_symp_yoga <- neg_symp %>%
  filter(Exercise_Type == "Yoga")
describe(neg_symp_yoga)
# Fisher's Z Mean (SD): -0.40 (0.31)

neg_symp_endu <- neg_symp %>%
  filter(Exercise_Type == "Endurance")
describe(neg_symp_endu)
# Fisher's Z Mean (SD): -0.43 (0.01)

neg_symp_pha <- neg_symp %>%
  filter(Exercise_Type == "Physical Activity Level")
describe(neg_symp_pha)
# Fisher's Z Mean (SD): -0.25 (0.12)

neg_symp_res <- neg_symp %>%
  filter(Exercise_Type == "Resistance Training")
describe(neg_symp_res)
# Fisher's Z Mean (SD): -0.50 (0.00)

############# Cognitive (All Populations) ##############
describe(cognition)
mean(cognition$Z)
# Fisher's Z Mean (SD): 0.28 (0.19)

# Cognitive Benefits
cognition_ps <- cognition %>%
  filter(Cognition_Domain == "Processing Speed")
mean(cognition_ps$Z)
# Fisher's Z Mean: 0.2558774

cognition_ef <- cognition %>%
  filter(Cognition_Domain == "Executive Function")
mean(cognition_ef$Z)
# Fisher's Z Mean: 0.2300842

cognition_wm <- cognition %>%
  filter(Cognition_Domain == "Working Memory")
mean(cognition_wm$Z)
# Fisher's Z Mean: 0.2558774

cognition_stm <- cognition %>%
  filter(Cognition_Domain == "Short-term Memory")
mean(cognition_stm$Z)
# Fisher's Z Mean: 0.2558774

cognition_stm <- cognition %>%
  filter(Cognition_Domain %in% c("Short-term Memory", "Verbal Short-term Memory"))
mean(cognition_stm$Z)
# Fisher's Z Mean: 0.2658917

# Types of Exercise
cognition_aero <- cognition %>%
  filter(Exercise_Type == "Aerobic")
describe(cognition_aero)
# Fisher's Z Mean (SD): 0.29 (0.19)

cognition_yoga <- cognition %>%
  filter(Exercise_Type == "Yoga")
describe(cognition_yoga)
# Fisher's Z Mean (SD): 0.20 (0.13)

cognition_endu <- cognition %>%
  filter(Exercise_Type == "Endurance")
describe(cognition_endu)
# Fisher's Z Mean (SD): 0.31 (0.01)

cognition_res <- cognition %>%
  filter(Exercise_Type == "Resistance Training")
describe(cognition_res)
# Fisher's Z Mean (SD): 0.23 (0.02)


######### Positive Symptom Plotting #########
# Setting factor levels
exercise_type_pos <- factor(
  pos_symp$Exercise_Type,
  levels = c(
    "Aerobic",
    "Yoga",
    "Physical Activity Level",
    "Tai-chi",
    "Endurance",
    "Resistance Training"))

# Color-coordinating columns
exercise_cols <- c(
   "Aerobic" = "red",
    "Yoga" = "coral",
    "Physical Activity Level" = "orange",
    "Tai-chi" = "gold",
    "Endurance" = "yellow",
    "Resistance Training" = "pink1")

# Creating a Study Table to display Methods
positive_table <- data.frame(
  Author = pos_symp[, "Author_Name"],
  Exercise = pos_symp[, "Exercise_Type"],
  Diagnosis = pos_symp[, "Diagnosis"],
  Measure = pos_symp[, "Measure_Used"],
  Effect_Type = pos_symp[, "Effect_Type"])

# Plotting all Positive Symptom data and grouping by Exercise
pos_symp <- viz_forest(
   x = posdata,
   group = exercise_type_pos,
   study_labels = pos_symp$Author_Name,
   summary_label = levels(exercise_type_pos),
   table_headers = c("Author", "Type of Exercise", "Diagnosis", "Measure Used", "Effect Type"),
   xlab = "Fisher's Z",
   study_table = positive_table,
   text_size = 11, 
   col = exercise_cols[as.character(exercise_type_pos)],
   summary_col = c("red","coral" ,"orange", "gold" ,"yellow", "pink1")) +
   ggtitle("Positive Symptom Benefit by Type of Exercise Intervention") +
   theme(plot.title = element_text(hjust = .5, size = 30, face = "bold"))

ggsave(filename = paste0(pathway,"Positive Symptom Benefit by Type of Exercise Intervention.png"), plot = pos_symp, width = 50, height = 35, limitsize = FALSE)




######### Negative Symptom Plotting #########

# Setting factor levels
Exercise_Type_neg <- factor(
  neg_symp$Exercise_Type,
  levels = c(
    "Aerobic",
    "Yoga",
    "Physical Activity Level",
    "Tai-chi",
    "Endurance",
    "Resistance Training"))
   

# Color-coordinating columns
exercise_cols <- c(
  "Aerobic" = "darkgreen",
  "Yoga" = "green",
  "Physical Activity Level" = "turquoise",
  "Tai-chi" = "blue",
  "Endurance" = "violet",
  "Resistance Training" = "purple")

# Creating a Study Table to display Methods
neg_table <- data.frame(
  Author = neg_symp[, "Author_Name"],
  Exercise = neg_symp[, "Exercise_Type"],
  Diagnosis = neg_symp[, "Diagnosis"],
  Measure = neg_symp[, "Measure_Used"],
  Effect_Type = neg_symp[, "Effect_Type"])

# Plotting all Negative Symptom data and grouping by Exercise
neg_symp <- viz_forest(
  x = negdata,
  group = Exercise_Type_neg,
  study_labels = neg_symp$Author_Name,
  summary_label = levels(Exercise_Type_neg),
  table_headers = c("Author", "Type of Exercise", "Diagnosis", "Measure Used", "Effect Type"),
  xlab = "Fisher's Z",
  study_table = neg_table,
  text_size = 11, 
  col = exercise_cols[as.character(Exercise_Type_neg)],
  summary_col = c("darkgreen","green", "turquoise", "blue", "violet", "purple")) +
  ggtitle("Negative Symptom Benefit by Type of Exercise Intervention") +
  theme(plot.title = element_text(hjust = .5, size = 30, face = "bold"))

ggsave(filename = paste0(pathway,"Negative Symptom Benefit by Type of Exercise Intervention.png"), plot = neg_symp, width = 50, height = 35, limitsize = FALSE)


######### Cognitive Plotting #########

# Setting factor levels
measure_type_cog <- factor(
  cognition$Cognition_Domain,
  levels = c(
    "Composite",
    "Processing Speed",
    "Short-term Memory",
    "Working Memory",
    "Spatial Memory",
    "Executive Function",
    "Verbal Short-term Memory",
    "Verbal Learning"))

# Color-coordinating columns
cog_cols <- c(
  "Composite" = "red",
  "Processing Speed" = "orange",
  "Short-term Memory" = "yellow",
  "Working Memory" = "springgreen",
  "Executive Function" = "turquoise",
  "Verbal Short-term Memory" = "blue",
  "Verbal Learning" = "purple")

# Creating a Study Table to display Methods
cog_table_2 <- data.frame(
  Author = cognition[, "Author_Name"],
  Exercise = cognition[, "Exercise_Type"],
  Diagnosis = cognition[, "Diagnosis"],
  Measure = cognition[, "Measure_Used"],
  Domain = cognition[, "Cognition_Domain"],
  Effect_Type = cognition[, "Effect_Type"])

# Plotting all Cognitive data and grouping by Domain
cog_ben <- viz_forest(
  x = cogdata,
  group = measure_type_cog,
  study_labels = cognition$Author_Name,
  summary_label = levels(measure_type_cog),
  table_headers = c("Author", "Type of Exercise", "Diagnosis", "Measure Used", "Cognitive Domain", "Effect Type"),
  xlab = "Fisher's Z",
  study_table = cog_table_2,
  text_size = 11, 
  col = cog_cols[as.character(measure_type_cog)],
  summary_col = c("red", "orange", "yellow", "springgreen", "turquoise", "blue", "purple")) +
  ggtitle("Cognitive Benefits by Domain of Cognition") +
  theme(plot.title = element_text(hjust = .5, size = 30, face = "bold"))

ggsave(filename = paste0(pathway,"Cognitive Benefits by Domain of Cognition.png"), plot = cog_ben, width = 55, height = 35, limitsize = FALSE)

######### Neurodevelopmental Model Plotting #########

# Setting factor levels
outcome_type <- factor(
  neurodev$Outcome,
  levels = c(
    "Volume",
    "Connectivity", 
    "Inflammation",
    "Cortisol"))

# Color-coordinating columns
outcome_cols <- c(
  "Volume" = "lightgreen",
  "Connectivity" = "lightgoldenrod1",
  "Inflammation" = "lightsalmon",
  "Cortisol" = "lightpink")

# Creating a Study Table to display Methods
dev_table <- data.frame(
  Author = neurodev[, "Author_Name"],
  Exercise = neurodev[, "Exercise_Type"],
  Diagnosis = neurodev[, "Diagnosis"],
  Outcome = neurodev[, "Outcome"],
  Function = neurodev[, "Neurodevelopmental_Function"],
  Effect_Type = neurodev[, "Effect_Type"])

# Plotting all Neurodevelopmemtal data and grouping by Function
neuro_dev <- viz_forest(
  x = devdata,
  group = outcome_type,
  study_labels = neurodev$Author_Name,
  summary_label = levels(outcome_type),
  table_headers = c("Author", "Type of Exercise", "Diagnosis", "Outcome", "Neurodevelopmental Function", "Effect Type"),
  xlab = "Fisher's Z",
  study_table = dev_table,
  text_size = 11, 
  col = outcome_cols[as.character(outcome_type)],
  summary_col = c("lightgreen", "lightgoldenrod1", "lightsalmon", "lightpink")) +
  ggtitle("Neurodevelopmental Model") +
  theme(plot.title = element_text(hjust = .5, size = 30, face = "bold"))

ggsave(filename = paste0(pathway,"Neurodevelopmental Model.png"), plot = neuro_dev, width = 55, height = 35, limitsize = FALSE)


######### Dysconnectivity Model Plotting #########

# Setting factor levels
outcome_type <- factor(
  dyscon$Outcome,
  levels = c(
    "Connectivity", 
    "Dysconnectivity"))

# Color-coordinating columns
outcome_cols <- c(
  "Connectivity" = "blue",
  "Dysconnectivity" = "red")

# Creating a Study Table to display Methods
dys_table <- data.frame(
  Author = dyscon[, "Author_Name"],
  Exercise = dyscon[, "Exercise_Type"],
  Diagnosis = dyscon[, "Diagnosis"],
  Outcome = dyscon[, "Outcome"],
  Function = dyscon[, "Connectivity_Function"],
  Effect_Type = dyscon[, "Effect_Type"])

# Plotting all Dysconnectivity data and grouping by Function
dyscon_plot <- viz_forest(
  x = dysdata,
  group = outcome_type,
  study_labels = dyscon$Author_Name,
  summary_label = levels(outcome_type),
  table_headers = c("Author", "Type of Exercise", "Diagnosis", "Outcome", "Connectivity Function", "Effect Type"),
  xlab = "Fisher's Z",
  study_table = dys_table,
  text_size = 10, 
  col = outcome_cols[as.character(outcome_type)],
  summary_col = c("blue", "red")) +
  ggtitle("Dysconnectivity Model") +
  theme(plot.title = element_text(hjust = .5, size = 35, face = "bold"))

ggsave(filename = paste0(pathway,"Dysconnectivity Model.png"), plot = dyscon_plot, width = 60, height = 38, limitsize = FALSE)


# Ugly draft
viz_forest(
  x = dysdata,
  study_labels = dyscon$Author_Name,
  xlab = "Fisher's Z",
  study_table = dys_table) +
    ggtitle("Dysconnectivity Model") +
    theme(plot.title = element_text(hjust = .5, face = "bold"))

######### Cognitive Dysmetria Model Plotting #########

# Setting factor levels
outcome_type <- factor(
  cogdys$Outcome,
  levels = c(
    "Connectivity",
    "Cognition"))

# Color-coordinating columns
outcome_cols <- c(
  "Connectivity" = "magenta",
  "Cognition" = "purple")

# Creating a Study Table to display Methods
cogdys_table <- data.frame(
  Author = cogdys[, "Author_Name"],
  Exercise = cogdys[, "Exercise_Type"],
  Diagnosis = cogdys[, "Diagnosis"],
  Outcome = cogdys[, "Outcome"],
  Function = cogdys[, "Cognitive_Function"],
  Effect_Type = cogdys[, "Effect_Type"])

# Plotting all Cognitive Dysmetria data and grouping by Outcome
cogdys_plot <- viz_forest(
  x = cogdysdata,
  group = outcome_type,
  study_labels = cogdys$Author_Name,
  summary_label = levels(outcome_type),
  table_headers = c("Author", "Type of Exercise", "Diagnosis", "Outcome", "Cognitive Dysmetria Function", "Effect Type"),
  xlab = "Fisher's Z",
  study_table = cogdys_table,
  text_size = 11, 
  col = outcome_cols[as.character(outcome_type)],
  summary_col = c("magenta", "purple")) +
  ggtitle("Cognitive Dysmetria Model") +
  theme(plot.title = element_text(hjust = .5, size = 35, face = "bold"))

ggsave(filename = paste0(pathway,"Cognitive Dysmetria Model.png"), plot = cogdys_plot, width = 60, height = 38, limitsize = FALSE)
