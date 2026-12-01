#############################################################
# Effect Size Transformations and Standard Error Calculations
# Author: Emma Lambert and Catherine Koy
# Date: 9/1/2026

# Edited by Linda Zhang on 9/4/2026 for:
# 1) Removed negative signs from codes converting OR but left the comments; 
#     including Pries et al. 2025 and Yuan et al., 2023
# 2) For Barrau-Sastre et al paper, TBD for how to convert it (and whether we need it)
# 3) For the Larson et al. 2025 paper for negative binomial multilevel model, 
#     currently using correlation coeff from Table 2, assuming with continuous 
#     pubertal timing var (might want to inquire if want categorical)
##############################################################

### Negative Signs have been added/removed to aid in directionality where needed ###

# Import Libraries
library(esc)
library(effectsize)
library(psychometric)
library(metafor)

# 0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0

# Correlation Coefficient (r) to Fisher's Z (Hochman & Lewine, 2004) 
# Total Sample (N = 64)
convert_r2z(0.26)       # Age at first hospitalization
# Fisher's Z = 0.2661084
convert_r2z(0.26)       # Age at first symptom
# Fisher's Z = 0.2661084
convert_r2z(0.105)      # Total SAPS
# Fisher's Z = 0.1053884
convert_r2z(0.237)      # Total SANS
# Fisher's Z = 0.2415932

# Restricted Sample (n = 57)   
convert_r2z(0.082)      # Age at first hospitalization
# Fisher's Z = 0.08218453
convert_r2z(0.163)      # Age at first symptom
# Fisher's Z = 0.164467
convert_r2z(0.156)      # Total SAPS
# Fisher's Z = 0.1572843
convert_r2z(0.324)      # Total SANS
# Fisher's Z = 0.3361098

# Calculating Standard Error of Fisher's Z Prime (Hochman & Lewine, 2004)
# Total Sample (N = 64)
SEz(64)
# Standard Error of Fishers z prime: 0.1280369
# Restricted Sample (n = 57)   
SEz(57)
# Standard Error of Fisher's z prime: 0.1360828

# 0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0

# Correlation Coefficient (r) to Fisher's Z (Kilicaslan et al., 2014)     
# Removed negative sign to aid in directionality 
convert_r2z(0.375)    # Age at first odd behavior
# Fisher's Z = 0.3942287
convert_r2z(0.382)    # Age at first psychotic symptom
# Fisher's Z = 0.4023993
convert_r2z(0.215)    # Age at first hospitalization
# Fisher's Z = 0.2184078

# Calculating Standard Error of Fisher's Z Prime (Kilicaslan et al., 2014)
SEz(259)
# Standard Error of Fisher's z prime: 0.0625

# 0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0

# Correlation Coefficient (r) to Fisher's Z (Cohen et al., 1999)
# Removed negative sign to aid in directionality 
convert_r2z(0.31)        # Age at first odd behavior (F)
# Fisher's Z = 0.3205454
convert_r2z(0.55)        # Age at first psychotic symptom (F)
# Fisher's Z = 0.6183813
convert_r2z(0.57)        # Age at first hospitalization (F) 
# Fisher's Z = 0.6475228

# Calculating Standard Error of Fisher's Z (Cohen et al., 1999)
SEz(35) 
# Standard Error of Fisher's z prime: 0.1767767

# Correlation Coefficient (r) to Fisher's Z (Cohen et al., 1999) - MALES
# Signs kept as reported in the paper 
convert_r2z(0.18)        # Age at first odd behavior (M)
# Fisher's Z = 0.1819827
convert_r2z(0.11)        # Age at first psychotic symptom (M)
# Fisher's Z = 0.1104469
convert_r2z(0.26)        # Age at first hospitalization (M)
# Fisher's Z = 0.2661084

# Calculating Standard Error of Fisher's Z (Cohen et al., 1999)
# Males (n = 45)
SEz(45)
# Standard Error of Fisher's z prime: 0.1543033

# 0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0
# Added negative sign to aid in directionality 
# Beta Coefficient to Standardized Mean Difference (Larson et al., 2025)
esc_beta(beta = -0.31,      # PQ-BC PLE Frequency Score
         sdy = 2.70,        # SD of Total PLEs, Year 3
         grp1n = 915,       # Early Pubertal Timing Group (F)    
         grp2n = 3770,      # Total Sample Size
         es.type = "r")

# Correlation Coefficient = -0.3099

esc_beta(beta = -0.42,      # PQ-BC PLE Distress Score
         sdy = 7.67,        # SD of Total PLEs, Year 3
         grp1n = 915,       # Early Pubertal Timing Group (F)    
         grp2n = 3770,      # Total Sample Size
         es.type = "r")
# Correlation Coefficient = -0.4199


# Correlation Coefficient to Fisher's Z (Larson et al., 2025)
convert_r2z(-0.3099956) # PQ-BC PLE Frequency Score
# Fisher's Z = -0.3205405
convert_r2z(-0.4199) # PQ-BC PLE Distress Score
# Fisher's Z = -0.4475706

# UPDATED Table 2 Correlation Coefficient to Fisher's Z (Larson et al., 2025)
convert_r2z(-0.17) # PQ-BC PLE Frequency Score
# Fisher's Z = -0.1716667

# Calculating Standard Error of Fisher's Z Prime (Larson et al., 2025)
SEz(915)
# Standard Error of Fisher's z prime: 0.03311331

# 0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0
# Added negative sign to aid in directionality 
# Odds Ratio to Standardized Mean Difference (d) (Pries et al., 2025)
oddsratio_to_d(
  OR = 0.68,   # PQ-BC PLE Score
  log = FALSE) # Model 1 
# Standardized Mean Difference = -0.2126269
# Can't calculate p0, used estimate from R package

oddsratio_to_d(
  OR = 0.77,  # PQ-BC PLE Score
  log = FALSE) # Model 2
# Standardized Mean Difference = -0.1440979
# Can't calculate p0, used estimate from R package

# Standardized Mean Difference (d) to Correlation Coefficient 
d_to_r(-0.2126269) # Model 1
# Correlation Coefficient = -0.1057177
d_to_r(-0.1440979) # Model 2
# Correlation Coefficient = -0.07186267

# Correlation Coefficient to Fisher's Z (Pries et al., 2025)
convert_r2z(-0.1057177)      # Model 1
# Fisher's Z: -0.1061142
convert_r2z(-0.07186267)      # Model 2
# Fisher's Z: -0.07198676

# Calculating Standard Error of Fisher's Z Prime (Pries et al., 2025)
SEz(2947) #individuals who had reached menarche
# Standard Error of Fisher's z prime: 0.01843024

# 0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0

# Partial Eta-squared to Standardized Mean Difference (Barrau-Sastre et al., 2022)
pes_to_cohens_d = function(pes, n) sqrt( ((n-1)/n) * (pes/(1-pes))) # Creating function
pes_to_cohens_d(0.142, 42)        # PSYRATS Hallucinations
# Standardized Mean Difference = 0.4019461
pes_to_cohens_d(0.097, 42)       # PSYRATS Delusions
# Standardized Mean Difference = 0.3238242
pes_to_cohens_d(0.114, 42)      # PANSS: Positive
# Standardized Mean Difference = 0.3544075
pes_to_cohens_d(0.037, 42)     # PANSS: Negative
# Standardized Mean Difference = 0.1936667
pes_to_cohens_d(0.042, 42)    # PANSS: General
# Standardized Mean Difference = 0.2068756

# Cohen's d to Correlation Coefficient??
d_to_r(0.4019461, 42)        # PSYRATS Hallucinations
# Correlation Coefficient = 0.1993274
d_to_r(0.3238242, 42)       # PSYRATS Delusions
# Correlation Coefficient = 0.1617177
d_to_r(0.3544075, 42)      # PANSS: Positive
# Correlation Coefficient = 0.1765349
d_to_r(0.1936667, 42)     # PANSS: Negative
# Correlation Coefficient = 0.0975398
d_to_r(0.2068756, 42)    # PANSS: General
# Correlation Coefficient = 0.1041226

# Correlation Coefficient to Fisher's Z (Barrau-Sastre et al., 2022)
convert_r2z(0.137)           # Age at illness onset
# Fisher's Z = 0.1378669
convert_r2z(0.1993274)      # PSYRATS Hallucinations 
# Fisher's Z = 0.202032
convert_r2z(0.1617177)      # PSYRATS Delusions
# Fisher's Z = 0.16315
convert_r2z(0.1765349)      # PANSS: Positive
# Fisher's Z = 0.1784039
convert_r2z(0.0975398)      # PANSS: Negative
# Fisher's Z = 0.09785091
convert_r2z(0.1041226)      # PANSS: General
# Fisher's Z = 0.1045013

# Calculating Standard Error of Fisher's Z Prime (Barrau-Sastre et al., 2022)
SEz(42)
# Standard Error of Fisher's z prime: 0.1601282

# 0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0
# Added negative sign to aid in directionality 
# Odds Ratio to Standardized Mean Difference (d) (Yuan et al., 2023)
oddsratio_to_d(
    OR = 2.31,
    log = FALSE)
# Can't calculate p0, used estimate from R package
# Standardized Mean Difference = 0.4615988

# Standardized Mean Difference (d) to Correlation Coefficient (Yuan et al., 2023)
d_to_r(0.4615988, 112, 824)
# Correlation Coefficient = -0.1483186

# Correlation Coefficient (r) to Fisher's Z (Yuan et al., 2023)
convert_r2z(0.1483186)
# Fisher's Z = -0.1494208

# Calculating Standard Error of Fisher's Z Prime (Yuan et al., 2023)
SEz(936)
# Standard Error of Fisher's z prime: 0.03273853

# 0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0
# Added negative sign to aid in directionality 
# F-Value to Standardized Mean Difference (d) (Yazici et al., 2013)
esc_f(f = 1.40, # Onset of illness
      grp1n = 20, # Onset before 16
      grp2n = 41, # Onset after 16
      es.type = "d")
# Standardized Mean Difference = 0.3227

# Standardized Mean Difference (d) to Correlation Coefficient (Yazici et al., 2013)
d_to_r(0.3227, 20, 41)
#Correlation Coefficient = 0.152238

# Correlation Coefficient (r) to Fisher's Z (Yazici et al., 2013)
convert_r2z(-0.152238)
# Fisher's Z = -0.1534307

# Calculating Standard Error of Fisher's Z Prime
# Schizophrenia Group (n = 61)
SEz(61)
# Standard Error of Fisher's z prime: 0.1313064

# 0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0

# Correlation Coefficient (r) to Fisher's Z (Frazier et al., 1997)
# Signs kept as reported in the paper

# Girls: age at menarche and age of onset of psychosis (n = 10)  
convert_r2z(0.08)         # Age at menarche (F)
# Fisher's Z = 0.08017133

# Girls: age at development of secondary sex characteristics (n = 13)
convert_r2z(0.44)         # Age of onset of psychosis (F), outlier removed (n = 12)
# Fisher's Z = 0.4722308

# Boys: age at development of secondary sex characteristics (n = 14)
convert_r2z(-0.17)        # Age of onset of psychosis (M)
# Fisher's Z = -0.1716667

# Calculating Standard Error of Fisher's Z Prime (Frazier et al., 1997)
SEz(10)   # Menarche (F)
# Standard Error of Fisher's z prime: 0.3779645

SEz(12)   # Secondary sex characteristics (F), outlier removed
# Standard Error of Fisher's z prime: 0.3333333

SEz(14)   # Secondary sex characteristics (M)
# Standard Error of Fisher's z prime: 0.3015113

# 0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0
# Added negative sign to aid in directionality 
# Correlation Coefficient (r) to Fisher's Z (Galdos et al., 1993)    
convert_r2z(-0.54)            # Age at first psychotic symptom
# Fisher's Z = -0.6041556

# Calculating Standard Error of Fisher's Z Prime (Galdos et al., 1993)    
# Menarche group (n = 32)
SEz(32)
# Standard Error of Fisher's z prime: 0.1856953

# 0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0

# Correlation Coefficient (r) to Fisher's Z (Rubio-Abadal et al., 2014)
# Removed negative sign to aid in directionality 
convert_r2z(0.061)         # Age at first psychotic symptom
# Fisher's Z = 0.06107583
convert_r2z(0.059)         # Age at first psychiatry contact
# Fisher's Z = 0.0590686
convert_r2z(0.036)        # Age at first hospitalization
# Fisher's Z = 0.03601556
convert_r2z(0.054)         # PANSS Total Score
# Fisher's Z = 0.05405258

# Calculating Standard Error of Fisher's Z Prime (Rubio-Abadal et al., 2014)
SEz(42)
# Standard Error of Fisher's z prime: 0.1601282
SEz(39) # Age at first hospitalization
# Standard Error of Fisher's z prime: 0.1666667

# 0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0

# Correlation Coefficient (r) to Fisher's Z (Ruiz et al., 2000)
convert_r2z(0.076)            # Age at illness onset
# Fisher's Z = 0.07614683

# Calculating Standard Error of Fisher's Z Prime (Ruiz et al., 2000)
SEz(105)
# Standard Error of Fisher's z prime: 0.09901475

# 0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0

# T-Value to Correlation Coefficient (r) (Damme et al., 2024)
# Added negative sign to aid in directionality 
esc_t(
  t = 4.64,
  totaln = 4422,
  es.type = "r") #OG Model
# Correlation Coefficient = 0.0696
# Fisher's Z = 0.0697

esc_t(
  t = 4.95,
  totaln = 4422,
  es.type = "r") #Moderation Model
# Correlation Coefficient = 0.0742
# Fisher's Z = 0.0744

# Calculating Standard Error of Fisher's Z Prime (Damme et al., 2024)
SEz(4422)
# Standard Error of Fisher's z prime: 0.01504312

# 0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0-> C.K.

# T-Value to Effect Size (r) (Damme et al., 2020)
esc_t(
  t = 0.57,
  totaln = 60,
  es.type = "r") #age at menarche between groups
# Effect Size = 0.8858
# Fisher's Z = 0.0748

esc_t(
  t = 0.86,
  totaln = 60,
  es.type = "r") #time since menarche
# Effect Size = 0.1122
# Fisher's Z = 0.1127

# Calculating Standard Error of Fisher's Z Prime (Damme et al., 2020)
SEz(60)
# Standard Error of Fisher's z prime: 0.1324532

# 0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0

# Calculate Pooled Standard Deviation (John H. Gruzelier, Jochen Kaiser, 1999)
# Formula: SDPooled =√(n1-1)*s1^2 + (n2-1)*s2^2 + (n3-1)*s2^3/ (n1+n2_n3-3)
# n is sample size and s is standard deviation

#Females: early: M = 35.18 (12.63); average: M = 27.50 (12.60); late: M = 33.08 (10.26)
#Males: early: M = 28.55 (14.99); average: M = 28.73 (13.10); late: M = 34.45 (13.40)
#N= 95 (female N = 51, male N = 44)

SDpooled_female_pub <- sqrt(((51-1)*35.18^2 + (51-1)*27.50^2+(51-1)*33.08^2)/(10+10-2)) # Female early
# 88.6208826029923
SDpooled_male_pub <- sqrt(((51-1)*28.55^2 + (51-1)*28.73^2+(51-1)*34.45^2)/(10+10-2)) # Male
# 92.6188245804635

# Calculate Cohen's D (d)  (John H. Gruzelier, Jochen Kaiser, 1996)
# Formula: d = (Mean1 - Mean2)/SDPooled

d_f_spq <- ((12.63) - (27.50)-(33.08))/SDpooled_female_pub  # Female 
# Cohen's D: -0.517713328982522
d_m_spq <- ((28.55) - (28.73)-(34.45))/SDpooled_male_pub # Male 
# Cohen's D: -0.390765686177343

# Standardized Mean Difference (d) to Correlation Coefficient  (John H. Gruzelier, Jochen Kaiser, 1996)
d_to_r(-0.517713328982522) # Female 
# Correlation Coefficient (r) =  -0.2505969
d_to_r(-0.390765686177343) # Male
# Correlation Coefficient (r) = -0.191757

# Correlation Coefficient (r) to Fisher's Z  (John H. Gruzelier, Jochen Kaiser, 1996)
convert_r2z(-0.2505969) # Female SPQ
# Fisher's Z:   -0.2560496
convert_r2z(-0.191757) # Female STA
# Fisher's Z:  -0.1941606

# Calculating Standard Error of Fisher's Z Prime (John H. Gruzelier, Jochen Kaiser, 1999)
SEz(95)
SEz(51)
SEz(44)
# Standard Error of Fisher's z prime Total: 0.1042572
# Standard Error of Fisher's z prime for Females: 0.1443376
# Standard Error of Fisher's z prime for Males: 0.1561738

# 0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0

# Calculate Pooled Standard Deviation   (John H. Gruzelier, Jochen Kaiser, 1996)
# Formula: SDPooled = √(n1-1)*s1^2 + (n2-1)*s2^2 / (n1+n2-2)
# n is sample size and s is standard deviation

# SPQ
SDpooled_female_spq <- sqrt(((10-1)*7.22^2 + (10-1)*10.79^2)/(10+10-2)) # Female
SDpooled_male_spq <- sqrt(((10-1)*8.46^2 + (10-1)*10.23^2)/(10+10-2)) # Male
SDpooled_tota_spq <- sqrt(((20-1)*7.87^2 + (20-1)*10.60^2)/(20+20-2)) # Total

# STA
SDpooled_female_sta <- sqrt(((10-1)*3.57^2 + (10-1)*5.6^2)/(10+10-2)) # Female
SDpooled_male_sta <- sqrt(((10-1)*4.78^2 + (10-1)*6.87^2)/(10+10-2)) # Male
SDpooled_total_sta <- sqrt(((20-1)*4.12^2 + (20-1)*6.81^2)/(20+20-2)) # Total

# STB
SDpooled_female_stb <- sqrt(((10-1)*7.22^2 + (10-1)*3.71^2)/(10+10-2)) # Female
SDpooled_male_stb <- sqrt(((10-1)*2.99^2 + (10-1)*3.90^2)/(10+10-2)) # Male
SDpooled_total_stb <- sqrt(((20-1)*3.12^2 + (20-1)*3.86^2)/(20+20-2)) # Total

# Calculate Cohen's D (d)  (John H. Gruzelier, Jochen Kaiser, 1996)
# Formula: d = (Mean1 - Mean2)/SDPooled

d_f_spq <- ((14.50) - (17.60))/SDpooled_female_spq # Female SPQ
# Cohen's D: -0.337682918343448
d_m_spq <- ((18.44) - (23.10))/SDpooled_male_spq # Male SPQ
# Cohen's D: -0.496441147746444
d_t_spq <- ((16.37) - (20.35))/SDpooled_total_spq # Total SPQ
# Cohen's D: -0.426337209649308
d_f_sta <- ((13.40) - (19.50))/SDpooled_female_sta # Female STA
# Cohen's D: -1.29897685212369
d_m_sta <- ((12.80) - (13.60))/SDpooled_male_sta # Male STA
# Cohen's D: -0.135180947138711
d_t_sta <- ((13.10) - (16.55))/SDpooled_total_sta # Male STA
# Cohen's D: -0.612998016746687
d_f_stb <- ((4.80) - (8.00))/SDpooled_female_stb # Total STB
# Cohen's D: -0.557502710916265
d_m_stb <- ((6.90) - (5.90))/SDpooled_male_stb #Total STB
# Cohen's D: 0.287776635724254
d_t_stb <- ((5.85) - (6.95))/SDpooled_total_stb # Total STB
# Cohen's D: -0.313429748676936

# Standardized Mean Difference (d) to Correlation Coefficient  (John H. Gruzelier, Jochen Kaiser, 1996)
d_to_r(-0.337682918343448) # Female SPQ
# Correlation Coefficient (r) = -0.1664851
d_to_r(-1.29897685212369) # Female STA
# Correlation Coefficient (r) = -0.5446867
d_to_r(-0.557502710916265) # Female STB
# Correlation Coefficient (r) = -0.2685144
d_to_r(-0.496441147746444) # Male SPQ
# Correlation Coefficient (r) = -0.2409099
d_to_r(-0.135180947138711) # Male STA
# Correlation Coefficient (r) = -0.06743661
d_to_r(0.287776635724254) # Male STB
# Correlation Coefficient (r) = 0.1424215 
d_to_r(-0.426337209649308) # Total SPQ
# Correlation Coefficient (r) = -0.2084844
d_to_r(-0.612998016746687) # Total STA
# Correlation Coefficient (r) = -0.2930434
d_to_r(-0.313429748676936) # Total STB
# Correlation Coefficient (r) =  -0.1548252

# Correlation Coefficient (r) to Fisher's Z  (John H. Gruzelier, Jochen Kaiser, 1996)
convert_r2z(-0.1664851) # Female SPQ
# Fisher's Z:   -0.1680494
convert_r2z(-0.5446867) # Female STA
# Fisher's Z:  -0.6107953
convert_r2z(-0.2685144) # Female STB
# Fisher's Z:  -0.2752621
convert_r2z(-0.2409099) # Male SPQ
# Fisher's Z:  -0.2457399
convert_r2z(-0.06743661) # Male STA
# Fisher's Z:  -0.06753912
convert_r2z(0.1424215 ) # Male STB
# Fisher's Z:  0.1433963
convert_r2z(-0.2084844) # Total SPQ
# Fisher's Z:  -0.2115864
convert_r2z(-0.2930434) # Total STA
# Fisher's Z:  -0.3018923
convert_r2z(-0.1548252) # Total STB
# Fisher's Z:  -0.1560804

# Calculating Standard Error of Fisher's Z Prime  (John H. Gruzelier, Jochen Kaiser, 1996)
SEz(40)
SEz(20)
# 1.Standard Error of Fisher's z prime: 0.164399
# 2. Standard Error of Fisher's z prime: 0.2425356

# 0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0

# Mean & SD to Standardized Mean Difference (d) (Sugranyes et al., 2017)
# Tanner stage (Table S1): SzO vs. CcO

# Baseline: SzO M = 2.9 (1.2), n = 36; CcO M = 3.1 (1.3), n = 47
esc_mean_sd(
  grp1m = 2.9, grp1sd = 1.2, grp1n = 36,    # SzO
  grp2m = 3.1, grp2sd = 1.3, grp2n = 47,    # CcO
  es.type = "d")
# Standardized Mean Difference = -0.1590

# Follow-up: SzO M = 3.6 (1.5), n = 23; CcO M = 4.0 (1.2), n = 34
esc_mean_sd(
  grp1m = 3.6, grp1sd = 1.5, grp1n = 23,    # SzO
  grp2m = 4.0, grp2sd = 1.2, grp2n = 34,    # CcO
  es.type = "d")
# Standardized Mean Difference = -0.3012

# Standardized Mean Difference (d) to Correlation Coefficient (Sugranyes et al., 2017)
d_to_r(-0.1590, 36, 47)     # Baseline
# Correlation Coefficient = -0.07951307
d_to_r(-0.3012, 23, 34)     # Follow-up
# Correlation Coefficient = -0.148758

# Correlation Coefficient (r) to Fisher's Z (Sugranyes et al., 2017)
convert_r2z(-0.07951307)    # Baseline
# Fisher's Z = -0.0796813
convert_r2z(-0.148758)      # Follow-up
# Fisher's Z = -0.14987

# Calculating Standard Error of Fisher's Z Prime (Sugranyes et al., 2017)
SEz(83)     # Baseline 
# Standard Error of Fisher's z prime: 0.1118034
SEz(57)     # Follow-up 
# Standard Error of Fisher's z prime: 0.1360828

# 0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0

# T-Value to Correlation Coefficient (r) (Lindamer et al., 2003)
# Age at menarche: Schizophrenia (n = 64, M = 12.5, SD = 1.7) vs. Controls (n = 50, M = 12.9, SD = 1.7)
# t(112) = -1.44, p = ns

esc_t(
  t = -1.44,
  totaln = 114,      # women with menarche data 
  es.type = "r")
# Correlation Coefficient = -0.1348

# Correlation Coefficient (r) to Fisher's Z (Lindamer et al., 2003)
convert_r2z(-0.1348)
# Fisher's Z = -0.1356

# Calculating Standard Error of Fisher's Z Prime (Lindamer et al., 2003)
SEz(114)
# Standard Error of Fisher's z prime: 0.09492

# 0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0

# r-value to Fisher's z (Smith-Woolley, 2017)
## Girls
convert_r2z(0.08) # Age 11 grandiosity + delusions
# Fisher's Z:   0.08017133
convert_r2z(0.06) # Age 14 grandiosity + delusions
# Fisher's Z:  0.06007216
convert_r2z(-0.02) # Age 16 grandiosity + delusions
# Fisher's Z:  -0.02000267
convert_r2z(0.01) # Age 11 negative symptoms
# Fisher's Z:  0.01000033
convert_r2z(-0.02) # Age 14 negative symptoms
# Fisher's Z:  -0.02000267
convert_r2z(0.00) # Age 16 negative symptoms
# Fisher's Z:  0.00
convert_r2z(-0.05) # Menarche grandiosity + delusions
# Fisher's Z:  -0.05004173
convert_r2z(-0.05) # Menarche negative symptoms
# Fisher's Z:  -0.05004173

## Boys
convert_r2z(0.05) # Age 11 grandiosity + delusions
# Fisher's Z:   0.05004173
convert_r2z(0.01) # Age 14 grandiosity + delusions
# Fisher's Z:  0.01000033
convert_r2z(-0.09) # Age 16 grandiosity + delusions
# Fisher's Z:  -0.09024419
convert_r2z(0.01) # Age 11 negative symptoms
# Fisher's Z:  0.01000033
convert_r2z(-0.05) # Age 14 negative symptoms
# Fisher's Z:  -0.05004173
convert_r2z(-0.03) # Age 16 negative symptoms
# Fisher's Z:  -0.030009

# Calculating Standard Error of Fisher's Z Prime (Smith-Woolley, 2017)
SEz(2150) # age 11 girls grandiosity + delusions - grabbed from Supp tables with pubertal categories
# Standard Error of Fisher's z prime: 0.02158162
SEz(2153) # age 11 girls negative symptoms 
# Standard Error of Fisher's z prime: 0.02156655
SEz(1443) # age 14 girls grandiosity + delusions - grabbed from Supp tables with pubertal categories
# Standard Error of Fisher's z prime: 0.02635231
SEz(1442) # age 14 girls negative symptoms 
# Standard Error of Fisher's z prime: 0.02636147
SEz(1065) # age 16 girls grandiosity + delusions - grabbed from Supp tables with pubertal categories
# Standard Error of Fisher's z prime: 0.03068582
SEz(1061) # age 16 girls negative symptoms 
# Standard Error of Fisher's z prime: 0.03074377

SEz(1492) # menarche - grabbed from Supp tables with pubertal categories
# Standard Error of Fisher's z prime: 0.02591509

SEz(1707) # age 11 boys grandiosity + delusions - grabbed from Supp tables with pubertal categories
# Standard Error of Fisher's z prime: 0.02422508
SEz(1713) # age 11 boys negative symptoms 
# Standard Error of Fisher's z prime: 0.02418254
SEz(1049) # age 14 boys grandiosity + delusions - grabbed from Supp tables with pubertal categories
# Standard Error of Fisher's z prime: 0.03091962
SEz(1055) # age 14 boys negative symptoms 
# Standard Error of Fisher's z prime: 0.03083132
SEz(722) # age 16 boys grandiosity + delusions - grabbed from Supp tables with pubertal categories
# Standard Error of Fisher's z prime: 0.03729371
SEz(723) # age 16 boys negative symptoms 
# Standard Error of Fisher's z prime: 0.0372678

# 0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0

# Risk ratio use as odds ratio (Jeppesen, 2015)
## NOTE: this is possible b/c of low rate of schizophrenia in the sample

# Odds Ratio to Standardized Mean Difference (d) (Jeppesen, 2015)
oddsratio_to_d(
  OR = 1.54,   # Lifetime PE
  log = FALSE) # Full sample (N = 1632)
# Standardized Mean Difference = 0.2380541

# Standardized Mean Difference (d) to Correlation Coefficient 
d_to_r(0.2380541) # Full sample
# Correlation Coefficient = 0.1181928

# Correlation Coefficient to Fisher's Z (Jeppesen, 2015)
convert_r2z(0.1181928)      # Full Sample
# Fisher's Z: 0.1187478

# Calculating Standard Error of Fisher's Z Prime (Jeppesen, 2015)
SEz(1632) # full sample
# Standard Error of Fisher's z prime: 0.02477647

# 0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0

# group sizes transform into phi correlation coefficient (Welham, 2015)
## 3 different outcomes (breast/genitals; pubic hair; menarche); separated by psychosis or not, girls vs. boys, mature vs. immature
## For each table: rows: psychosis vs. control; columns: mature vs. immature

# Secondary sex characteristics (Welham, 2015)
breast <- matrix(c(18, 6, # girls
                   836, 566), nrow = 2, byrow = T)
genitals <- matrix(c(8,11, # boys
                     552, 753), nrow = 2, byrow = T)

## Compute phi correlation coefficient (Welham, 2015)
phi(breast)
# phi = 0.04
phi(genitals)
# phi = 0.0004

## Transform phi into fisher's z (Welham, 2015)
escalc(measure = "ZCOR", 
       ri = 0.04, # breast
       ni = 1426) # girls N
# z-score (yi) = 0.0400

escalc(measure = "ZCOR",
       ri = 0.0004, # genitals
       ni = 1324) # boys N
# z-score (yi) = 0.0004

# Calculating Standard Error of Fisher's Z Prime (Welham, 2015)
SEz(1426) # girls - breast
# Standard Error of Fisher's z prime: 0.02650926
SEz(1324) # boys - genitals
# Standard Error of Fisher's z prime: 0.02751367


# Pubic Hair (Welham, 2015)
girls_pub <- matrix(c(17, 7, # girls
                      1048, 346), nrow = 2, byrow = T)
boys_pub <- matrix(c(12,7, # boys
                     672, 634), nrow = 2, byrow = T)

## Compute phi correlation coefficient (Welham, 2015)
phi(girls_pub)
# phi = -0.01
phi(boys_pub)
# phi = 0.03

## Transform phi into fisher's z (Welham, 2015)
escalc(measure = "ZCOR", 
       ri = -0.01, # breast
       ni = 1418) # girls N
# z-score (yi) = -0.0100

escalc(measure = "ZCOR",
       ri = 0.03, # genitals
       ni = 1325) # boys N
# z-score (yi) = 0.0300

# Calculating Standard Error of Fisher's Z Prime (Welham, 2015)
SEz(1418) # girls - pubic hair
# Standard Error of Fisher's z prime: 0.02658409
SEz(1325) # boys - pubic hair
# Standard Error of Fisher's z prime: 0.02750327

# Menarche (Welham, 2015)
## Menarche has early, later, and post14
menarche <- matrix(c(13, 15, 4,
                     776, 935, 252), nrow = 2, byrow = T)

## Compute phi correlation coefficient (Welham, 2015)
chisq.test(menarche)
# chi-sq = 0.016099

## Transform chi-sq into r (Welham, 2015)
chi2r(
  chi = 0.016099, 
  n = 1995
)
# r correlation value: 0.002840717

# Correlation Coefficient (r) to Fisher's Z  (Ku, 2024)
convert_r2z(0.002840717) 
# Fisher's Z:   0.002840725

# Calculating Standard Error of Fisher's Z Prime (Welham, 2015)
SEz(1995) # girls - menarche
# Standard Error of Fisher's z prime: 0.02240554

# 0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0

# pairwise group mean and SDs (Ku, 2024)
## There are 3 total groups: none PLE (n = 3099), transient PLE (n = 919), persistent (n = 661)
# Formula: SDPooled = √(n1-1)*s1^2 + (n2-1)*s2^2 / (n1+n2-2)

# None PLE vs. Transient PLE
SDpooled_none_transient <- sqrt(((3099-1)*0.73^2 + (919-1)*0.79^2)/(3099+919-2)) # none_transient
# Calculate Cohen's D (d)  (Ku, 2024)
# Formula: d = (Mean1 - Mean2)/SDPooled
d_none_transient <- ((1.50) - (1.61))/SDpooled_none_transient # none_transient 
# Cohen's D: -0.1478

# Standardized Mean Difference (d) to Correlation Coefficient  (Ku, 2024)
d_to_r(d_none_transient) # none_transient
# Correlation Coefficient (r) = -0.07370959

# Correlation Coefficient (r) to Fisher's Z  (Ku, 2024)
convert_r2z(-0.07370959) # none_transient
# Fisher's Z:   -0.07384352

# Calculating Standard Error of Fisher's Z Prime (Ku, 2024)
SEz(3099+919) # none_transient
# Standard Error of Fisher's z prime: 0.01578183

# None PLE vs. Persistent PLE
SDpooled_none_persistent <- sqrt(((3099-1)*0.73^2 + (661-1)*0.84^2)/(3099+661-2)) # none_persistent
# Calculate Cohen's D (d)  (Ku, 2024)
# Formula: d = (Mean1 - Mean2)/SDPooled
d_none_persistent <- ((1.50) - (1.73))/SDpooled_none_persistent # none_persistent 
# Cohen's D: -0.3065

# Standardized Mean Difference (d) to Correlation Coefficient  (Ku, 2024)
d_to_r(d_none_persistent) # none_persistent
# Correlation Coefficient (r) = -0.1514659

# Correlation Coefficient (r) to Fisher's Z  (Ku, 2024)
convert_r2z(-0.1514659) # none_persistent
# Fisher's Z:   -0.1526404

# Calculating Standard Error of Fisher's Z Prime (Ku, 2024)
SEz(3099+661) # none_persistent
# Standard Error of Fisher's z prime: 0.01631471

# Transient PLE vs. Persistent PLE
SDpooled_trans_persistent <- sqrt(((919-1)*0.79^2 + (661-1)*0.84^2)/(919+661-2)) # trans_persistent
# Calculate Cohen's D (d)  (Ku, 2024)
# Formula: d = (Mean1 - Mean2)/SDPooled
d_trans_persistent <- ((1.61) - (1.73))/SDpooled_trans_persistent # trans_persistent 
# Cohen's D: -0.1479

# Standardized Mean Difference (d) to Correlation Coefficient  (Ku, 2024)
d_to_r(d_trans_persistent) # trans_persistent
# Correlation Coefficient (r) = -0.07375509

# Correlation Coefficient (r) to Fisher's Z  (Ku, 2024)
convert_r2z(-0.07375509) # trans_persistent
# Fisher's Z:   -0.07388927

# Calculating Standard Error of Fisher's Z Prime (Ku, 2024)
SEz(919+661) # trans_persistent
# Standard Error of Fisher's z prime: 0.02518165

# 0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0

# Correlation Coefficient to Fisher's Z (Thomas, 2026)
## Has timing and tempo correlations with baseline and YR 4 PLEs
## Males
convert_r2z(-0.09)      # Baseline PLEs ~ timing
# Fisher's Z: -0.09024419
convert_r2z(-0.13)      # Baseline PLEs ~ tempo
# Fisher's Z: -0.1307399
convert_r2z(-0.09)      # YR4 PLEs ~ timing
# Fisher's Z: -0.09024419
convert_r2z(-0.07)      # YR4 PLEs ~ tempo
# Fisher's Z: -0.07011467

## Females
convert_r2z(-0.12)      # Baseline PLEs ~ timing
# Fisher's Z: -0.120581
convert_r2z(-0.15)      # Baseline PLEs ~ tempo
# Fisher's Z: -0.1511404
convert_r2z(-0.16)      # YR4 PLEs ~ timing
# Fisher's Z: -0.1613867
convert_r2z(-0.15)      # YR4 PLEs ~ tempo
# Fisher's Z: -0.1511404

# Calculating Standard Error of Fisher's Z Prime (Thomas, 2026)
SEz(1862) # male
# Standard Error of Fisher's z prime: 0.02319318
SEz(1600) # female
# Standard Error of Fisher's z prime: 0.02502347

# 0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0

# (Clemmensen L, 2015)
# Calculate phi (r) (Clemmensen L, 2015)
# Formula: phi = sqrt(chi2/N)
phi_r <- sqrt(4.6252/1629)

# Transform to Fisher's z (Clemmensen L, 2015)
## Added negative sign
atanh(-phi_r)
# Fisher's Z: -0.05333549

# Calculating Standard Error of Fisher's Z Prime (Clemmensen L, 2015)
SEz(1629) 
# Standard Error of Fisher's z prime: 0.02479932

# 0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0
# Calculate Pooled Standard Deviation   (Moskow, 2016)
# Formula: SDPooled = √(n1-1)*s1^2 + (n2-1)*s2^2 / (n1+n2-2)
# n is sample size and s is standard deviation; 1 = CHR, 2 = HC

SDpooled_female <- sqrt(((152-1)*1.88^2 + (33-1)*1.65^2)/(152+33-2)) # Female
SDpooled_male <- sqrt(((196-1)*1.95^2 + (60-1)*1.64^2)/(196+60-2)) # male

# Calculate Cohen's D (d)  (Moskow, 2016)
# Formula: d = (Mean1 - Mean2)/SDPooled
d_female <- ((7.67) - (7.25))/SDpooled_female # Female 
# Cohen's D: 0.22803102
d_male <- ((8.18) - (8.26))/SDpooled_male # Male
# Cohen's D: -0.04249556

# Standardized Mean Difference (d) to Correlation Coefficient  (Moskow, 2016)
d_to_r(d_female) # Female
# Correlation Coefficient (r) = 0.1132816
d_to_r(d_male) # Male
# Correlation Coefficient (r) = -0.02124299

# Correlation Coefficient (r) to Fisher's Z  (Moskow, 2016)
convert_r2z(0.1132816) # Female
# Fisher's Z:   0.1137699
convert_r2z(-0.02124299) # Male
# Fisher's Z:  -0.02124619

# Calculating Standard Error of Fisher's Z Prime (Moskow, 2016)
SEz(185) # Female
# Standard Error of Fisher's z prime: 0.07412493
SEz(256) # Male
# Standard Error of Fisher's z prime: 0.06286946

# 0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0

# chi-square to pearson's r (r) (Geller, 2000)
chi2r(
  chi = 1.55, # total psychosis
  n = 93
)
# r = 0.1290994

chi2r(
  chi = 2.51, # grandiose psychosis
  n = 93
)
# r = 0.164284

# Correlation Coefficient to Fisher's Z (Geller, 2000)
convert_r2z(0.1290994)      # total psychosis
# Fisher's Z: 0.1298239
convert_r2z(0.164284)      # grandiose psychosis
# Fisher's Z: 0.1657864

# Calculating Standard Error of Fisher's Z Prime (Geller, 2000)
SEz(93)
# Standard Error of Fisher's z prime: 0.1054093

# 0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0

# Hazard Ratio use as equivalent to odds ratio (Hueg, 2026)
## NOTE: this is possible b/c of low rate of schizophrenia in the sample

# Odds Ratio to Standardized Mean Difference (d) (Hueg, 2026)
oddsratio_to_d(
  OR = 1.66,   # Incident diagnosis ICD-8
  log = FALSE) # Full sample (N = 55881)
# Standardized Mean Difference = 0.2794232

oddsratio_to_d(
  OR = 1.65,  # Incident diagnosis ICD-8
  log = FALSE) # Girls (N = 49582)
# Standardized Mean Difference = 0.2760919

oddsratio_to_d(
  OR = 1.76,  # Incident diagnosis ICD-8
  log = FALSE) # Boys (N = 6155)
# Standardized Mean Difference = 0.3116738

# Standardized Mean Difference (d) to Correlation Coefficient 
d_to_r(0.2794232) # Full sample
# Correlation Coefficient = 0.1383677
d_to_r(0.2760919) # Girls
# Correlation Coefficient = 0.1367491
d_to_r(0.3116738) # Boys
# Correlation Coefficient = 0.1539784

# Correlation Coefficient to Fisher's Z (Hueg, 2026)
convert_r2z(0.2794232)      # Full Sample
# Fisher's Z: 0.2870563
convert_r2z(0.2760919)      # Girls
# Fisher's Z: 0.2834465
convert_r2z(0.3116738)      # Boys
# Fisher's Z: 0.3223982

# Calculating Standard Error of Fisher's Z Prime (Hueg, 2026)
SEz(55881) # full sample
# Standard Error of Fisher's z prime: 0.004230382
SEz(49582) # girls
# Standard Error of Fisher's z prime: 0.004491083
SEz(6155) # boys
# Standard Error of Fisher's z prime: 0.01274946

# 0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0--0