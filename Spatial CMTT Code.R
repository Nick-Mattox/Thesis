# =============================================================================

# Purpose:
#   Estimate linear regression models examining associations between
#   spatial and relational language scores and mental transformation strategies.
#
# Author: Nick Mattox
# Last update: 11/14/2025 (added comments for public upload)
# =============================================================================

# Prep Environment ---------------------------------------------------------------

# Load Packages
library(jtools)
library(car)
library(broom)
library(ggplot2)
library(dplyr)
library(MASS)
library(dplyr)
library(bestNormalize)
library(e1071)
library(rstatix)
library(psych)

#Set working directory to folder with Spatial_CMTT_Data.csv (not included in Github repository)

Spatial_CMTT_dat <- read.csv("Spatial_CMTT_Data.csv", header = TRUE)

Original_Sample <- nrow(Spatial_CMTT_dat) # 122 participants

# Original Sample Demographics ---------------------------------------------------------------

# Gender
Original_Sample_Girls <- subset(Spatial_CMTT_dat, Child_Gender == 0)
Original_Girls_n <- nrow(Original_Sample_Girls) # 58 girls

Original_Sample_Boys <- subset(Spatial_CMTT_dat, Child_Gender == 1)
Original_Boys_n <- nrow(Original_Sample_Boys) # 64 boys

# Age
Original_AgeMonths_M <- mean(Spatial_CMTT_dat$Age_Months) # 67.64 months
Original_AgeMonths_SD <- sd(Spatial_CMTT_dat$Age_Months) # 10.62 months
Original_AgeMonths_Min <- min(Spatial_CMTT_dat$Age_Months) # 48.17 months
Original_AgeMonths_Max <- max(Spatial_CMTT_dat$Age_Months) # 94.39 months

#Race and Ethnicity
Original_Race <- table(Spatial_CMTT_dat$Race)
# 1 = White
# 2 = Black
# 3 = Asian
# 4 = Mixed / Other

# 1  2   3  4 
# 82 18  2  20 

Original_Ethnicity <- table(Spatial_CMTT_dat$Ethnicity)
# 1 = Not Hispanic, Latino, or Spanish origin
# 2 = Yes, Mexican, Mexican American, or Chicano
# 3 = Yes, Puerto Rico
# 4 = Yes, Cuban
# 5 = Yes, another Hispanic, Latino, or Spanish origin or yes but unknown

#Table 
# 1   2  3  4   5 
# 27  6  6  19  64

Original_HSL <- 6+6+19+64 # 95
Original_HSL_Percent <- (Original_HSL / Original_Sample) *100
# 77.87% of participants are Hispanic, Latino, or Spanish

# Parent Education
Original_ParentEd <- table(Spatial_CMTT_dat$Parent_Ed)
# 0 Regular high school diploma or GED or equivalent or less
# 1 Less than 4 years of college
# 2 Bachelor's degree 
# 3 Graduate or Professional Degree 

# Table
# 0  1    2   3
# 7  24  37  54

Original_ParentEd_by_Gender <- table(Spatial_CMTT_dat$Which_Parent_Ed)
# 0 = Female parent
# 1 = Male parent

# Table
#  0  1
# 112 10

Original_CollegeGrads <-37+54
Original_College_Percent <- (Original_CollegeGrads / Original_Sample) *100
# 74.59% of parents have a college degree

Original_GradSchool_Percent <- (54 / Original_Sample) *100
# 44.26% of parents have a graduate or professional degree

# Demographics for Final Sample -------------------------------------------
"See paper in Cognitive Development (link: 10.1016/j.cogdev.2025.101663) for 
rationale for removed participants."

#Subset out unusable participants
Final_Sample <- subset(Spatial_CMTT_dat, Usable == 1)
Final_n <- nrow(Final_Sample) # 117 participants 

# Split sample by gender
Final_Sample_Girls <- subset(Final_Sample, Child_Gender == 0)
Girls_n <- nrow(Final_Sample_Girls) # 55 girls

Final_Sample_Boys <- subset(Final_Sample, Child_Gender == 1)
Boys_n <- nrow(Final_Sample_Boys) # 62 boys

# Age
Final_AgeMonths_M <- mean(Final_Sample$Age_Months) 
Final_AgeMonths_SD <- sd(Final_Sample$Age_Months) 
Final_AgeMonths_Min <- min(Final_Sample$Age_Months) 
Final_AgeMonths_Max <- max(Final_Sample$Age_Months) 

#Race and Ethnicity
Final_Sample_Race <- table(Final_Sample$Race)
# 1 = White
# 2 = Black
# 3 = Asian
# 4 = Mixed / Other

# 1  2   3  4 
# 78 17  2  20 

Final_Sample_Ethnicity <- table(Final_Sample$Ethnicity)
# 1 = Not Hispanic, Latino, or Spanish origin
# 2 = Yes, Mexican, Mexican American, or Chicano
# 3 = Yes, Puerto Rico
# 4 = Yes, Cuban
# 5 = Yes, another Hispanic, Latino, or Spanish origin or yes but unknown

#Table 
# 1   2  3  4   5 
# 26  6  6  18  61

Final_HSL <- 6+6+18+61 # 91
Final_HSL_Percent <- (Final_HSL / Final_n) *100
# 77.78% of participants are Hispanic, Latino, or Spanish

Final_Sample_Race_and_Ethnicity <- table(Final_Sample$Race_and_Ethnicity)
# 1 = White, non-Hispanic
# 2 = Black, non-Hispanic
# 3 = Asian, non-Hispanic
# 4 = Mixed/Other, non-Hispanic
# 5 = American Indian/Alaskan Native, non-Hispanic
# 6 = White, Hispanic
# 7 = Black, Hispanic
# 8 = Asian, Hispanic
# 9 = Mixed/Other, Hispanic 
# 10 = American Indian/Alaskan Native, Hispanic 

# 1  2   3  4  5  6   7  8  9  10 
# 11 11  2  2  0  67  6  0  14  4 

# Parent Education
Final_ParentEd <- table(Final_Sample$Parent_Ed_Cont)
# 11 less than high school
# 12 high school or GED
# 12.5 Less than 1 year of college
# 13.5 1+ years of college but no degree
# 14 Associate's degree
# 16 Bachelor's degree
# 18 Master's degree
# 20 Professional degree
# 22 Doctorate

# 11  12  12.5  13.5  14   16   18   20   22 
# 3   3    2     9    18   40   30    6    6 

(3/117)*100 # 2.56% didn't finish HS
(3/117)*100 # 2.56% had HS or GED
(2/117)*100 # 1.7% had less than 1 year of college
(9/117)*100 # 7.69% had 1+ years of college but no degree
(18/117)*100 # 15.38% had an associate's degree
(40/117)*100 # 34.19% had a bachelor's degree
(30/117)*100 # 25.64% had a master's degree
(6/117)*100 # 5.13% had a professional degree
(6/117)*100 # 5.13%  had a doctorate

Final_ParentEd_by_Gender <- table(Final_Sample$Which_Parent_Ed)
# 0 = Female parent
# 1 = Male parent

# Table
#  0  1
# 107 10

Final_CollegeGrads <-36+51 # 87
Final_College_Percent <- (Final_CollegeGrads / Final_n) *100
# 74.36% of parents have a college degree

Final_GradSchool_Percent <- (51 / Final_n) *100
# 43.59% of parents have a graduate or professional degree

# Descriptives for Parent Education
Final_Ed_M <- mean(Final_Sample$Parent_Ed) 
Final_Ed_SD <- sd(Final_Sample$Parent_Ed) 
Final_Ed_Min <- min(Final_Sample$Parent_Ed) 
Final_Ed_Max <- max(Final_Sample$Parent_Ed) 

# Language at Home
# 1 = English only
# 2 = Spanish only
# 3 = English and Spanish
# 4 = English and another language
Language_Table <- table(Final_Sample$Language_at_Home)
# 1  2  3  4 
# 45 5 52  9

# Final Sample Demographics by Gender --------------------------------------------------
#Age (Months)
Girls_AgeMonths_M <- mean(Final_Sample_Girls$Age_Months) 
Girls_AgeMonths_SD <- sd(Final_Sample_Girls$Age_Months) 
Girls_AgeMonths_Min <- min(Final_Sample_Girls$Age_Months) 
Girls_AgeMonths_Max <- max(Final_Sample_Girls$Age_Months)

Boys_AgeMonths_M <- mean(Final_Sample_Boys$Age_Months) 
Boys_AgeMonths_SD <- sd(Final_Sample_Boys$Age_Months) 
Boys_AgeMonths_Min <- min(Final_Sample_Boys$Age_Months) 
Boys_AgeMonths_Max <- max(Final_Sample_Boys$Age_Months) 

# Parent Education
Girls_Ed_M <- mean(Final_Sample_Girls$Parent_Ed) 
Girls_Ed_SD <- sd(Final_Sample_Girls$Parent_Ed) 
Girls_Ed_Min <- min(Final_Sample_Girls$Parent_Ed) 
Girls_Ed_Max <- max(Final_Sample_Girls$Parent_Ed) 

Boys_Ed_M <- mean(Final_Sample_Boys$Parent_Ed) 
Boys_Ed_SD <- sd(Final_Sample_Boys$Parent_Ed) 
Boys_Ed_Min <- min(Final_Sample_Boys$Parent_Ed) 
Boys_Ed_Max <- max(Final_Sample_Boys$Parent_Ed) 

# Final Sample Descriptive Statistics, Language Scores (Before Transformation) --------------------------------------------------
Relational_Language_M <-mean(Final_Sample$Relational_Percent, na.rm = TRUE) 
Relational_Language_SD <-sd(Final_Sample$Relational_Percent, na.rm = TRUE) 
Relational_Language_Min <- min(Final_Sample$Relational_Percent, na.rm = TRUE) 
Relational_Language_Max <- max(Final_Sample$Relational_Percent, na.rm = TRUE) 

Spatial_Language_M  <-mean(Final_Sample$Spatial_Percent, na.rm = TRUE) 
Spatial_Language_SD <-sd(Final_Sample$Spatial_Percent, na.rm = TRUE) 
Spatial_Language_Min <-min(Final_Sample$Spatial_Percent, na.rm = TRUE) 
Spatial_Language_Max <-max(Final_Sample$Spatial_Percent, na.rm = TRUE) 

Quantity_and_Other_Language_M <- mean(Final_Sample$Quantity_Other_Percent, na.rm = TRUE)
Quantity_and_Other_Language_SD <- sd(Final_Sample$Quantity_Other_Percent, na.rm = TRUE) 
Quantity_and_Other_Language_Min <- min(Final_Sample$Quantity_Other_Percent, na.rm = TRUE) 
Quantity_and_Other_Language_Max <- max(Final_Sample$Quantity_Other_Percent, na.rm = TRUE) 

# Descriptive Statistics by Gender, Language Scores (Before Transformation) --------------------------------------------------
Girls_Relational_Language_M <-mean(Final_Sample_Girls$Relational_Percent, na.rm = TRUE) 
Girls_Relational_Language_SD <-sd(Final_Sample_Girls$Relational_Percent, na.rm = TRUE) 
Girls_Relational_Language_Min <- min(Final_Sample_Girls$Relational_Percent, na.rm = TRUE) 
Girls_Relational_Language_Max <- max(Final_Sample_Girls$Relational_Percent, na.rm = TRUE) 

Girls_Spatial_Language_M  <-mean(Final_Sample_Girls$Spatial_Percent, na.rm = TRUE) 
Girls_Spatial_Language_SD <-sd(Final_Sample_Girls$Spatial_Percent, na.rm = TRUE)
Girls_Spatial_Language_Min <-min(Final_Sample_Girls$Spatial_Percent, na.rm = TRUE) 
Girls_Spatial_Language_Max <-max(Final_Sample_Girls$Spatial_Percent, na.rm = TRUE) 

Girls_Quantity_and_Other_Language_M <- mean(Final_Sample_Girls$Quantity_Other_Percent, na.rm = TRUE) 
Girls_Quantity_and_Other_Language_SD <- sd(Final_Sample_Girls$Quantity_Other_Percent, na.rm = TRUE) 
Girls_Quantity_and_Other_Language_Min <- min(Final_Sample_Girls$Quantity_Other_Percent, na.rm = TRUE) 
Girls_Quantity_and_Other_Language_Max <- max(Final_Sample_Girls$Quantity_Other_Percent, na.rm = TRUE) 

Boys_Relational_Language_M <-mean(Final_Sample_Boys$Relational_Percent, na.rm = TRUE) 
Boys_Relational_Language_SD <-sd(Final_Sample_Boys$Relational_Percent, na.rm = TRUE) 
Boys_Relational_Language_Min <- min(Final_Sample_Boys$Relational_Percent, na.rm = TRUE) 
Boys_Relational_Language_Max <- max(Final_Sample_Boys$Relational_Percent, na.rm = TRUE) 

Boys_Spatial_Language_M  <-mean(Final_Sample_Boys$Spatial_Percent, na.rm = TRUE) 
Boys_Spatial_Language_SD <-sd(Final_Sample_Boys$Spatial_Percent, na.rm = TRUE) 
Boys_Spatial_Language_Min <-min(Final_Sample_Boys$Spatial_Percent, na.rm = TRUE) 
Boys_Spatial_Language_Max <-max(Final_Sample_Boys$Spatial_Percent, na.rm = TRUE) 

Boys_Quantity_and_Other_Language_M <- mean(Final_Sample_Boys$Quantity_Other_Percent, na.rm = TRUE) 
Boys_Quantity_and_Other_Language_SD <- sd(Final_Sample_Boys$Quantity_Other_Percent, na.rm = TRUE) 
Boys_Quantity_and_Other_Language_Min <- min(Final_Sample_Boys$Quantity_Other_Percent, na.rm = TRUE) 
Boys_Quantity_and_Other_Language_Max <- max(Final_Sample_Boys$Quantity_Other_Percent, na.rm = TRUE) 

# Final Sample Descriptive Statistics, Mental Transformation Scores --------------------------------------------------
CMTT_M <- mean(Final_Sample$CMTT_Percent, na.rm = TRUE) 
CMTT_SD <- sd(Final_Sample$CMTT_Percent, na.rm = TRUE) 
CMTT_Min <- min(Final_Sample$CMTT_Percent, na.rm = TRUE) 
CMTT_Max <- max(Final_Sample$CMTT_Percent, na.rm = TRUE) 

Translation_M <- mean(Final_Sample$Translation_Percent, na.rm = TRUE) 
Translation_SD <- sd(Final_Sample$Translation_Percent, na.rm = TRUE) 
Translation_Min <- min(Final_Sample$Translation_Percent, na.rm = TRUE) 
Translation_Max <- max(Final_Sample$Translation_Percent, na.rm = TRUE) 

Rotation_M <- mean(Final_Sample$Rotation_Percent, na.rm = TRUE) 
Rotation_SD <- sd(Final_Sample$Rotation_Percent, na.rm = TRUE) 
Rotation_Min <- min(Final_Sample$Rotation_Percent, na.rm = TRUE) 
Rotation_Max <- max(Final_Sample$Rotation_Percent, na.rm = TRUE) 

# Final Sample Descriptive Statistics by Gender, Mental Transformation Scores --------------------------------------------------
Girls_CMTT_M <- mean(Final_Sample_Girls$CMTT_Percent, na.rm = TRUE) 
Girls_CMTT_SD <- sd(Final_Sample_Girls$CMTT_Percent, na.rm = TRUE) 
Girls_CMTT_Min <- min(Final_Sample_Girls$CMTT_Percent, na.rm = TRUE) 
Girls_CMTT_Max <- max(Final_Sample_Girls$CMTT_Percent, na.rm = TRUE) 

Girls_Translation_M <- mean(Final_Sample_Girls$Translation_Percent, na.rm = TRUE) 
Girls_Translation_SD <- sd(Final_Sample_Girls$Translation_Percent, na.rm = TRUE) 
Girls_Translation_Min <- min(Final_Sample_Girls$Translation_Percent, na.rm = TRUE) 
Girls_Translation_Max <- max(Final_Sample_Girls$Translation_Percent, na.rm = TRUE) 

Girls_Rotation_M <- mean(Final_Sample_Girls$Rotation_Percent, na.rm = TRUE) 
Girls_Rotation_SD <- sd(Final_Sample_Girls$Rotation_Percent, na.rm = TRUE) 
Girls_Rotation_Min <- min(Final_Sample_Girls$Rotation_Percent, na.rm = TRUE) 
Girls_Rotation_Max <- max(Final_Sample_Girls$Rotation_Percent, na.rm = TRUE) 

Boys_CMTT_M <- mean(Final_Sample_Boys$CMTT_Percent, na.rm = TRUE) 
Boys_CMTT_SD <- sd(Final_Sample_Boys$CMTT_Percent, na.rm = TRUE) 
Boys_CMTT_Min <- min(Final_Sample_Boys$CMTT_Percent, na.rm = TRUE) 
Boys_CMTT_Max <- max(Final_Sample_Boys$CMTT_Percent, na.rm = TRUE) 

Boys_Translation_M <- mean(Final_Sample_Boys$Translation_Percent, na.rm = TRUE) 
Boys_Translation_SD <- sd(Final_Sample_Boys$Translation_Percent, na.rm = TRUE) 
Boys_Translation_Min <- min(Final_Sample_Boys$Translation_Percent, na.rm = TRUE) 
Boys_Translation_Max <- max(Final_Sample_Boys$Translation_Percent, na.rm = TRUE) 

Boys_Rotation_M <- mean(Final_Sample_Boys$Rotation_Percent, na.rm = TRUE) 
Boys_Rotation_SD <- sd(Final_Sample_Boys$Rotation_Percent, na.rm = TRUE) 
Boys_Rotation_Min <- min(Final_Sample_Boys$Rotation_Percent, na.rm = TRUE) 
Boys_Rotation_Max <- max(Final_Sample_Boys$Rotation_Percent, na.rm = TRUE) 

# Make Descriptives Table -------------------------------------------------
# Function for getting descriptives statistics 
get_summary_stats <- function(Final_Sample, variable) {
  stats <- Final_Sample %>%
    summarise(
      M = round(mean({{ variable }}, na.rm = TRUE), 2),
      SD = round(sd({{ variable }}, na.rm = TRUE), 2),
      Min = round(min({{ variable }}, na.rm = TRUE), 2),
      Max = round(max({{ variable }}, na.rm = TRUE), 2)
    )
  return(stats)
}

# Age
Girls_Age <- get_summary_stats(Final_Sample_Girls, Age_Months)
Boys_Age <- get_summary_stats(Final_Sample_Boys, Age_Months)
All_Age <- get_summary_stats(Final_Sample, Age_Months)

# Parent Education
Girls_Ed <- get_summary_stats(Final_Sample_Girls, Parent_Ed_Cont)
Boys_Ed <- get_summary_stats(Final_Sample_Boys, Parent_Ed_Cont)
All_Ed <- get_summary_stats(Final_Sample, Parent_Ed_Cont)

# Relational Language
Girls_Relational <- get_summary_stats(Final_Sample_Girls, Relational_Percent)
Boys_Relational <- get_summary_stats(Final_Sample_Boys, Relational_Percent)
All_Relational <- get_summary_stats(Final_Sample, Relational_Percent)

# Spatial Language
Girls_Spatial <- get_summary_stats(Final_Sample_Girls, Spatial_Percent)
Boys_Spatial <- get_summary_stats(Final_Sample_Boys, Spatial_Percent)
All_Spatial <- get_summary_stats(Final_Sample, Spatial_Percent)

# Quantity/Other Language
Girls_Quantity <- get_summary_stats(Final_Sample_Girls, Quantity_Other_Percent)
Boys_Quantity <- get_summary_stats(Final_Sample_Boys, Quantity_Other_Percent)
All_Quantity <- get_summary_stats(Final_Sample, Quantity_Other_Percent)

# CMTT
Girls_CMTT <- get_summary_stats(Final_Sample_Girls, CMTT_Percent)
Boys_CMTT <- get_summary_stats(Final_Sample_Boys, CMTT_Percent)
All_CMTT <- get_summary_stats(Final_Sample, CMTT_Percent)

# Translation
Girls_Translation <- get_summary_stats(Final_Sample_Girls, Translation_Percent)
Boys_Translation <- get_summary_stats(Final_Sample_Boys, Translation_Percent)
All_Translation <- get_summary_stats(Final_Sample, Translation_Percent)

# Rotation
Girls_Rotation <- get_summary_stats(Final_Sample_Girls, Rotation_Percent)
Boys_Rotation <- get_summary_stats(Final_Sample_Boys, Rotation_Percent)
All_Rotation <- get_summary_stats(Final_Sample, Rotation_Percent)

# Combine all data into one data frame
summary_table <- data.frame(
  Variable = c("Age", "Parent Education", "Relational Language", "Spatial Language", "Quantity/Other Language", "CMTT", "Translation", "Rotation"),
  
  Girls_Mean = c(Girls_Age$M, Girls_Ed$M, Girls_Relational$M, Girls_Spatial$M, Girls_Quantity$M, Girls_CMTT$M, Girls_Translation$M, Girls_Rotation$M),
  Girls_SD = c(Girls_Age$SD, Girls_Ed$SD, Girls_Relational$SD, Girls_Spatial$SD, Girls_Quantity$SD, Girls_CMTT$SD, Girls_Translation$SD, Girls_Rotation$SD),
  Girls_Min = c(Girls_Age$Min, Girls_Ed$Min, Girls_Relational$Min, Girls_Spatial$Min, Girls_Quantity$Min, Girls_CMTT$Min, Girls_Translation$Min, Girls_Rotation$Min),
  Girls_Max = c(Girls_Age$Max, Girls_Ed$Max, Girls_Relational$Max, Girls_Spatial$Max, Girls_Quantity$Max, Girls_CMTT$Max, Girls_Translation$Max, Girls_Rotation$Max),
  
  Boys_Mean = c(Boys_Age$M, Boys_Ed$M, Boys_Relational$M, Boys_Spatial$M, Boys_Quantity$M, Boys_CMTT$M, Boys_Translation$M, Boys_Rotation$M),
  Boys_SD = c(Boys_Age$SD, Boys_Ed$SD, Boys_Relational$SD, Boys_Spatial$SD, Boys_Quantity$SD, Boys_CMTT$SD, Boys_Translation$SD, Boys_Rotation$SD),
  Boys_Min = c(Boys_Age$Min, Boys_Ed$Min, Boys_Relational$Min, Boys_Spatial$Min, Boys_Quantity$Min, Boys_CMTT$Min, Boys_Translation$Min, Boys_Rotation$Min),
  Boys_Max = c(Boys_Age$Max, Boys_Ed$Max, Boys_Relational$Max, Boys_Spatial$Max, Boys_Quantity$Max, Boys_CMTT$Max, Boys_Translation$Max, Boys_Rotation$Max),
  
  All_Mean = c(All_Age$M, All_Ed$M, All_Relational$M, All_Spatial$M, All_Quantity$M, All_CMTT$M, All_Translation$M, All_Rotation$M),
  All_SD = c(All_Age$SD, All_Ed$SD, All_Relational$SD, All_Spatial$SD, All_Quantity$SD, All_CMTT$SD, All_Translation$SD, All_Rotation$SD),
  All_Min = c(All_Age$Min, All_Ed$Min, All_Relational$Min, All_Spatial$Min, All_Quantity$Min, All_CMTT$Min, All_Translation$Min, All_Rotation$Min),
  All_Max = c(All_Age$Max, All_Ed$Max, All_Relational$Max, All_Spatial$Max, All_Quantity$Max, All_CMTT$Max, All_Translation$Max, All_Rotation$Max)
)

summary_table <- as.data.frame(summary_table)

# T-tests --------------------------------------------------
# Age (Months)
Age_ttest <- t.test(Final_Sample_Girls$Age_Months, Final_Sample_Boys$Age_Months)
Age_t <- if (Age_ttest$p.value < 0.001) {
  paste0(round(Age_ttest$statistic, 2), " ***")
} else if (Age_ttest$p.value < 0.01) {
  paste0(round(Age_ttest$statistic, 2), " **")
} else if (Age_ttest$p.value < 0.05) {
  paste0(round(Age_ttest$statistic, 2), " *")
} else {
  paste0(round(Age_ttest$statistic, 2), " n.s.")
}

# Parent Education
ParentEd_ttest <- t.test(Final_Sample_Girls$Parent_Ed_Cont, Final_Sample_Boys$Parent_Ed_Cont)
ParentEd_t <- if (ParentEd_ttest$p.value < 0.001) {
  paste0(round(ParentEd_ttest$statistic, 2), " ***")
} else if (ParentEd_ttest$p.value < 0.01) {
  paste0(round(ParentEd_ttest$statistic, 2), " **")
} else if (ParentEd_ttest$p.value < 0.05) {
  paste0(round(ParentEd_ttest$statistic, 2), " *")
} else {
  paste0(round(ParentEd_ttest$statistic, 2), " n.s.")
}

# Relational Language
Relational_ttest <- t.test(Final_Sample_Girls$Relational_Percent, Final_Sample_Boys$Relational_Percent)
Relational_t <- if (Relational_ttest$p.value < 0.001) {
  paste0(round(Relational_ttest$statistic, 2), " ***")
} else if (Relational_ttest$p.value < 0.01) {
  paste0(round(Relational_ttest$statistic, 2), " **")
} else if (Relational_ttest$p.value < 0.05) {
  paste0(round(Relational_ttest$statistic, 2), " *")
} else {
  paste0(round(Relational_ttest$statistic, 2), " n.s.")
}

# Spatial Language
Spatial_ttest <- t.test(Final_Sample_Girls$Spatial_Percent, Final_Sample_Boys$Spatial_Percent)
Spatial_t <- if (Spatial_ttest$p.value < 0.001) {
  paste0(round(Spatial_ttest$statistic, 2), " ***")
} else if (Spatial_ttest$p.value < 0.01) {
  paste0(round(Spatial_ttest$statistic, 2), " **")
} else if (Spatial_ttest$p.value < 0.05) {
  paste0(round(Spatial_ttest$statistic, 2), " *")
} else {
  paste0(round(Spatial_ttest$statistic, 2), " n.s.")
}

# Quantity and Other Language
Quantity_ttest <- t.test(Final_Sample_Girls$Quantity_Other_Percent, Final_Sample_Boys$Quantity_Other_Percent)
Quantity_t <- if (Quantity_ttest$p.value < 0.001) {
  paste0(round(Quantity_ttest$statistic, 2), " ***")
} else if (Quantity_ttest$p.value < 0.01) {
  paste0(round(Quantity_ttest$statistic, 2), " **")
} else if (Quantity_ttest$p.value < 0.05) {
  paste0(round(Quantity_ttest$statistic, 2), " *")
} else {
  paste0(round(Quantity_ttest$statistic, 2), " n.s.")
}

# CMTT
CMTT_ttest <- t.test(Final_Sample_Girls$CMTT_Percent, Final_Sample_Boys$CMTT_Percent)
CMTT_t <- if (CMTT_ttest$p.value < 0.001) {
  paste0(round(CMTT_ttest$statistic, 2), " ***")
} else if (CMTT_ttest$p.value < 0.01) {
  paste0(round(CMTT_ttest$statistic, 2), " **")
} else if (CMTT_ttest$p.value < 0.05) {
  paste0(round(CMTT_ttest$statistic, 2), " *")
} else {
  paste0(round(CMTT_ttest$statistic, 2), " n.s.")
}

# Translation
Translation_ttest <- t.test(Final_Sample_Girls$Translation_Percent, Final_Sample_Boys$Translation_Percent)
Translation_t <- if (Translation_ttest$p.value < 0.001) {
  paste0(round(Translation_ttest$statistic, 2), " ***")
} else if (Translation_ttest$p.value < 0.01) {
  paste0(round(Translation_ttest$statistic, 2), " **")
} else if (Translation_ttest$p.value < 0.05) {
  paste0(round(Translation_ttest$statistic, 2), " *")
} else {
  paste0(round(Translation_ttest$statistic, 2), " n.s.")
}

# Rotation
Rotation_ttest <- t.test(Final_Sample_Girls$Rotation_Percent, Final_Sample_Boys$Rotation_Percent)
Rotation_t <- if (Rotation_ttest$p.value < 0.001) {
  paste0(round(Rotation_ttest$statistic, 2), " ***")
} else if (Rotation_ttest$p.value < 0.01) {
  paste0(round(Rotation_ttest$statistic, 2), " **")
} else if (Rotation_ttest$p.value < 0.05) {
  paste0(round(Rotation_ttest$statistic, 2), " *")
} else {
  paste0(round(Rotation_ttest$statistic, 2), " n.s.")
}

summary_table$T_Statistic <- c(Age_t, ParentEd_t, Relational_t, Spatial_t, Quantity_t, CMTT_t, Translation_t, Rotation_t)

summary_table <- summary_table %>%
  mutate(
    Girls_Mean_SD = paste0(Girls_Mean, " (", Girls_SD, ")"),
    Boys_Mean_SD = paste0(Boys_Mean, " (", Boys_SD, ")"),
    All_Mean_SD = paste0(All_Mean, " (", All_SD, ")")
  )

# Use base R to select specific columns if dplyr's select isn't working
formatted_summary_table <- summary_table[, c("Variable", 
                                             "Girls_Mean_SD", "Girls_Min", "Girls_Max", 
                                             "Boys_Mean_SD", "Boys_Min", "Boys_Max", 
                                             "T_Statistic", "All_Mean_SD", "All_Min", "All_Max")]

# write.csv(formatted_summary_table, file = "/path/to/file.csv", row.names = FALSE)

# Final Sample Skewness and Transformations -----------------------


# Parent Ed Skewness 
Ed_skewness <- skewness(Final_Sample$Parent_Ed_Cont) # 0.28

# Relational language skewness
Original_RL_skewness <- skewness(Final_Sample$Relational_Percent) # -1.66

# Yeo Johnson Transformation for Relational Language
YJ_Relational <- yeojohnson(Final_Sample$Relational_Percent)
Final_Sample$RL_transformed <- YJ_Relational$x.t
YJ_RL_skewness <- skewness(Final_Sample$RL_transformed) # -0.58

# Spatial language skewness
Original_Spatial_skewness <- skewness(Final_Sample$Spatial_Percent) # -1.55

# Yeo Johnson Transformation for Spatial Language
YJ_Spatial <- yeojohnson(Final_Sample$Spatial_Percent)
Final_Sample$Spatial_transformed <- YJ_Spatial$x.t
YJ_Spatial_skewness <- skewness(Final_Sample$Spatial_transformed) # -0.50

# Quantity/Other language skewness
Original_Quantity_Other_skewness <- skewness(Final_Sample$Quantity_Other_Percent) # -1.87

# Yeo Johnson Transformation for Quantity/Other Language
YJ_Quantity_Other <- yeojohnson(Final_Sample$Quantity_Other_Percent)
Final_Sample$Quantity_Other_transformed <- YJ_Quantity_Other$x.t
YJ_Quantity_Other_skewness <- skewness(Final_Sample$Quantity_Other_transformed) # -0.61

"See paper in Cognitive Development (link: 10.1016/j.cogdev.2025.101663) for 
rationale for Yeo-Johnson Transformation."

# Z-scoring variables for standardized regression models
CMTT_z <- scale(Final_Sample$CMTT_Percent)
Translation_z <- scale(Final_Sample$Translation_Percent)
Rotation_z <- scale(Final_Sample$Rotation_Percent)
RL_z <- scale(Final_Sample$RL_transformed)
SL_z <- scale(Final_Sample$Spatial_transformed)
QO_z <- scale(Final_Sample$Quantity_Other_transformed)
Age_z <- scale(Final_Sample$Age_Months)
Ed_z <- scale(Final_Sample$Parent_Ed_Cont)

# Regression Model 1: Relational Language Predicting CMTT Scores ----------
CMTT_Relational_Model_z <- lm(CMTT_z ~ RL_z + Age_z + Child_Gender + 
                                Ed_z, data = Final_Sample)

# Get the summary and confidence intervals for bootstrapping
CMTT_Relational_Summary_z <- summary(CMTT_Relational_Model_z)
CMTT_Relational_Effects_z <- summ(CMTT_Relational_Model_z, part.corr = TRUE)
CMTT_Relational_Boot_z <- Boot(CMTT_Relational_Model_z, R = 10000)
CMTT_Relational_Conf_z <- confint(CMTT_Relational_Boot_z, level = .95, type = "bca")

# Get tidy estimates and confidence intervals
CMTT_Relational_Estimates_z <- tidy(CMTT_Relational_Model_z)
CMTT_Relational_CIs_z <- as.data.frame(CMTT_Relational_Conf_z)
CMTT_Relational_CIs_z <- data.frame(lapply(CMTT_Relational_CIs_z, as.numeric))

# Get partial correlations
CMTT_Relational_part_r_z <- CMTT_Relational_Effects_z$coeftable[, "part.r"]

# Create the results table in APA format
CMTT_Relational_Results_z <- data.frame(
  Variable = CMTT_Relational_Estimates_z$term,
  Estimate = round(CMTT_Relational_Estimates_z$estimate, 2),
  `Std. Error` = paste0("(", round(CMTT_Relational_Estimates_z$std.error, 2), ")"),  
  `95% CI [LL, UL]` = paste0("[", round(CMTT_Relational_CIs_z[, 1], 2), ", ", round(CMTT_Relational_CIs_z[, 2], 2), "]"),
  `p-value` = ifelse(CMTT_Relational_Estimates_z$p.value < .001, "< .001", round(CMTT_Relational_Estimates_z$p.value, 3)),  
  `Partial r` = round(CMTT_Relational_part_r_z, 2)
)
# Export as CSV 
#write.csv(CMTT_Relational_Results_z, file = "/path/to/file/Model 1 Table.csv", row.names = FALSE)

# Plotting Results for Model 1 ----------------------------------
# Get residuals for Relational Language scores
RL_Plot <- lm(RL_z ~ Age_z + Child_Gender + Ed_z, data = Final_Sample)
RL_Plot_Residuals <- residuals(RL_Plot)

# Get residuals for CMTT scores 
CMTT_Plot <- lm(CMTT_z ~ Age_z + Child_Gender + Ed_z, data = Final_Sample)
CMTT_Plot_Residuals <- residuals(CMTT_Plot)

# Create a dataframe for AV plot
CMTT_RL_AV_Data <- data.frame(RL_Plot_Residuals, CMTT_Plot_Residuals)

# Create the AV plot 
CMTT_RL_Plot <- ggplot(CMTT_RL_AV_Data, aes(x = RL_Plot_Residuals, y = CMTT_Plot_Residuals)) +
  geom_point(size = 2) +  
  geom_smooth(method = "lm", se = FALSE, color = "black", linetype = "solid") +  
  labs(x = "Residuals of Relational Language", y = "Residuals of Mental Transformation Scores") +  
  theme_classic(base_size = 12) +  # APA-style theme
  theme(
    panel.border = element_rect(colour = "black", fill = NA, size = 1),
    axis.line = element_line(size = 1),
    axis.ticks = element_line(size = 0.8)
  )

# Regression Model 2: Spatial and Quantity/Other Language Predicting CMTT Scores ----------
CMTT_SQO_Model_z <- lm(CMTT_z ~ SL_z + QO_z + Age_z + Child_Gender + 
                         Ed_z, data = Final_Sample)

# Get the summary and confidence intervals for bootstrapping
CMTT_SQO_Summary_z <- summary(CMTT_SQO_Model_z)
CMTT_SQO_Effects_z <- summ(CMTT_SQO_Model_z, part.corr = TRUE)
CMTT_SQO_Boot_z <- Boot(CMTT_SQO_Model_z, R = 10000)
CMTT_SQO_Conf_z <- confint(CMTT_SQO_Boot_z, level = .95, type = "bca")

# Get tidy estimates and confidence intervals
CMTT_SQO_Estimates_z <- tidy(CMTT_SQO_Model_z)
CMTT_SQO_CIs_z <- as.data.frame(CMTT_SQO_Conf_z)
CMTT_SQO_CIs_z <- data.frame(lapply(CMTT_SQO_CIs_z, as.numeric))

# Get partial correlations
CMTT_SQO_part_r_z <- CMTT_SQO_Effects_z$coeftable[, "part.r"]

# Create the results table in APA format
CMTT_SQO_Results_z <- data.frame(
  Variable = CMTT_SQO_Estimates_z$term,
  Estimate = round(CMTT_SQO_Estimates_z$estimate, 2),
  `Std. Error` = paste0("(", round(CMTT_SQO_Estimates_z$std.error, 2), ")"),  
  `95% CI [LL, UL]` = paste0("[", round(CMTT_SQO_CIs_z[, 1], 2), ", ", round(CMTT_SQO_CIs_z[, 2], 2), "]"),
  `p-value` = ifelse(CMTT_SQO_Estimates_z$p.value < .001, "< .001", round(CMTT_SQO_Estimates_z$p.value, 3)),  
  `Partial r` = round(CMTT_SQO_part_r_z, 2)
)
# Export as CSV 
# #write.csv(CMTT_SQO_Results_z, file = "/Path/to/file/Model 2 Table.csv", row.names = FALSE)

# Plotting Results for Model 2 ----------------------------------
# Get residuals for Spatial Language scores
SL_Plot <- lm(SL_z ~ Age_z + Child_Gender + Ed_z, data = Final_Sample)
SL_Plot_Residuals <- residuals(SL_Plot)

# Get residuals for CMTT scores 
CMTT_Plot <- lm(CMTT_z ~ Age_z + Child_Gender + Ed_z, data = Final_Sample)
CMTT_Plot_Residuals <- residuals(CMTT_Plot)

# Create a dataframe for AV plot
CMTT_SL_AV_Data <- data.frame(RL_Plot_Residuals, CMTT_Plot_Residuals)

# Create the AV plot 
CMTT_SL_Plot <- ggplot(CMTT_SL_AV_Data, aes(x = SL_Plot_Residuals, y = CMTT_Plot_Residuals)) +
  geom_point(size = 2) +  
  geom_smooth(method = "lm", se = FALSE, color = "black", linetype = "solid") +  
  labs(x = "Residuals of Spatial Language", y = "Residuals of Mental Transformation Scores") +  
  theme_classic(base_size = 12) +  # APA-style theme
  theme(
    panel.border = element_rect(colour = "black", fill = NA, size = 1),
    axis.line = element_line(size = 1),
    axis.ticks = element_line(size = 0.8)
  )

# Regression Model 3: Relational Language Predicting Translation Scores ----------
Translation_Relational_Model_z <- lm(Translation_z ~ RL_z + Age_z + Child_Gender + 
                                       Ed_z, data = Final_Sample)

# Get the summary and confidence intervals for bootstrapping
Translation_Relational_Summary_z <- summary(Translation_Relational_Model_z)
Translation_Relational_Effects_z <- summ(Translation_Relational_Model_z, part.corr = TRUE)
Translation_Relational_Boot_z <- Boot(Translation_Relational_Model_z, R = 10000)
Translation_Relational_Conf_z <- confint(Translation_Relational_Boot_z, level = .95, type = "bca")

# Get tidy estimates and confidence intervals
Translation_Relational_Estimates_z <- tidy(Translation_Relational_Model_z)
Translation_Relational_CIs_z <- as.data.frame(Translation_Relational_Conf_z)
Translation_Relational_CIs_z <- data.frame(lapply(Translation_Relational_CIs_z, as.numeric))

# Get partial correlations
Translation_Relational_part_r_z <- Translation_Relational_Effects_z$coeftable[, "part.r"]

# Create the results table in APA format
Translation_Relational_Results_z <- data.frame(
  Variable = Translation_Relational_Estimates_z$term,
  Estimate = round(Translation_Relational_Estimates_z$estimate, 2),
  `Std. Error` = paste0("(", round(Translation_Relational_Estimates_z$std.error, 2), ")"),  
  `95% CI [LL, UL]` = paste0("[", round(Translation_Relational_CIs_z[, 1], 2), ", ", round(Translation_Relational_CIs_z[, 2], 2), "]"),
  `p-value` = ifelse(Translation_Relational_Estimates_z$p.value < .001, "< .001", round(Translation_Relational_Estimates_z$p.value, 3)),  
  `Partial r` = round(Translation_Relational_part_r_z, 2)
)
# Export as CSV 
#write.csv(Translation_Relational_Results_z, file = "/path/to/file/Model 3 Table.csv", row.names = FALSE)

# Plotting Results for Model 3 ----------------------------------
# Get residuals for Relational Language scores
RL_Plot <- lm(RL_z ~ Age_z + Child_Gender + Ed_z, data = Final_Sample)
RL_Plot_Residuals <- residuals(RL_Plot)

# Get residuals for Translation scores 
Translation_Plot <- lm(Translation_z ~ Age_z + Child_Gender + Ed_z, data = Final_Sample)
Translation_Plot_Residuals <- residuals(Translation_Plot)

# Create a dataframe for AV plot
Translation_RL_AV_Data <- data.frame(RL_Plot_Residuals, Translation_Plot_Residuals)

# Create the AV plot 
Translation_RL_Plot <- ggplot(Translation_RL_AV_Data, aes(x = RL_Plot_Residuals, y = Translation_Plot_Residuals)) +
  geom_point(size = 2) +  
  geom_smooth(method = "lm", se = FALSE, color = "black", linetype = "solid") +  
  labs(x = "Residuals of Relational Language", y = "Residuals of Mental Translation Scores") +  
  theme_classic(base_size = 12) +  # APA-style theme
  theme(
    panel.border = element_rect(colour = "black", fill = NA, size = 1),
    axis.line = element_line(size = 1),
    axis.ticks = element_line(size = 0.8)
  )

# Regression Model 4: Spatial and Quantity/Other Language Predicting Translation Scores ----------
Translation_SQO_Model_z <- lm(Translation_z ~ SL_z + QO_z + Age_z + Child_Gender + 
                                Ed_z, data = Final_Sample)

# Get the summary and confidence intervals for bootstrapping
Translation_SQO_Summary_z <- summary(Translation_SQO_Model_z)
Translation_SQO_Effects_z <- summ(Translation_SQO_Model_z, part.corr = TRUE)
Translation_SQO_Boot_z <- Boot(Translation_SQO_Model_z, R = 10000)
Translation_SQO_Conf_z <- confint(Translation_SQO_Boot_z, level = .95, type = "bca")

# Get tidy estimates and confidence intervals
Translation_SQO_Estimates_z <- tidy(Translation_SQO_Model_z)
Translation_SQO_CIs_z <- as.data.frame(Translation_SQO_Conf_z)
Translation_SQO_CIs_z <- data.frame(lapply(Translation_SQO_CIs_z, as.numeric))

# Get partial correlations
Translation_SQO_part_r_z <- Translation_SQO_Effects_z$coeftable[, "part.r"]

# Create the results table in APA format
Translation_SQO_Results_z <- data.frame(
  Variable = Translation_SQO_Estimates_z$term,
  Estimate = round(Translation_SQO_Estimates_z$estimate, 2),
  `Std. Error` = paste0("(", round(Translation_SQO_Estimates_z$std.error, 2), ")"),  
  `95% CI [LL, UL]` = paste0("[", round(Translation_SQO_CIs_z[, 1], 2), ", ", round(Translation_SQO_CIs_z[, 2], 2), "]"),
  `p-value` = ifelse(Translation_SQO_Estimates_z$p.value < .001, "< .001", round(Translation_SQO_Estimates_z$p.value, 3)),  
  `Partial r` = round(Translation_SQO_part_r_z, 2)
)
# Export as CSV 
#write.csv(Translation_SQO_Results_z, file = "/path/to/file/Model 4 Table.csv", row.names = FALSE)

# Plotting Results for Model 4 ----------------------------------
# Get residuals for Quantity/Other Language scores
QO_Plot <- lm(QO_z ~ Age_z + Child_Gender + Ed_z, data = Final_Sample)
QO_Plot_Residuals <- residuals(QO_Plot)

# Get residuals for Translation scores 
Translation_Plot <- lm(Translation_z ~ Age_z + Child_Gender + Ed_z, data = Final_Sample)
Translation_Plot_Residuals <- residuals(Translation_Plot)

# Create a dataframe for AV plot
Translation_QO_AV_Data <- data.frame(QO_Plot_Residuals, Translation_Plot_Residuals)

# Create the AV plot 
Translation_QO_Plot <- ggplot(Translation_QO_AV_Data, aes(x = QO_Plot_Residuals, y = Translation_Plot_Residuals)) +
  geom_point(size = 2) +  
  geom_smooth(method = "lm", se = FALSE, color = "black", linetype = "solid") +  
  labs(x = "Residuals of Quantity/Other Language", y = "Residuals of Mental Translation Scores") +  
  theme_classic(base_size = 12) +  # APA-style theme
  theme(
    panel.border = element_rect(colour = "black", fill = NA, size = 1),
    axis.line = element_line(size = 1),
    axis.ticks = element_line(size = 0.8)
  )

# Regression Model 5: Relational Language Predicting Rotation Scores ----------
Rotation_Relational_Model_z <- lm(Rotation_z ~ RL_z + Age_z + Child_Gender + 
                                    Ed_z, data = Final_Sample)

# Get the summary and confidence intervals for bootstrapping
Rotation_Relational_Summary_z <- summary(Rotation_Relational_Model_z)
Rotation_Relational_Effects_z <- summ(Rotation_Relational_Model_z, part.corr = TRUE)
Rotation_Relational_Boot_z <- Boot(Rotation_Relational_Model_z, R = 10000)
Rotation_Relational_Conf_z <- confint(Rotation_Relational_Boot_z, level = .95, type = "bca")

# Get tidy estimates and confidence intervals
Rotation_Relational_Estimates_z <- tidy(Rotation_Relational_Model_z)
Rotation_Relational_CIs_z <- as.data.frame(Rotation_Relational_Conf_z)
Rotation_Relational_CIs_z <- data.frame(lapply(Rotation_Relational_CIs_z, as.numeric))

# Get partial correlations
Rotation_Relational_part_r_z <- Rotation_Relational_Effects_z$coeftable[, "part.r"]

# Create the results table in APA format
Rotation_Relational_Results_z <- data.frame(
  Variable = Rotation_Relational_Estimates_z$term,
  Estimate = round(Rotation_Relational_Estimates_z$estimate, 2),
  `Std. Error` = paste0("(", round(Rotation_Relational_Estimates_z$std.error, 2), ")"),  
  `95% CI [LL, UL]` = paste0("[", round(Rotation_Relational_CIs_z[, 1], 2), ", ", round(Rotation_Relational_CIs_z[, 2], 2), "]"),
  `p-value` = ifelse(Rotation_Relational_Estimates_z$p.value < .001, "< .001", round(Rotation_Relational_Estimates_z$p.value, 3)),  
  `Partial r` = round(Rotation_Relational_part_r_z, 2)
)
# Export as CSV 
#write.csv(Rotation_Relational_Results_z, file = "/path/to/file/Model 5 Table.csv", row.names = FALSE)

# Plotting Results for Model 5 --------------------------------------------
# Get residuals for Relational Language scores
RL_Plot <- lm(RL_z ~ Age_z + Child_Gender + Ed_z, data = Final_Sample)
RL_Plot_Residuals <- residuals(RL_Plot)

# Get residuals for Rotation scores 
Rotation_Plot <- lm(Rotation_z ~ Age_z + Child_Gender + Ed_z, data = Final_Sample)
Rotation_Plot_Residuals <- residuals(Rotation_Plot)

# Create a dataframe for AV plot
Rotation_RL_AV_Data <- data.frame(RL_Plot_Residuals, Rotation_Plot_Residuals)

# Create the AV plot 
Rotation_RL_Plot <- ggplot(Rotation_RL_AV_Data, aes(x = RL_Plot_Residuals, y = Rotation_Plot_Residuals)) +
  geom_point(size = 2) +  
  geom_smooth(method = "lm", se = FALSE, color = "black", linetype = "solid") +  
  labs(x = "Residuals of Relational Language", y = "Residuals of Mental Rotation Scores") +  
  theme_classic(base_size = 12) +  # APA-style theme
  theme(
    panel.border = element_rect(colour = "black", fill = NA, size = 1),
    axis.line = element_line(size = 1),
    axis.ticks = element_line(size = 0.8)
  )

# Regression Model 6: Spatial and Quantity/Other Language Predicting Rotation Scores ----------
Rotation_SQO_Model_z <- lm(Rotation_z ~ SL_z + QO_z + Age_z + Child_Gender + 
                             Ed_z, data = Final_Sample)

# Get the summary and confidence intervals for bootstrapping
Rotation_SQO_Summary_z <- summary(Rotation_SQO_Model_z)
Rotation_SQO_Effects_z <- summ(Rotation_SQO_Model_z, part.corr = TRUE)
Rotation_SQO_Boot_z <- Boot(Rotation_SQO_Model_z, R = 10000)
Rotation_SQO_Conf_z <- confint(Rotation_SQO_Boot_z, level = .95, type = "bca")

# Get tidy estimates and confidence intervals
Rotation_SQO_Estimates_z <- tidy(Rotation_SQO_Model_z)
Rotation_SQO_CIs_z <- as.data.frame(Rotation_SQO_Conf_z)
Rotation_SQO_CIs_z <- data.frame(lapply(Rotation_SQO_CIs_z, as.numeric))

# Get partial correlations
Rotation_SQO_part_r_z <- Rotation_SQO_Effects_z$coeftable[, "part.r"]

# Create the results table in APA format
Rotation_SQO_Results_z <- data.frame(
  Variable = Rotation_SQO_Estimates_z$term,
  Estimate = round(Rotation_SQO_Estimates_z$estimate, 2),
  `Std. Error` = paste0("(", round(Rotation_SQO_Estimates_z$std.error, 2), ")"),  
  `95% CI [LL, UL]` = paste0("[", round(Rotation_SQO_CIs_z[, 1], 2), ", ", round(Rotation_SQO_CIs_z[, 2], 2), "]"),
  `p-value` = ifelse(Rotation_SQO_Estimates_z$p.value < .001, "< .001", round(Rotation_SQO_Estimates_z$p.value, 3)),  
  `Partial r` = round(Rotation_SQO_part_r_z, 2)
)
# Export as CSV 
#write.csv(Rotation_SQO_Results_z, file = "/path/to/file/Model 6 Table.csv", row.names = FALSE)

# Plotting Results for Model 6 ----------------------------------
SL_Plot <- lm(SL_z ~ Age_z + Child_Gender + Ed_z, data = Final_Sample)
SL_Plot_Residuals <- residuals(SL_Plot)

# Get residuals for Rotation scores 
Rotation_Plot <- lm(Rotation_z ~ Age_z + Child_Gender + Ed_z, data = Final_Sample)
Rotation_Plot_Residuals <- residuals(Rotation_Plot)

# Create a dataframe for AV plot
Rotation_SL_AV_Data <- data.frame(SL_Plot_Residuals, Rotation_Plot_Residuals)

# Create the AV plot 
Rotation_SL_Plot <- ggplot(Rotation_SL_AV_Data, aes(x = SL_Plot_Residuals, y = Rotation_Plot_Residuals)) +
  geom_point(size = 2) +  
  geom_smooth(method = "lm", se = FALSE, color = "black", linetype = "solid") +  
  labs(x = "Residuals of Spatial Language", y = "Residuals of Mental Rotation Scores") +  
  theme_classic(base_size = 12) +  # APA-style theme
  theme(
    panel.border = element_rect(colour = "black", fill = NA, size = 1),
    axis.line = element_line(size = 1),
    axis.ticks = element_line(size = 0.8)
  )

# Reliability -------------------------------------------------------------
Final_Sample$CMTT_z <- scale(Final_Sample$CMTT_Percent)
Final_Sample$Translation_z <- scale(Final_Sample$Translation_Percent)
Final_Sample$Rotation_z <- scale(Final_Sample$Rotation_Percent)
Final_Sample$RL_z <- scale(Final_Sample$RL_transformed)
Final_Sample$SL_z <- scale(Final_Sample$Spatial_transformed)
Final_Sample$QO_z <- scale(Final_Sample$Quantity_Other_transformed)
Final_Sample$Age_z <- scale(Final_Sample$Age_Months)
Final_Sample$Ed_z <- scale(Final_Sample$Parent_Ed_Cont)

alpha(Final_Sample[,c("RL_z","SL_z","QO_z")])

alpha(Final_Sample[,c("CMTT_z","Translation_z","Rotation_z")])

# Supplemental Models, Interaction Model, AgexRL Predicting CMTT scores ---------------------------------------------
# Interaction Model
CMTT_RLxAge <- lm(CMTT_z ~ RL_z*Age_z + Child_Gender + 
                    Ed_z, data = Final_Sample)

# Get the summary and confidence intervals for bootstrapping
CMTT_RLxAge_Summary_z <- summary(CMTT_RLxAge)
CMTT_RLxAge_Effects_z <- summ(CMTT_RLxAge, part.corr = TRUE)
CMTT_RLxAge_Boot_z <- Boot(CMTT_RLxAge, R = 10000)
CMTT_RLxAge_Conf_z <- confint(CMTT_RLxAge_Boot_z, level = .95, type = "bca")

# Get tidy estimates and confidence intervals
CMTT_RLxAge_Estimates_z <- tidy(CMTT_RLxAge)
CMTT_RLxAge_CIs_z <- as.data.frame(CMTT_RLxAge_Conf_z)
CMTT_RLxAge_CIs_z <- data.frame(lapply(CMTT_RLxAge_CIs_z, as.numeric))

# Get partial correlations
CMTT_RLxAge_part_r_z <- CMTT_RLxAge_Effects_z$coeftable[, "part.r"]

# Create the results table in APA format
CMTT_RLxAge_Results_z <- data.frame(
  Variable = CMTT_RLxAge_Estimates_z$term,
  Estimate = round(CMTT_RLxAge_Estimates_z$estimate, 2),
  `Std. Error` = paste0("(", round(CMTT_RLxAge_Estimates_z$std.error, 2), ")"),  
  `95% CI [LL, UL]` = paste0("[", round(CMTT_RLxAge_CIs_z[, 1], 2), ", ", round(CMTT_RLxAge_CIs_z[, 2], 2), "]"),
  `p-value` = ifelse(CMTT_RLxAge_Estimates_z$p.value < .001, "< .001", round(CMTT_RLxAge_Estimates_z$p.value, 3)),  
  `Partial r` = round(CMTT_RLxAge_part_r_z, 2)
)
# Export as CSV 
#write.csv(CMTT_RLxAge_Results_z, file = "/path/to/folder/Spatial Language CMTT Paper/Tables/Supplemental Model 1 Age.csv", row.names = FALSE)

# ANOVA for model 1 w/ and w/out relational x age interaction 
CMTT_RLxAge_Comp <- anova(CMTT_Relational_Model_z, CMTT_RLxAge)

CMTT_RLxAge_anova <- as.data.frame(CMTT_RLxAge_Comp)

# Rename columns in APA style
colnames(CMTT_RLxAge_anova) <- c("Df", "SS", "MSE", "F", "p")

# Add model comparison labels
CMTT_RLxAge_anova$Model <- c("Baseline Model", "RL × Age Interaction Model")

# Reorder columns to APA format
CMTT_RLxAge_anova <- CMTT_RLxAge_anova[, c("Model", "Df", "SS", "MSE", "F", "p")]

# Round values for APA formatting
CMTT_RLxAge_anova$SS <- round(CMTT_RLxAge_anova$SS, 3)
CMTT_RLxAge_anova$MSE<- round(CMTT_RLxAge_anova$MSE, 3)
CMTT_RLxAge_anova$F <- round(CMTT_RLxAge_anova$F, 3)
CMTT_RLxAge_anova$p <- ifelse(CMTT_RLxAge_anova$p < .001, "< .001", round(CMTT_RLxAge_anova$p, 3))

# --- Export APA table to CSV ---
#write.csv(CMTT_RLxAge_anova, file = "/path/to/folder/Spatial Language CMTT Paper/Tables/ANOVA Model 1 Age.csv", row.names = FALSE)

# Supplemental Models, Interaction Model, GenderxRL Predicting CMTT scores ---------------------------------------------
CMTT_RLxGender <- lm(CMTT_z ~ RL_z*Child_Gender + Age_z + 
                       Ed_z, data = Final_Sample)

# Get the summary and confidence intervals for bootstrapping
CMTT_RLxGender_Summary_z <- summary(CMTT_RLxGender)
CMTT_RLxGender_Effects_z <- summ(CMTT_RLxGender, part.corr = TRUE)
CMTT_RLxGender_Boot_z <- Boot(CMTT_RLxGender, R = 10000)
CMTT_RLxGender_Conf_z <- confint(CMTT_RLxGender_Boot_z, level = .95, type = "bca")

# Get tidy estimates and confidence intervals
CMTT_RLxGender_Estimates_z <- tidy(CMTT_RLxGender)
CMTT_RLxGender_CIs_z <- as.data.frame(CMTT_RLxGender_Conf_z)
CMTT_RLxGender_CIs_z <- data.frame(lapply(CMTT_RLxGender_CIs_z, as.numeric))

# Get partial correlations
CMTT_RLxGender_part_r_z <- CMTT_RLxGender_Effects_z$coeftable[, "part.r"]

# Create the results table in APA format
CMTT_RLxGender_Results_z <- data.frame(
  Variable = CMTT_RLxGender_Estimates_z$term,
  Estimate = round(CMTT_RLxGender_Estimates_z$estimate, 2),
  `Std. Error` = paste0("(", round(CMTT_RLxGender_Estimates_z$std.error, 2), ")"),  
  `95% CI [LL, UL]` = paste0("[", round(CMTT_RLxGender_CIs_z[, 1], 2), ", ", round(CMTT_RLxGender_CIs_z[, 2], 2), "]"),
  `p-value` = ifelse(CMTT_RLxGender_Estimates_z$p.value < .001, "< .001", round(CMTT_RLxGender_Estimates_z$p.value, 3)),  
  `Partial r` = round(CMTT_RLxGender_part_r_z, 2)
)
# Export as CSV 
#write.csv(CMTT_RLxGender_Results_z, file = "/path/to/folder/Spatial Language CMTT Paper/Tables/Supplemental Model 1 Gender.csv", row.names = FALSE)

# ANOVA for model 1 w/ and w/out relational x age interaction 
CMTT_RLxGender_Comp <- anova(CMTT_Relational_Model_z, CMTT_RLxGender)

CMTT_RLxGender_anova <- as.data.frame(CMTT_RLxGender_Comp)

# Rename columns in APA style
colnames(CMTT_RLxGender_anova) <- c("Df", "SS", "MSE", "F", "p")

# Add model comparison labels
CMTT_RLxGender_anova$Model <- c("Baseline Model", "RL × Age Interaction Model")

# Reorder columns to APA format
CMTT_RLxGender_anova <- CMTT_RLxGender_anova[, c("Model", "Df", "SS", "MSE", "F", "p")]

# Round values for APA formatting
CMTT_RLxGender_anova$SS <- round(CMTT_RLxGender_anova$SS, 3)
CMTT_RLxGender_anova$MSE<- round(CMTT_RLxGender_anova$MSE, 3)
CMTT_RLxGender_anova$F <- round(CMTT_RLxGender_anova$F, 3)
CMTT_RLxGender_anova$p <- ifelse(CMTT_RLxGender_anova$p < .001, "< .001", round(CMTT_RLxGender_anova$p, 3))

# --- Export APA table to CSV ---
#write.csv(CMTT_RLxGender_anova, file = "/path/to/folder/Spatial Language CMTT Paper/Tables/ANOVA Model 1 Gender.csv", row.names = FALSE)

# Supplemental Models, Interaction Model, SpatialxAge Predicting CMTT scores ---------------------------------------------
CMTT_SLxAge_Model <- lm(CMTT_z ~ SL_z*Age_z + QO_z + Child_Gender + 
                         Ed_z, data = Final_Sample)
summary(CMTT_SLxAge_Model)

# Get the summary and confidence intervals for bootstrapping
CMTT_SLxAge_Model_Summary_z <- summary(CMTT_SLxAge_Model)
CMTT_SLxAge_Model_Effects_z <- summ(CMTT_SLxAge_Model, part.corr = TRUE)
CMTT_SLxAge_Model_Boot_z <- Boot(CMTT_SLxAge_Model, R = 10000)
CMTT_SLxAge_Model_Conf_z <- confint(CMTT_SLxAge_Model_Boot_z, level = .95, type = "bca")

# Get tidy estimates and confidence intervals
CMTT_SLxAge_Model_Estimates_z <- tidy(CMTT_SLxAge_Model)
CMTT_SLxAge_Model_CIs_z <- as.data.frame(CMTT_SLxAge_Model_Conf_z)
CMTT_SLxAge_Model_CIs_z <- data.frame(lapply(CMTT_SLxAge_Model_CIs_z, as.numeric))

# Get partial correlations
CMTT_SLxAge_Model_part_r_z <- CMTT_SLxAge_Model_Effects_z$coeftable[, "part.r"]

# Create the results table in APA format
CMTT_SLxAge_Model_Results_z <- data.frame(
  Variable = CMTT_SLxAge_Model_Estimates_z$term,
  Estimate = round(CMTT_SLxAge_Model_Estimates_z$estimate, 2),
  `Std. Error` = paste0("(", round(CMTT_SLxAge_Model_Estimates_z$std.error, 2), ")"),  
  `95% CI [LL, UL]` = paste0("[", round(CMTT_SLxAge_Model_CIs_z[, 1], 2), ", ", round(CMTT_SLxAge_Model_CIs_z[, 2], 2), "]"),
  `p-value` = ifelse(CMTT_SLxAge_Model_Estimates_z$p.value < .001, "< .001", round(CMTT_SLxAge_Model_Estimates_z$p.value, 3)),  
  `Partial r` = round(CMTT_SLxAge_Model_part_r_z, 2)
)
# Export as CSV 
#write.csv(CMTT_SLxAge_Model_Results_z, file = "/path/to/folder/Spatial Language CMTT Paper/Tables/Supplemental Model 2 Age.csv", row.names = FALSE)

# ANOVA for model 2 w/ and w/out spatial x age interaction 
CMTT_SLxAge_Model_Comp <- anova(CMTT_SQO_Model_z, CMTT_SLxAge_Model)

CMTT_SLxAge_Model_anova <- as.data.frame(CMTT_SLxAge_Model_Comp)

# Rename columns in APA style
colnames(CMTT_SLxAge_Model_anova) <- c("Df", "SS", "MSE", "F", "p")

# Add model comparison labels
CMTT_SLxAge_Model_anova$Model <- c("Baseline Model", "SL × Age Interaction Model")

# Reorder columns to APA format
CMTT_SLxAge_Model_anova <- CMTT_SLxAge_Model_anova[, c("Model", "Df", "SS", "MSE", "F", "p")]

# Round values for APA formatting
CMTT_SLxAge_Model_anova$SS <- round(CMTT_SLxAge_Model_anova$SS, 3)
CMTT_SLxAge_Model_anova$MSE<- round(CMTT_SLxAge_Model_anova$MSE, 3)
CMTT_SLxAge_Model_anova$F <- round(CMTT_SLxAge_Model_anova$F, 3)
CMTT_SLxAge_Model_anova$p <- ifelse(CMTT_SLxAge_Model_anova$p < .001, "< .001", round(CMTT_SLxAge_Model_anova$p, 3))

# --- Export APA table to CSV ---
#write.csv(CMTT_SLxAge_Model_anova, file = "/path/to/folder/Spatial Language CMTT Paper/Tables/ANOVA Model 2 Age.csv", row.names = FALSE)

# Supplemental Models, Interaction Model, SpatialxGender Predicting CMTT scores ---------------------------------------------
CMTT_SLxGender_Model <- lm(CMTT_z ~ SL_z*Child_Gender + QO_z + Age_z + 
                          Ed_z, data = Final_Sample)

# Get the summary and confidence intervals for bootstrapping
CMTT_SLxGender_Model_Summary_z <- summary(CMTT_SLxGender_Model)
CMTT_SLxGender_Model_Effects_z <- summ(CMTT_SLxGender_Model, part.corr = TRUE)
CMTT_SLxGender_Model_Boot_z <- Boot(CMTT_SLxGender_Model, R = 10000)
CMTT_SLxGender_Model_Conf_z <- confint(CMTT_SLxGender_Model_Boot_z, level = .95, type = "bca")

# Get tidy estimates and confidence intervals
CMTT_SLxGender_Model_Estimates_z <- tidy(CMTT_SLxGender_Model)
CMTT_SLxGender_Model_CIs_z <- as.data.frame(CMTT_SLxGender_Model_Conf_z)
CMTT_SLxGender_Model_CIs_z <- data.frame(lapply(CMTT_SLxGender_Model_CIs_z, as.numeric))

# Get partial correlations
CMTT_SLxGender_Model_part_r_z <- CMTT_SLxGender_Model_Effects_z$coeftable[, "part.r"]

# Create the results table in APA format
CMTT_SLxGender_Model_Results_z <- data.frame(
  Variable = CMTT_SLxGender_Model_Estimates_z$term,
  Estimate = round(CMTT_SLxGender_Model_Estimates_z$estimate, 2),
  `Std. Error` = paste0("(", round(CMTT_SLxGender_Model_Estimates_z$std.error, 2), ")"),  
  `95% CI [LL, UL]` = paste0("[", round(CMTT_SLxGender_Model_CIs_z[, 1], 2), ", ", round(CMTT_SLxGender_Model_CIs_z[, 2], 2), "]"),
  `p-value` = ifelse(CMTT_SLxGender_Model_Estimates_z$p.value < .001, "< .001", round(CMTT_SLxGender_Model_Estimates_z$p.value, 3)),  
  `Partial r` = round(CMTT_SLxGender_Model_part_r_z, 2)
)
# Export as CSV 
#write.csv(CMTT_SLxGender_Model_Results_z, file = "/path/to/folder/Spatial Language CMTT Paper/Tables/Supplemental Model 2 Gender.csv", row.names = FALSE)

# ANOVA for model 2 w/ and w/out spatial x gender interaction 
CMTT_SLxGender_Model_Comp <- anova(CMTT_SQO_Model_z, CMTT_SLxGender_Model)

CMTT_SLxGender_Model_anova <- as.data.frame(CMTT_SLxGender_Model_Comp)

# Rename columns in APA style
colnames(CMTT_SLxGender_Model_anova) <- c("Df", "SS", "MSE", "F", "p")

# Add model comparison labels
CMTT_SLxGender_Model_anova$Model <- c("Baseline Model", "SL × Age Interaction Model")

# Reorder columns to APA format
CMTT_SLxGender_Model_anova <- CMTT_SLxGender_Model_anova[, c("Model", "Df", "SS", "MSE", "F", "p")]

# Round values for APA formatting
CMTT_SLxGender_Model_anova$SS <- round(CMTT_SLxGender_Model_anova$SS, 3)
CMTT_SLxGender_Model_anova$MSE<- round(CMTT_SLxGender_Model_anova$MSE, 3)
CMTT_SLxGender_Model_anova$F <- round(CMTT_SLxGender_Model_anova$F, 3)
CMTT_SLxGender_Model_anova$p <- ifelse(CMTT_SLxGender_Model_anova$p < .001, "< .001", round(CMTT_SLxGender_Model_anova$p, 3))

# --- Export APA table to CSV ---
#write.csv(CMTT_SLxGender_Model_anova, file = "/path/to/folder/Spatial Language CMTT Paper/Tables/ANOVA Model 2 Gender.csv", row.names = FALSE)


# Supplemental Models, Interaction Model, GenderxRL Predicting Translation scores ---------------------------------------------
Translation_RLxGender_Model <- lm(Translation_z ~ RL_z*Child_Gender + Age_z +
                                    Ed_z, data = Final_Sample)
summary(Translation_RLxGender_Model)

# Get the summary and confidence intervals for bootstrapping
Translation_RLxGender_Model_Summary_z <- summary(Translation_RLxGender_Model)
Translation_RLxGender_Model_Effects_z <- summ(Translation_RLxGender_Model, part.corr = TRUE)
Translation_RLxGender_Model_Boot_z <- Boot(Translation_RLxGender_Model, R = 10000)
Translation_RLxGender_Model_Conf_z <- confint(Translation_RLxGender_Model_Boot_z, level = .95, type = "bca")

# Get tidy estimates and confidence intervals
Translation_RLxGender_Model_Estimates_z <- tidy(Translation_RLxGender_Model)
Translation_RLxGender_Model_CIs_z <- as.data.frame(Translation_RLxGender_Model_Conf_z)
Translation_RLxGender_Model_CIs_z <- data.frame(lapply(Translation_RLxGender_Model_CIs_z, as.numeric))

# Get partial correlations
Translation_RLxGender_Model_part_r_z <- Translation_RLxGender_Model_Effects_z$coeftable[, "part.r"]

# Create the results table in APA format
Translation_RLxGender_Model_Results_z <- data.frame(
  Variable = Translation_RLxGender_Model_Estimates_z$term,
  Estimate = round(Translation_RLxGender_Model_Estimates_z$estimate, 2),
  `Std. Error` = paste0("(", round(Translation_RLxGender_Model_Estimates_z$std.error, 2), ")"),  
  `95% CI [LL, UL]` = paste0("[", round(Translation_RLxGender_Model_CIs_z[, 1], 2), ", ", round(Translation_RLxGender_Model_CIs_z[, 2], 2), "]"),
  `p-value` = ifelse(Translation_RLxGender_Model_Estimates_z$p.value < .001, "< .001", round(Translation_RLxGender_Model_Estimates_z$p.value, 3)),  
  `Partial r` = round(Translation_RLxGender_Model_part_r_z, 2)
)
# Export as CSV 
#write.csv(Translation_RLxGender_Model_Results_z, file = "/path/to/folder/Spatial Language CMTT Paper/Tables/Supplemental Model 3 Gender.csv", row.names = FALSE)

# ANOVA for model 1 w/ and w/out relational x gender interaction 
Translation_RLxGender_Model_Comp <- anova(Translation_Relational_Model_z, Translation_RLxGender_Model)

Translation_RLxGender_Model_anova <- as.data.frame(Translation_RLxGender_Model_Comp)

# Rename columns in APA style
colnames(Translation_RLxGender_Model_anova) <- c("Df", "SS", "MSE", "F", "p")

# Add model comparison labels
Translation_RLxGender_Model_anova$Model <- c("Baseline Model", "RL × Age Interaction Model")

# Reorder columns to APA format
Translation_RLxGender_Model_anova <- Translation_RLxGender_Model_anova[, c("Model", "Df", "SS", "MSE", "F", "p")]

# Round values for APA formatting
Translation_RLxGender_Model_anova$SS <- round(Translation_RLxGender_Model_anova$SS, 3)
Translation_RLxGender_Model_anova$MSE<- round(Translation_RLxGender_Model_anova$MSE, 3)
Translation_RLxGender_Model_anova$F <- round(Translation_RLxGender_Model_anova$F, 3)
Translation_RLxGender_Model_anova$p <- ifelse(Translation_RLxGender_Model_anova$p < .001, "< .001", round(Translation_RLxGender_Model_anova$p, 3))

# --- Export APA table to CSV ---
#write.csv(Translation_RLxGender_Model_anova, file = "/path/to/folder/Spatial Language CMTT Paper/Tables/ANOVA Model 3 Gender.csv", row.names = FALSE)


# Supplemental Models, Interaction Model, GenderxQOL Predicting Translation scores ---------------------------------------------
Translation_QOxGender_Model <- lm(Translation_z ~ QO_z*Child_Gender + SL_z + Age_z +
                                    Ed_z, data = Final_Sample)
summary(Translation_QOxGender_Model)

Translation_QOxGender_Model_Summary_z <- summary(Translation_QOxGender_Model)
Translation_QOxGender_Model_Effects_z <- summ(Translation_QOxGender_Model, part.corr = TRUE)
Translation_QOxGender_Model_Boot_z <- Boot(Translation_QOxGender_Model, R = 10000)
Translation_QOxGender_Model_Conf_z <- confint(Translation_QOxGender_Model_Boot_z, level = .95, type = "bca")

# Get tidy estimates and confidence intervals
Translation_QOxGender_Model_Estimates_z <- tidy(Translation_QOxGender_Model)
Translation_QOxGender_Model_CIs_z <- as.data.frame(Translation_QOxGender_Model_Conf_z)
Translation_QOxGender_Model_CIs_z <- data.frame(lapply(Translation_QOxGender_Model_CIs_z, as.numeric))

# Get partial correlations
Translation_QOxGender_Model_part_r_z <- Translation_QOxGender_Model_Effects_z$coeftable[, "part.r"]

# Create the results table in APA format
Translation_QOxGender_Model_Results_z <- data.frame(
  Variable = Translation_QOxGender_Model_Estimates_z$term,
  Estimate = round(Translation_QOxGender_Model_Estimates_z$estimate, 2),
  `Std. Error` = paste0("(", round(Translation_QOxGender_Model_Estimates_z$std.error, 2), ")"),  
  `95% CI [LL, UL]` = paste0("[", round(Translation_QOxGender_Model_CIs_z[, 1], 2), ", ", round(Translation_QOxGender_Model_CIs_z[, 2], 2), "]"),
  `p-value` = ifelse(Translation_QOxGender_Model_Estimates_z$p.value < .001, "< .001", round(Translation_QOxGender_Model_Estimates_z$p.value, 3)),  
  `Partial r` = round(Translation_QOxGender_Model_part_r_z, 2)
)
# Export as CSV 
#write.csv(Translation_QOxGender_Model_Results_z, file = "/path/to/folder/Spatial Language CMTT Paper/Tables/Supplemental Model 4 Gender.csv", row.names = FALSE)

# ANOVA for model 2 w/ and w/out spatial x age interaction 
Translation_QOxGender_Model_Comp <- anova(Translation_SQO_Model_z, Translation_QOxGender_Model)

Translation_QOxGender_Model_anova <- as.data.frame(Translation_QOxGender_Model_Comp)

# Rename columns in APA style
colnames(Translation_QOxGender_Model_anova) <- c("Df", "Sum_of_Squares", "Mean_Square", "F", "p")

# Add model comparison labels
Translation_QOxGender_Model_anova$Model <- c("Baseline Model", "SL × Age Interaction Model")

# Reorder columns to APA format
Translation_QOxGender_Model_anova <- Translation_QOxGender_Model_anova[, c("Model", "Df", "Sum_of_Squares", "Mean_Square", "F", "p")]

# Round values for APA formatting
Translation_QOxGender_Model_anova$Sum_of_Squares <- round(Translation_QOxGender_Model_anova$Sum_of_Squares, 3)
Translation_QOxGender_Model_anova$Mean_Square <- round(Translation_QOxGender_Model_anova$Mean_Square, 3)
Translation_QOxGender_Model_anova$F <- round(Translation_QOxGender_Model_anova$F, 3)
Translation_QOxGender_Model_anova$p <- ifelse(Translation_QOxGender_Model_anova$p < .001, "< .001", round(Translation_QOxGender_Model_anova$p, 3))

# --- Export APA table to CSV ---
#write.csv(Translation_QOxGender_Model_anova, file = "/path/to/folder/Spatial Language CMTT Paper/Tables/ANOVA Model 4 Gender.csv", row.names = FALSE)


# Supplemental Models, Interaction Model, SpatialxAge Predicting Rotation scores ---------------------------------------------
Rotation_SLxAge_Model <- lm(Rotation_z ~ SL_z*Age_z + QO_z  + Child_Gender + 
                             Ed_z, data = Final_Sample)
summary(Rotation_SLxAge_Model)

# Get the summary and confidence intervals for bootstrapping
Rotation_SLxAge_Model_Summary_z <- summary(Rotation_SLxAge_Model)
Rotation_SLxAge_Model_Effects_z <- summ(Rotation_SLxAge_Model, part.corr = TRUE)
Rotation_SLxAge_Model_Boot_z <- Boot(Rotation_SLxAge_Model, R = 10000)
Rotation_SLxAge_Model_Conf_z <- confint(Rotation_SLxAge_Model_Boot_z, level = .95, type = "bca")

# Get tidy estimates and confidence intervals
Rotation_SLxAge_Model_Estimates_z <- tidy(Rotation_SLxAge_Model)
Rotation_SLxAge_Model_CIs_z <- as.data.frame(Rotation_SLxAge_Model_Conf_z)
Rotation_SLxAge_Model_CIs_z <- data.frame(lapply(Rotation_SLxAge_Model_CIs_z, as.numeric))

# Get partial correlations
Rotation_SLxAge_Model_part_r_z <- Rotation_SLxAge_Model_Effects_z$coeftable[, "part.r"]

# Create the results table in APA format
Rotation_SLxAge_Model_Results_z <- data.frame(
  Variable = Rotation_SLxAge_Model_Estimates_z$term,
  Estimate = round(Rotation_SLxAge_Model_Estimates_z$estimate, 2),
  `Std. Error` = paste0("(", round(Rotation_SLxAge_Model_Estimates_z$std.error, 2), ")"),  
  `95% CI [LL, UL]` = paste0("[", round(Rotation_SLxAge_Model_CIs_z[, 1], 2), ", ", round(Rotation_SLxAge_Model_CIs_z[, 2], 2), "]"),
  `p-value` = ifelse(Rotation_SLxAge_Model_Estimates_z$p.value < .001, "< .001", round(Rotation_SLxAge_Model_Estimates_z$p.value, 3)),  
  `Partial r` = round(Rotation_SLxAge_Model_part_r_z, 2)
)
# Export as CSV 
#write.csv(Rotation_SLxAge_Model_Results_z, file = "/path/to/folder/Spatial Language CMTT Paper/Tables/Supplemental Model 6 Age.csv", row.names = FALSE)

# ANOVA for model 2 w/ and w/out spatial x age interaction 
Rotation_SLxAge_Model_Comp <- anova(Rotation_SQO_Model_z, Rotation_SLxAge_Model)

Rotation_SLxAge_Model_anova <- as.data.frame(Rotation_SLxAge_Model_Comp)

# Rename columns in APA style
colnames(Rotation_SLxAge_Model_anova) <- c("Df", "SS", "MSE", "F", "p")

# Add model comparison labels
Rotation_SLxAge_Model_anova$Model <- c("Baseline Model", "SL × Age Interaction Model")

# Reorder columns to APA format
Rotation_SLxAge_Model_anova <- Rotation_SLxAge_Model_anova[, c("Model", "Df", "SS", "MSE", "F", "p")]

# Round values for APA formatting
Rotation_SLxAge_Model_anova$SS <- round(Rotation_SLxAge_Model_anova$SS, 3)
Rotation_SLxAge_Model_anova$MSE<- round(Rotation_SLxAge_Model_anova$MSE, 3)
Rotation_SLxAge_Model_anova$F <- round(Rotation_SLxAge_Model_anova$F, 3)
Rotation_SLxAge_Model_anova$p <- ifelse(Rotation_SLxAge_Model_anova$p < .001, "< .001", round(Rotation_SLxAge_Model_anova$p, 3))

# --- Export APA table to CSV ---
#write.csv(Rotation_SLxAge_Model_anova, file = "/path/to/folder/Spatial Language CMTT Paper/Tables/ANOVA Model 6 Age.csv", row.names = FALSE)
