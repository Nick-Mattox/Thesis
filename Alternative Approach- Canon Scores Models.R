library(tidyverse)
library(readxl)
library(dplyr)
library(mosaic)
library(ggplot2)
library(ggthemes)
library(moments)
library(lsr)
library(car)
library(pwr)
library(dbplyr)
library(DescTools)
library(cowplot)
library(MASS)
library(lavaan)
source("/path/to/semipartialCalc function.R")
Test_dat <- read.csv("/path/to/Test with Canon Scores.csv")

Test_Sample <- subset(Test_dat, Usable == 1)
Test_n <- nrow(Test_Sample) # 113 participants

CMTT_SL_Model <- lm(CMTT_Percent ~ Spatial_Language_Percent + Age_Months + Child_Gender
                       + Parent_Ed_Updated, data = Test_Sample)
summary(CMTT_SL_Model)
# Everything is significant

CMTT_DL_Model <- lm(CMTT_Percent ~ Dimensional_Language_Percent + Age_Months + Child_Gender
                    + Parent_Ed_Updated, data = Test_Sample)
summary(CMTT_DL_Model)
# Everything is significant

CMTT_LL_Model <- lm(CMTT_Percent ~ Location_Language_Percent + Age_Months + Child_Gender
                    + Parent_Ed_Updated, data = Test_Sample)
summary(CMTT_LL_Model)

CMTT_SL_NSL_Model <- lm(CMTT_Percent ~ Spatial_Language_Percent + NonSpatial_Language_Percent +
                          Age_Months + Child_Gender + Parent_Ed_Updated, data = Test_Sample)
summary(CMTT_SL_NSL_Model)
# Age, gender, and parent education

CMTT_All_Model <- lm(CMTT_Percent ~ Dimensional_Language_Percent + Location_Language_Percent +
                       Pattern_Language_Percent + Quantity_Language_Percent + Other_Language_Percent +
                       Age_Months + Child_Gender + Parent_Ed_Updated, data = Test_Sample)
summary(CMTT_All_Model)

CMTT_SL_All_Other_Model <- lm(CMTT_Percent ~ Spatial_Dadj_LanguagePercent + All_Other_Language_Percent +
                          Age_Months + Child_Gender + Parent_Ed_Updated, data = Test_Sample)
summary(CMTT_SL_All_Other_Model)
# Age, gender, and parent ed are significant. Spatial + dimensional words is at p = .061

Translation_SL_All_Other_Model <- lm(Translation_Total_Percent ~ Spatial_Dadj_LanguagePercent + All_Other_Language_Percent +
                                Age_Months + Child_Gender + Parent_Ed_Updated, data = Test_Sample)
summary(Translation_SL_All_Other_Model)

# Age, gender, and parent ed are significant. Spatial + dimensional words is at p = 0.116

Rotation_SL_All_Other_Model <- lm(Rotation_Total_Percent ~ Spatial_Dadj_LanguagePercent + All_Other_Language_Percent +
                                       Age_Months + Child_Gender + Parent_Ed_Updated, data = Test_Sample)
summary(Rotation_SL_All_Other_Model)
# Just age is is significant. Spatial + dimensional words is at p = 0.083