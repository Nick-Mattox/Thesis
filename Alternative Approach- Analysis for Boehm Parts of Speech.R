library(car)
library(lsr)
library(readxl)
Speech <- read_excel("/Users/nickmattox/Desktop/Data with Speech Scores.xlsx")
source("/Users/nickmattox/Desktop/Personal /FIU Classes/Spring 2023 Classes/Quantative Methods II/Lecture Content/Week 14 Lecture Content/semipartialCalc function.R")

BOEHM_mean <-mean(Speech$Total_Percent) # = 88.99%
BOEHM_sd <-sd(Speech$Total_Percent) # = 13.18%
# Any score below 49.45% is an outlier, 2 outliers
BOEHM_min <- min(Speech$Total_Percent) # 28.85%
BOEHM_max <- max(Speech$Total_Percent) # 100%

#All prepositions are spatial
Prepositions_mean <-mean(Speech$Prepositions_Percent) # = 81.37%
Prepositions_sd <-sd(Speech$Prepositions_Percent) # = 17.8% 
# Any score below 27.97% is an outlier, 4 outliers
Prepositions_min <-min(Speech$Prepositions_Percent) # = 20% 
Prepositions_max <-max(Speech$Prepositions_Percent) # = 100%

Adjectives_mean <-mean(Speech$Adjectives_Percent) # = 91.33%
Adjectives_sd <-sd(Speech$Adjectives_Percent) # = 12.96%
# Any score below 52.45% is an outlier, 3 outliers
Adjectives_min <-min(Speech$Adjectives_Percent) # = 31.25%
Adjectives_max <-max(Speech$Adjectives_Percent) # = 100%

Spatial_Adjectives_mean <-mean(Speech$Spatial_Adjectives_Percent) # = 91.37%
Spatial_Adjectives_sd <-sd(Speech$Spatial_Adjectives_Percent) # = 15.35%
# Any score below 45.31% is an outlier, 3 outliers
Spatial_Adjectives_min <-min(Speech$Spatial_Adjectives_Percent) # = 40%
Spatial_Adjectives_max <-max(Speech$Spatial_Adjectives_Percent) # = 100%

Quantity_Adjectives_mean <-mean(Speech$Quantity_Adjectives_Percent) # = 90.47%
Quantity_Adjectives_sd <-sd(Speech$Quantity_Adjectives_Percent) # = 14.01%
# Any score below 48.42% is an outlier, 2 outliers
Quantity_Adjectives_min <-min(Speech$Quantity_Adjectives_Percent) # = 22.22%
Quantity_Adjectives_max <-max(Speech$Quantity_Adjectives_Percent) # = 100%

TO_Adjectives_mean <-mean(Speech$TO_Adjectives_Percent) # = 95.1%
TO_Adjectives_sd <-sd(Speech$TO_Adjectives_Percent) # = 15.75%
# Any score below 47.85% is an outlier, 1 outlier
TO_Adjectives_min <-min(Speech$TO_Adjectives_Percent) # = 0
TO_Adjectives_max <-max(Speech$TO_Adjectives_Percent) # = 100

Nouns_mean <-mean(Speech$Nouns_Percent) # = 86.11%
Nouns_sd <-sd(Speech$Nouns_Percent) # = 21.25%
# Any score below 22.37% is an outlier, 2 outliers
Nouns_min <-min(Speech$Nouns_Percent) # = 0%
Nouns_max <-max(Speech$Nouns_Percent) # = 100%

Verbs_mean <-mean(Speech$Verbs_Percent) # = 93.63%
Verbs_sd <-sd(Speech$Verbs_Percent) # = 15.61%
# Any score below 46.80% is an outlier, 1 outlier
Verbs_min <-min(Speech$Verbs_Percent) # = 25%
Verbs_max <-max(Speech$Verbs_Percent) # = 100

#Regression Models
CMTT_Prepositions <- lm(CMTT_Percent ~ Prepositions_Percent + Age + Child_Gender
                      + Parent_Education, data = Speech)

sr2_CMTT_Prepositions <- semipartialCalc(CMTT_Prepositions)
summary(CMTT_Prepositions)
# Prepositions and age are significant sr2 for prepositions is 0.05


CMTT_Adjectives <- lm(CMTT_Percent ~ Adjectives_Percent + Age + Child_Gender
                        + Parent_Education, data = Speech)

sr2_CMTT_Adjectives <- semipartialCalc(CMTT_Adjectives)
summary(CMTT_Adjectives)
# Adjectives and age are significant sr2 for Adjectives is 0.04

CMTT_Spatial_Adjectives <- lm(CMTT_Percent ~ Spatial_Adjectives_Percent + Age + Child_Gender
                      + Parent_Education, data = Speech)

sr2_CMTT_Spatial_Adjectives <- semipartialCalc(CMTT_Spatial_Adjectives)
summary(CMTT_Spatial_Adjectives)
# Spatial adjectives and age are significant sr2 for spatial adjectives is 0.04

CMTT_Quantity_Adjectives <- lm(CMTT_Percent ~ Quantity_Adjectives_Percent + Age + Child_Gender
                              + Parent_Education, data = Speech)

sr2_CMTT_Quantity_Adjectives <- semipartialCalc(CMTT_Quantity_Adjectives)
summary(CMTT_Quantity_Adjectives)
# Quantity adjectives and age are significant sr2 for quantity adjectives is 0.03

CMTT_Nouns <- lm(CMTT_Percent ~ Nouns_Percent + Age + Child_Gender
                      + Parent_Education, data = Speech)

sr2_CMTT_Nouns <- semipartialCalc(CMTT_Nouns)
summary(CMTT_Nouns)
# Nouns and age are both significant, sr2 for nouns is 0.06

CMTT_Verbs <- lm(CMTT_Percent ~ Verbs_Percent + Age + Child_Gender
                 + Parent_Education, data = Speech)

sr2_CMTT_Verbs <- semipartialCalc(CMTT_Verbs)
summary(CMTT_Verbs)
# Just age

CMTT_All <- lm(CMTT_Percent ~ Prepositions_Percent + Adjectives_Percent + Nouns_Percent +
                 Verbs_Percent + Age + Child_Gender + Parent_Education, data = Speech)

sr2_CMTT_All <- semipartialCalc(CMTT_All)
summary(CMTT_All)
# Just age

CMTT_Spatial_All <- lm(CMTT_Percent ~ Prepositions_Percent + Spatial_Adjectives_Percent + 
                         Age + Child_Gender + Parent_Education, data = Speech)

sr2_CMTT_Spatial_All <- semipartialCalc(CMTT_Spatial_All)
summary(CMTT_Spatial_All)
# Just age


