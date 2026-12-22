library(readxl)
library(car)
library(lsr)
Boehm_FA3 <- read_excel("/path/to/Data with 3FA Boehm.xlsx")
source("/path/to/semipartialCalc function.R")

BOEHM_mean <-mean(Boehm_FA3$Boehm_Total_Percent) # = 88.99%
BOEHM_sd <-sd(Boehm_FA3$Boehm_Total_Percent) # = 13.18%
BOEHM_min <- min(Boehm_FA3$Boehm_Total_Percent) # 28.85%
BOEHM_max <- max(Boehm_FA3$Boehm_Total_Percent) # 100%

F1_mean <-mean(Boehm_FA3$F1_Percent) # = 95.18%
F1_sd <-sd(Boehm_FA3$F1_Percent) # = 12.92% 
# Any score below 56.42% is an outlier, 4 outliers
F1_min <-min(Boehm_FA3$F1_Percent) # = 41.67% 
F1_max <-max(Boehm_FA3$F1_Percent) # = 100

F2_mean <-mean(Boehm_FA3$F2_Percent) # = 85.82%
F2_sd <-sd(Boehm_FA3$F2_Percent) # = 15.81%
# Any score below 38.39% is an outlier, 1 outlier
F2_min <-min(Boehm_FA3$F2_Percent) # = 34.62%
F2_max <-max(Boehm_FA3$F2_Percent) # = 100

F3_mean <-mean(Boehm_FA3$F3_Percent) # = 90.77%
F3_sd <-sd(Boehm_FA3$F3_Percent) # = 16.07%
# Any score below 42.56% is an outlier, 2 outliers
F3_min <-min(Boehm_FA3$F3_Percent) # = 0
F3_max <-max(Boehm_FA3$F3_Percent) # = 100

CMTT_3Factor_F1 <- lm(CMTT_Percent ~ F1_Percent + Age + Child_Gender
                          + Parent_Education, data = Boehm_FA3)
sr2_CMTT_3Factor_F1 <- semipartialCalc(CMTT_3Factor_F1)
summary(CMTT_3Factor_F1)

# F1 by itself isn't significant

CMTT_3Factor_F2 <- lm(CMTT_Percent ~ F2_Percent + Age + Child_Gender
                      + Parent_Education, data = Boehm_FA3)
sr2_CMTT_3Factor_F2 <- semipartialCalc(CMTT_3Factor_F2)
summary(CMTT_3Factor_F2)

#F2 is significant at p < .001 semipartial correlation = 0.09

CMTT_3Factor_F3 <- lm(CMTT_Percent ~ F3_Percent + Age + Child_Gender
                      + Parent_Education, data = Boehm_FA3)
sr2_CMTT_3Factor_F3 <- semipartialCalc(CMTT_3Factor_F3)
summary(CMTT_3Factor_F3)
# F3 isn't significant

CMTT_3Factor_All <- lm(CMTT_Percent ~ F1_Percent + F2_Percent + F3_Percent + Age 
                       + Child_Gender + Parent_Education, data = Boehm_FA3)
sr2_CMTT_3Factor_All <- semipartialCalc(CMTT_3Factor_All)
summary(CMTT_3Factor_All)

#F2 is significant, p < .001 semipartial correlation = 0.09






