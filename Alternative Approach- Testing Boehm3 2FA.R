library(readxl)
library(car)
library(lsr)
Boehm_FA2 <- read_excel("/path/to/Data with 2FA Boehm.xlsx")
source("path/to/semipartialCalc function.R")

BOEHM_mean <-mean(Boehm_FA2$Boehm_Total_Percent) # = 88.99%
BOEHM_sd <-sd(Boehm_FA2$Boehm_Total_Percent) # = 13.18%
BOEHM_min <- min(Boehm_FA2$Boehm_Total_Percent) # 28.85%
BOEHM_max <- max(Boehm_FA2$Boehm_Total_Percent) # 100%

F1_mean <-mean(Boehm_FA2$F1_Percent) # = 90.39%
F1_sd <-sd(Boehm_FA2$F1_Percent) # = 13.85% 
# Any score below 48.84% is an outlier, 4 outliers
F1_min <-min(Boehm_FA2$F1_Percent) # = 25%
F1_max <-max(Boehm_FA2$F1_Percent) # = 100

F2_mean <-mean(Boehm_FA2$F2_Percent) # = 89.43%
F2_sd <-sd(Boehm_FA2$F2_Percent) # = 13.73%
# Any score below 48.24% is an outlier, 1 outlier
F2_min <-min(Boehm_FA2$F2_Percent) # = 34.62%
F2_max <-max(Boehm_FA2$F2_Percent) # = 100

CMTT_2Factor_F1 <- lm(CMTT_Percent ~ F1_Percent + Age + Child_Gender
                      + Parent_Education, data = Boehm_FA2)
sr2_CMTT_2Factor_F1 <- semipartialCalc(CMTT_2Factor_F1)
summary(CMTT_2Factor_F1)

# F1 by itself is significant, p = .009 sr2 = 0.05

CMTT_2Factor_F2 <- lm(CMTT_Percent ~ F2_Percent + Age + Child_Gender
                      + Parent_Education, data = Boehm_FA2)
sr2_CMTT_2Factor_F2 <- semipartialCalc(CMTT_2Factor_F2)
summary(CMTT_2Factor_F2)

#F2 is significant, p = .012, semipartial correlation = 0.05

CMTT_2Factor_All <- lm(CMTT_Percent ~ F1_Percent + F2_Percent + Age + Child_Gender 
                       + Parent_Education, data = Boehm_FA2)
sr2_CMTT_2Factor_All <- semipartialCalc(CMTT_2Factor_All)
summary(CMTT_2Factor_All)
#Neither is significant