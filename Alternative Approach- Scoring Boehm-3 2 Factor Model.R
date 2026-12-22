library(readxl)
Boehm_FA2 <- read_excel("/path/to/Boehm FA.xlsx")

Nearest <- as.numeric(Boehm_FA2$Nearest)
Finished <- as.numeric(Boehm_FA2$Finished)
Smallest <- as.numeric(Boehm_FA2$Smallest)
Across <- as.numeric(Boehm_FA2$Across)
Different <- as.numeric(Boehm_FA2$Different)
Longest <- as.numeric(Boehm_FA2$Longest)
InFront <- as.numeric(Boehm_FA2$InFront)
Both <- as.numeric(Boehm_FA2$Both)
Around <- as.numeric(Boehm_FA2$Around)
Tallest <- as.numeric(Boehm_FA2$Tallest)
Many <- as.numeric(Boehm_FA2$Many)
Same <- as.numeric(Boehm_FA2$Same)
Most <- as.numeric(Boehm_FA2$Most)
Largest <- as.numeric(Boehm_FA2$Largest)
Before <- as.numeric(Boehm_FA2$Before)
Farthest <- as.numeric(Boehm_FA2$Farthest)
Lowest <- as.numeric(Boehm_FA2$Lowest)
Shortest <- as.numeric(Boehm_FA2$Shortest)
Last <- as.numeric(Boehm_FA2$Last)
Bottom <- as.numeric(Boehm_FA2$Bottom)
Together <- as.numeric(Boehm_FA2$Together)
Some <- as.numeric(Boehm_FA2$Some)
Middle <- as.numeric(Boehm_FA2$Middle)
First <- as.numeric(Boehm_FA2$First)
Between <- as.numeric(Boehm_FA2$Between)
Least <- as.numeric(Boehm_FA2$Least)

Boehm_FA2$Boehm_Total <- rowSums(cbind(Nearest, Finished, Smallest, Across, Different,
                                   Longest, InFront, Both, Around, Tallest, Many, 
                                   Same, Most, Largest, Before, Farthest, Lowest, 
                                   Shortest, Last, Bottom, Together, Some, Middle,
                                   First, Between, Least), na.rm = TRUE)

Boehm_Max_Score <- 52

Boehm_FA2$Total_Percent <- (Boehm_FA2$Boehm_Total / Boehm_Max_Score) *100

Boehm_FA2$Factor1_Raw <- rowSums(cbind(Nearest, Smallest, Across, Longest, InFront, 
                                       Tallest, Many, Most, Middle, Between), 
                                 na.rm = TRUE)

F1_Max <- 20

Boehm_FA2$F1_Percent <- (Boehm_FA2$Factor1_Raw / F1_Max) *100

Boehm_FA2$Factor2_Raw <- rowSums(cbind(Finished, Different,Both, Around,
                                       Same, Largest, Before, Farthest, Lowest, 
                                       Shortest, Last, Bottom, Together, Some), 
                                 na.rm = TRUE)
F2_Max <- 28

Boehm_FA2$F2_Percent <- (Boehm_FA2$Factor2_Raw / F2_Max) *100

write.csv(Boehm_FA2, "/path/to/Boehm-3 2 Factor Model Scores.csv")







