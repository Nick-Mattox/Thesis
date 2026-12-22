library(readxl)
Boehm_FA3 <- read_excel("/path/to/Boehm FA.xlsx")

Nearest <- as.numeric(Boehm_FA3$Nearest)
Finished <- as.numeric(Boehm_FA3$Finished)
Smallest <- as.numeric(Boehm_FA3$Smallest)
Across <- as.numeric(Boehm_FA3$Across)
Different <- as.numeric(Boehm_FA3$Different)
Longest <- as.numeric(Boehm_FA3$Longest)
InFront <- as.numeric(Boehm_FA3$InFront)
Both <- as.numeric(Boehm_FA3$Both)
Around <- as.numeric(Boehm_FA3$Around)
Tallest <- as.numeric(Boehm_FA3$Tallest)
Many <- as.numeric(Boehm_FA3$Many)
Same <- as.numeric(Boehm_FA3$Same)
Most <- as.numeric(Boehm_FA3$Most)
Largest <- as.numeric(Boehm_FA3$Largest)
Before <- as.numeric(Boehm_FA3$Before)
Farthest <- as.numeric(Boehm_FA3$Farthest)
Lowest <- as.numeric(Boehm_FA3$Lowest)
Shortest <- as.numeric(Boehm_FA3$Shortest)
Last <- as.numeric(Boehm_FA3$Last)
Bottom <- as.numeric(Boehm_FA3$Bottom)
Together <- as.numeric(Boehm_FA3$Together)
Some <- as.numeric(Boehm_FA3$Some)
Middle <- as.numeric(Boehm_FA3$Middle)
First <- as.numeric(Boehm_FA3$First)
Between <- as.numeric(Boehm_FA3$Between)
Least <- as.numeric(Boehm_FA3$Least)

Boehm_FA3$Boehm_Total <- rowSums(cbind(Nearest, Finished, Smallest, Across, Different,
                                       Longest, InFront, Both, Around, Tallest, Many, 
                                       Same, Most, Largest, Before, Farthest, Lowest, 
                                       Shortest, Last, Bottom, Together, Some, Middle,
                                       First, Between, Least), na.rm = TRUE)

Boehm_Max_Score <- 52

Boehm_FA3$Total_Percent <- (Boehm_FA3$Boehm_Total / Boehm_Max_Score) *100

Boehm_FA3$F1_Raw <- rowSums(cbind(Nearest, Smallest, Across, Longest, Both, 
                                  Tallest), na.rm = TRUE)

F1_Max <- 12
Boehm_FA3$F1_Percent <- (Boehm_FA3$F1_Raw / F1_Max) *100

Boehm_FA3$F2_Raw <- rowSums(cbind(Different, Around, Tallest, Farthest, Lowest, 
                                  Shortest, Last, Bottom, Together, Some, Middle,
                                  Between, Least), na.rm = TRUE)

F2_Max <- 26
Boehm_FA3$F2_Percent <- (Boehm_FA3$F2_Raw / F2_Max) *100

Boehm_FA3$F3_Raw <- rowSums(cbind(Finished, Many, Some, Most, Largest, First),
                            na.rm = TRUE)

F3_Max <- 12
Boehm_FA3$F3_Percent <- (Boehm_FA3$F3_Raw / F3_Max) *100

write.csv(Boehm_FA3, "/path/to/Boehm-3 3 Factor Model Scores.csv")
