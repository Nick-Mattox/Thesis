"This is the script for calculating Boehm-3 scores based on the categories assigned
in the version for children aged 3-5 years. There are 13 spatial words, 10 
quantity words, and 3 time/other words. Each word is tested twice, with 1 point
per correct response."


library(readxl)
Boehm <- read_excel("/path/to/Boehm Scores.xlsx")

Nearest <- as.numeric(Boehm$Nearest)
Finished <- as.numeric(Boehm$Finished)
Smallest <- as.numeric(Boehm$Smallest)
Across <- as.numeric(Boehm$Across)
Different <- as.numeric(Boehm$Different)
Longest <- as.numeric(Boehm$Longest)
InFront <- as.numeric(Boehm$InFront)
Both <- as.numeric(Boehm$Both)
Around <- as.numeric(Boehm$Around)
Tallest <- as.numeric(Boehm$Tallest)
Many <- as.numeric(Boehm$Many)
Same <- as.numeric(Boehm$Same)
Most <- as.numeric(Boehm$Most)
Largest <- as.numeric(Boehm$Largest)
Before <- as.numeric(Boehm$Before)
Farthest <- as.numeric(Boehm$Farthest)
Lowest <- as.numeric(Boehm$Lowest)
Shortest <- as.numeric(Boehm$Shortest)
Last <- as.numeric(Boehm$Last)
Bottom <- as.numeric(Boehm$Bottom)
Together <- as.numeric(Boehm$Together)
Some <- as.numeric(Boehm$Some)
Middle <- as.numeric(Boehm$Middle)
First <- as.numeric(Boehm$First)
Between <- as.numeric(Boehm$Between)
Least <- as.numeric(Boehm$Least)

Boehm$Space_Raw <- rowSums(cbind(Nearest, Across, InFront, Around, Before, 
                                 Farthest, Lowest, Last, Bottom, Together,
                                 Middle, First, Between), na.rm = TRUE)
Space_Max_Score <- 26

Boehm$Space_Percent <- (Boehm$Space_Raw / Space_Max_Score) * 100 
                           
Boehm$Quantity_Raw <- rowSums(cbind(Smallest, Longest, Both, Tallest, Many, Most,
                                    Largest, Shortest, Some, Least), na.rm = TRUE)

Quantity_Max_Score <- 20

Boehm$Quantity_Percent <- (Boehm$Quantity_Raw / Quantity_Max_Score) * 100                               
                       
                              
Boehm$Time_Other_Raw <- rowSums(cbind(Finished, Different, Same), na.rm = TRUE)

TimeOther_Max_Score <- 6

Boehm$Time_Other_Percent <- (Boehm$Time_Other_Raw / TimeOther_Max_Score) * 100    

write.csv(Boehm, "/path/to/Boehm Subscores.csv")
