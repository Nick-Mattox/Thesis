library(car)
library(lsr)
library(readxl)
Speech <- read_excel("/path/to/Boehm FA.xlsx")
source("/path/to/semipartialCalc function.R")

Nearest <- as.numeric(Speech$Nearest)
Finished <- as.numeric(Speech$Finished)
Smallest <- as.numeric(Speech$Smallest)
Across <- as.numeric(Speech$Across)
Different <- as.numeric(Speech$Different)
Longest <- as.numeric(Speech$Longest)
InFront <- as.numeric(Speech$InFront)
Both <- as.numeric(Speech$Both)
Around <- as.numeric(Speech$Around)
Tallest <- as.numeric(Speech$Tallest)
Many <- as.numeric(Speech$Many)
Same <- as.numeric(Speech$Same)
Most <- as.numeric(Speech$Most)
Largest <- as.numeric(Speech$Largest)
Before <- as.numeric(Speech$Before)
Farthest <- as.numeric(Speech$Farthest)
Lowest <- as.numeric(Speech$Lowest)
Shortest <- as.numeric(Speech$Shortest)
Last <- as.numeric(Speech$Last)
Bottom <- as.numeric(Speech$Bottom)
Together <- as.numeric(Speech$Together)
Some <- as.numeric(Speech$Some)
Middle <- as.numeric(Speech$Middle)
First <- as.numeric(Speech$First)
Between <- as.numeric(Speech$Between)
Least <- as.numeric(Speech$Least)

Speech$Boehm_Total <- rowSums(cbind(Nearest, Finished, Smallest, Across, Different,
                                       Longest, InFront, Both, Around, Tallest, Many, 
                                       Same, Most, Largest, Before, Farthest, Lowest, 
                                       Shortest, Last, Bottom, Together, Some, Middle,
                                       First, Between, Least), na.rm = TRUE)

Boehm_Max_Score <- 52

Speech$Total_Percent <- (Speech$Boehm_Total / Boehm_Max_Score) *100

# Prepositions 
Speech$Prepositions <- rowSums(cbind(Across, InFront, Around, Before, Between), na.rm = TRUE)

Prepositions_Max_Score <- 10

Speech$Prepositions_Percent <- (Speech$Prepositions / Prepositions_Max_Score) *100

#Adjectives 
Speech$Adjectives <- rowSums(cbind(Nearest, Farthest, Lowest, Last, First,
                                   Smallest, Longest, Both, Tallest, Many,
                                   Most, Largest, Shortest, Least, Same,
                                   Different), na.rm = TRUE)

Adjectives_Max_Score <- 32

Speech$Adjectives_Percent <- (Speech$Adjectives / Adjectives_Max_Score) *100

#Spatial Adjectives
Speech$Spatial_Adjectives <- rowSums(cbind(Nearest, Farthest, Lowest, Last, First),
                                     na.rm = TRUE)

Speech$Spatial_Adjectives_Percent <- (Speech$Spatial_Adjectives / Prepositions_Max_Score) *100

#Quantity Adjectives
Speech$Quantity_Adjectives <- rowSums(cbind(Smallest, Longest, Both, Tallest, Many,
                                   Most, Largest, Shortest, Least), na.rm = TRUE)

Quantity_Adjectives_Max_Score <- 18

Speech$Quantity_Adjectives_Percent <- (Speech$Quantity_Adjectives / Quantity_Adjectives_Max_Score) *100

#Time/Other Adjectives
Speech$TO_Adjectives <- rowSums(cbind(Same, Different), na.rm = TRUE)

TO_Adjectives_Max_Score <- 4

Speech$TO_Adjectives_Percent <- (Speech$TO_Adjectives / TO_Adjectives_Max_Score) *100

#Nouns 
Speech$Nouns <- rowSums(cbind(Bottom, Middle, Some), na.rm = TRUE)

Nouns_Max_Score <- 6

Speech$Nouns_Percent <- (Speech$Nouns / Nouns_Max_Score) *100

#Verbs
Speech$Verbs <- rowSums(cbind(Together, Finished), na.rm = TRUE)

Verbs_Max_Score <- 4

Speech$Verbs_Percent <- (Speech$Verbs / Verbs_Max_Score) *100

write.csv(Speech, "/path/to/Boehm Speech Scores.csv")

