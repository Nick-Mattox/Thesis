Boehm_Canon <- read.csv("/path/to/Boehm Canon Scores.csv")

# Total and Subscores --------------------------------------------------------
Nearest <- as.numeric(Boehm_Canon$Nearest)
Finished <- as.numeric(Boehm_Canon$Finished)
Smallest <- as.numeric(Boehm_Canon$Smallest)
Across <- as.numeric(Boehm_Canon$Across)
Different <- as.numeric(Boehm_Canon$Different)
Longest <- as.numeric(Boehm_Canon$Longest)
InFront <- as.numeric(Boehm_Canon$InFront)
Both <- as.numeric(Boehm_Canon$Both)
Around <- as.numeric(Boehm_Canon$Around)
Tallest <- as.numeric(Boehm_Canon$Tallest)
Many <- as.numeric(Boehm_Canon$Many)
Same <- as.numeric(Boehm_Canon$Same)
Most <- as.numeric(Boehm_Canon$Most)
Largest <- as.numeric(Boehm_Canon$Largest)
Before <- as.numeric(Boehm_Canon$Before)
Farthest <- as.numeric(Boehm_Canon$Farthest)
Lowest <- as.numeric(Boehm_Canon$Lowest)
Shortest <- as.numeric(Boehm_Canon$Shortest)
Last <- as.numeric(Boehm_Canon$Last)
Bottom <- as.numeric(Boehm_Canon$Bottom)
Together <- as.numeric(Boehm_Canon$Together)
Some <- as.numeric(Boehm_Canon$Some)
Middle <- as.numeric(Boehm_Canon$Middle)
First <- as.numeric(Boehm_Canon$First)
Between <- as.numeric(Boehm_Canon$Between)
Least <- as.numeric(Boehm_Canon$Least)

# Total and Subscores --------------------------------------------------------
Boehm_Canon$Total_Language <- rowSums(cbind(Nearest, Across, InFront, Around, Before, 
                                   Farthest, Lowest, Last, Bottom, Together,
                                   Middle, First, Between, Smallest, Longest, 
                                   Both, Tallest, Many, Most, Largest, Shortest, 
                                   Some, Least, Finished, Different, Same), na.rm = TRUE)

Total_Language_Max_Score <- 52

Boehm_Canon$Total_Language_Percent <- (Boehm_Canon$Total_Language / Total_Language_Max_Score) * 100 

# All Spatial Words
Boehm_Canon$Spatial_Language <- rowSums(cbind(Nearest, Across, InFront, Around,
                                            Farthest, Lowest, Bottom, Together,
                                            Middle, Between, Smallest, Longest, 
                                            Tallest,Largest, Shortest), na.rm = TRUE)

Spatial_Language_Max_Score <- 30

Boehm_Canon$Spatial_Language_Percent <- (Boehm_Canon$Spatial_Language / Spatial_Language_Max_Score) * 100 

# Spatial Dimension Words
Boehm_Canon$Dimensional_Language <- rowSums(cbind(Smallest, Longest, 
                                              Tallest,Largest, Shortest), na.rm = TRUE)

Dimensional_Language_Max_Score <- 10

Boehm_Canon$Dimensional_Language_Percent <- (Boehm_Canon$Dimensional_Language / Dimensional_Language_Max_Score) * 100 

# Location and Direction Words
Boehm_Canon$Location_Language <- rowSums(cbind(Nearest, Across, InFront, Around,
                                              Farthest, Lowest, Bottom, Together,
                                              Middle, Between), na.rm = TRUE)

Location_Language_Max_Score <- 20

Boehm_Canon$Location_Language_Percent <- (Boehm_Canon$Location_Language / Location_Language_Max_Score) * 100 


# Non-Spatial (Pattern, Quantity, and Other)
Boehm_Canon$NonSpatial_Language <- rowSums(cbind(Before, Last, First, Both, Many,
                                                 Most, Some, Least, Finished, Different, Same), na.rm = TRUE)

NonSpatial_Language_Max_Score <- 22

Boehm_Canon$NonSpatial_Language_Percent <- (Boehm_Canon$NonSpatial_Language / NonSpatial_Language_Max_Score) * 100 

# Pattern Language
Boehm_Canon$Pattern_Language <- rowSums(cbind(Before, Last, First), na.rm = TRUE)

Pattern_Language_Max_Score <- 6

Boehm_Canon$Pattern_Language_Percent <- (Boehm_Canon$Pattern_Language / Pattern_Language_Max_Score) * 100 

# Quantity Language
Boehm_Canon$Quantity_Language <- rowSums(cbind(Many, Most, Both, Some, Least), na.rm = TRUE)

Quantity_Max_Score <- 10

Boehm_Canon$Quantity_Language_Percent <- (Boehm_Canon$Quantity_Language / Quantity_Max_Score) * 100                               

# Other 

Boehm_Canon$Other_Language <- rowSums(cbind(Finished, Different, Same), na.rm = TRUE)

Other_Max_Score <- 6

Boehm_Canon$Other_Language_Percent <- (Boehm_Canon$Other_Language / Other_Max_Score) * 100  

Boehm_Canon$Spatial_Dadj_Language <- rowSums(cbind(Nearest, Across, InFront, Around, Before, 
                                                  Farthest, Lowest, Last, Bottom, Together,
                                                  Middle, First, Between, Smallest, 
                                                  Longest, Tallest, Largest, Shortest), na.rm = TRUE)

Spatial_Dadj_Language_Max_Score <- 36

Boehm_Canon$Spatial_Dadj_LanguagePercent <- (Boehm_Canon$Spatial_Dadj_Language / Spatial_Dadj_Language_Max_Score) * 100 

Boehm_Canon$All_Other_Language <- rowSums(cbind(Both, Many, Most, Some, Least,
                                                Finished, Different, Same), na.rm = TRUE)

All_Other_Language_Max_Score <- 52

Boehm_Canon$All_Other_Language_Percent <- (Boehm_Canon$All_Other_Language / All_Other_Language_Max_Score) * 100 


write.csv(Boehm_Canon, "/path/to/Boehm Canon Scores.csv")
