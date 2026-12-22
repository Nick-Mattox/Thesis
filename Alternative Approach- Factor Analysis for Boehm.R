library(haven)
library(readxl)
library(ggcorrplot)
library(psych)
Boehm <- read_excel("/path/to/Boehm 3 Factor Analysis/Boehm FA.xlsx")
CorMat <- ggcorrplot(cor(Boehm))
Boehm_Matrix <- as.matrix(Boehm)

Boehm_Matrix_Trans <- t(Boehm_Matrix)

eigenvalues <- eigen(Boehm_Matrix_Trans%*% t(Boehm_Matrix_Trans))$values
print(eigenvalues)

Parallel <- fa.parallel(Boehm, fm = "mle", fa="fa", SMC = TRUE)
MAP <- nfactors(Boehm, fm = "mle", rotate="oblimin")

fa_var2ml.results<-fa(Boehm, nfactors=2, rotate="oblimin",
                      SMC=TRUE, fm="ml", warnings=TRUE)

fa_var3ml.results<-fa(Boehm, nfactors=3, rotate="oblimin",
                      SMC=TRUE, fm="ml", warnings=TRUE)