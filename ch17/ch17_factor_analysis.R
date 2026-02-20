# Factor analysis: EFA, scree plot, factor loadings, PCA comparison

library(tidyverse)
library(psych)

set.seed(2024)
n  <- 150
f1 <- rnorm(n); f2 <- rnorm(n)
e  <- replicate(10, rnorm(n,0,.5))

survey <- data.frame(
  Q1=.8*f1+e[,1],  Q2=.75*f1+e[,2], Q3=.7*f1+e[,3],
  Q4=.65*f1+e[,4], Q5=.6*f1+e[,5],
  Q6=.8*f2+e[,6],  Q7=.75*f2+e[,7], Q8=.7*f2+e[,8],
  Q9=.65*f2+e[,9], Q10=.6*f2+e[,10]
)
survey <- as.data.frame(lapply(survey, function(x) round((x-min(x))/(max(x)-min(x))*6+1)))

corr <- cor(survey)
corPlot(corr, numbers=TRUE, main="Correlation Matrix")

pca_all <- principal(survey, nfactors=ncol(survey), rotate="none")
plot(pca_all$values, type="b", xlab="Factor", ylab="Eigenvalue", main="Scree Plot")
abline(h=1, lty=2, col="red")
cat("Factors with eigenvalue > 1:", sum(pca_all$values > 1), "\n")

efa <- fa(survey, nfactors=2, rotate="varimax", fm="ml")
print(efa, cut=0.4, sort=TRUE)
fa.diagram(efa, main="Factor Diagram")

scores <- as.data.frame(efa$scores)
colnames(scores) <- c("EmotionalResonance","RhythmPerception")
cor(scores)

pca <- prcomp(survey, scale.=TRUE)
summary(pca)
biplot(pca, scale=0, cex=.7)
