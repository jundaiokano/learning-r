# Categorical data analysis: chi-square goodness-of-fit, independence, Fisher's exact

library(ggplot2)
library(tidyverse)

responses <- c(happy=45, sad=30, angry=15, calm=10)
chisq.test(responses, p=rep(.25,4))

obs_exp <- data.frame(
  emotion  = rep(names(responses), 2),
  type     = rep(c("observed","expected"), each=4),
  count    = c(as.numeric(responses), rep(sum(responses)*.25, 4))
)
ggplot(obs_exp, aes(x=emotion, y=count, fill=type)) +
  geom_col(position="dodge", alpha=.8) +
  theme_minimal()

tab <- matrix(c(35,15,20,30), nrow=2,
              dimnames=list(c("trained","untrained"), c("correct","incorrect")))
result <- chisq.test(tab)
print(result)
print(round(result$expected, 1))

cramers_v <- function(chi2, n, k) sqrt(chi2 / (n*(k-1)))
v <- cramers_v(result$statistic, sum(tab), min(dim(tab)))
cat("Cramer's V:", round(v, 3), "\n")

tab3 <- matrix(c(20,10,5,15,20,10,25,15,20), nrow=3, byrow=TRUE,
               dimnames=list(c("none","beginner","expert"), c("High","Medium","Low")))
chisq.test(tab3)

small_tab <- matrix(c(8,2,3,7), nrow=2)
fisher.test(small_tab)
