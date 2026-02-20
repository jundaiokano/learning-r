# Descriptive statistics: central tendency, spread, z-scores, outliers

library(tidyverse)
library(psych)

set.seed(123)
n <- 50
x <- c(rnorm(n/2, 65, 12), rnorm(n/2, 55, 15))
condition <- rep(c("told","blind"), each = n/2)

mean(x)
median(x)
var(x)
sd(x)
IQR(x)
range(x)
quantile(x)

get_mode <- function(v) { u <- unique(v); u[which.max(tabulate(match(v, u)))] }

z <- scale(x)[,1]
round(mean(z), 10)
round(sd(z), 10)

describe(x)

data.frame(x, condition) %>%
  group_by(condition) %>%
  summarise(n=n(), mean=mean(x), sd=sd(x), median=median(x), iqr=IQR(x))

Q1 <- quantile(x, .25); Q3 <- quantile(x, .75)
outliers <- x[x < Q1 - 1.5*IQR(x) | x > Q3 + 1.5*IQR(x)]
cat("Outliers:", round(outliers, 2), "\n")

ggplot(data.frame(x, condition), aes(x=condition, y=x, fill=condition)) +
  geom_boxplot(alpha=.7) +
  geom_jitter(width=.1, alpha=.4) +
  theme_minimal() + theme(legend.position="none")
