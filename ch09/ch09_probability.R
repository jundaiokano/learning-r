# Probability: distributions, normal, sampling distribution, CLT

library(ggplot2)

set.seed(42)
flips <- sample(c("H","T"), 1000, replace=TRUE)
cat("P(heads):", mean(flips == "H"), "\n")

p_emotional <- 0.3; sens <- 0.9; fpr <- 0.1
p_detected  <- p_emotional * sens + (1 - p_emotional) * fpr
ppv         <- (sens * p_emotional) / p_detected
cat("PPV:", round(ppv, 3), "\n")

k <- 0:10
binom_df <- data.frame(k=k, p=dbinom(k, 10, 0.5))
ggplot(binom_df, aes(x=k, y=p)) + geom_col(fill="#4E79A7") + theme_minimal()

x <- seq(-4, 4, .01)
ggplot(data.frame(x=x, y=dnorm(x)), aes(x, y)) +
  geom_line(linewidth=1) + theme_minimal()

pnorm(1.96)
pnorm(1.96) - pnorm(-1.96)
pnorm(1) - pnorm(-1)
pnorm(2) - pnorm(-2)
pnorm(3) - pnorm(-3)
qnorm(c(.025,.975))

set.seed(123)
sample_means <- replicate(10000, mean(rnorm(30, 100, 15)))
cat("Mean of means:", round(mean(sample_means), 2), "\n")
cat("SD of means (SE):", round(sd(sample_means), 2), "\n")

ggplot(data.frame(m=sample_means), aes(x=m)) +
  geom_histogram(aes(y=..density..), bins=50, fill="#4E79A7", alpha=.8) +
  stat_function(fun=dnorm, args=list(mean=100, sd=15/sqrt(30)),
                color="red", linewidth=1.2) +
  theme_minimal()
