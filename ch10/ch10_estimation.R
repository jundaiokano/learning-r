# Estimation: point estimates, SE, confidence intervals, Cohen's d, bootstrap

library(ggplot2)

set.seed(2024)
samp <- rnorm(25, 70, 12)

mean(samp)
var(samp)
sd(samp)
se <- sd(samp) / sqrt(length(samp))

t_crit <- qt(.975, df=length(samp)-1)
ci <- c(mean(samp) - t_crit*se, mean(samp) + t_crit*se)
cat("95% CI: [", round(ci[1],2), ",", round(ci[2],2), "]\n")

t.test(samp, mu=70, conf.level=.95)

n_sim <- 200
results <- replicate(n_sim, {
  s <- rnorm(25, 70, 12)
  se_i <- sd(s)/sqrt(25)
  t_i  <- qt(.975, df=24)
  c(l=mean(s)-t_i*se_i, u=mean(s)+t_i*se_i)
})
ci_df <- as.data.frame(t(results))
ci_df$sim      <- 1:n_sim
ci_df$contains <- ci_df$l <= 70 & ci_df$u >= 70
cat("Coverage:", round(mean(ci_df$contains)*100,1), "%\n")

cohen_d_1s <- function(x, mu) (mean(x) - mu) / sd(x)
lpp <- c(4.2,3.8,4.5,4.1,3.9,4.7,4.0,4.3,4.6,3.8)
cat("Cohen's d:", round(cohen_d_1s(lpp, 4.0), 3), "\n")
t.test(lpp, mu=4.0)

boot_means <- replicate(5000, mean(sample(samp, replace=TRUE)))
quantile(boot_means, c(.025,.975))
