# Bayesian statistics: prior/posterior, Bayes factor, credible interval

library(ggplot2)
library(BayesFactor)

n_heads <- 14; n_flips <- 20
a_prior <- 2; b_prior <- 2
a_post  <- a_prior + n_heads
b_post  <- b_prior + (n_flips - n_heads)

theta <- seq(0, 1, .01)
df_bayes <- data.frame(
  theta   = rep(theta, 2),
  density = c(dbeta(theta, a_prior, b_prior), dbeta(theta, a_post, b_post)),
  dist    = rep(c("Prior Beta(2,2)","Posterior"), each=length(theta))
)
ggplot(df_bayes, aes(x=theta, y=density, color=dist)) +
  geom_line(linewidth=1.2) +
  geom_vline(xintercept=.5, linetype="dashed", color="gray50") +
  theme_minimal()

cat("Posterior mean:", round(a_post/(a_post+b_post), 3), "\n")
cat("95% Credible Interval: [",
    round(qbeta(.025, a_post, b_post),3), ",",
    round(qbeta(.975, a_post, b_post),3), "]\n")

lpp <- c(4.2,3.8,4.5,4.1,3.9,4.7,4.3,4.6,4.0,4.4)
bf1 <- ttestBF(x=lpp, mu=4.0)
print(bf1)

told  <- c(4.2,3.8,4.5,4.1,3.9,4.7,4.3,4.6,4.0,4.4)
blind <- c(3.5,3.2,3.8,3.6,3.4,3.9,3.3,3.7,3.5,3.6)
bf2 <- ttestBF(x=told, y=blind)
print(bf2)

samples <- posterior(bf2, iterations=10000)
delta   <- as.data.frame(samples)$delta
ggplot(data.frame(delta), aes(x=delta)) +
  geom_histogram(bins=50, fill="#4E79A7", alpha=.8) +
  geom_vline(xintercept=0, color="red", linetype="dashed") +
  geom_vline(xintercept=quantile(delta, c(.025,.975)), linetype="dotted", color="gray50") +
  theme_minimal()

cat("Posterior delta mean:", round(mean(delta),3), "\n")
cat("95% CI: [", round(quantile(delta,.025),3), ",", round(quantile(delta,.975),3),"]\n")

set.seed(42)
reg_df <- data.frame(training=runif(50,0,15), lpp=2.5+.12*runif(50,0,15)+rnorm(50,0,.6))
bf_reg <- lmBF(lpp ~ training, data=reg_df)
print(bf_reg)
samp_reg <- as.data.frame(posterior(bf_reg, iterations=5000))
cat("β(training) posterior mean:", round(mean(samp_reg$training),4), "\n")
