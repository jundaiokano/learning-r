# Hypothesis testing: t-test, p-value, power analysis, multiple comparisons

library(ggplot2)
library(pwr)

lpp <- c(3.8,4.2,3.5,4.1,3.9,4.4,3.7,4.0,4.3,3.6)
result <- t.test(lpp, mu=4.0)
print(result)
cat("t:", round(result$statistic,3), "/ p:", round(result$p.value,4), "\n")

df_t  <- length(lpp) - 1
t_val <- as.numeric(result$statistic)
x_seq <- seq(-4,4,.01)
p_df  <- data.frame(x=x_seq, y=dt(x_seq, df_t))

ggplot(p_df, aes(x,y)) +
  geom_line() +
  geom_area(data=subset(p_df, x >= abs(t_val)), fill="red", alpha=.5) +
  geom_area(data=subset(p_df, x <= -abs(t_val)), fill="red", alpha=.5) +
  theme_minimal()

pwr.t.test(d=0.5, sig.level=.05, power=.80, type="two.sample")

n_seq <- 10:100
power_seq <- sapply(n_seq, function(n)
  pwr.t.test(n=n, d=0.5, sig.level=.05, type="two.sample")$power)

ggplot(data.frame(n=n_seq, pw=power_seq), aes(n, pw)) +
  geom_line(color="#4E79A7", linewidth=1.2) +
  geom_hline(yintercept=.8, linetype="dashed", color="red") +
  scale_y_continuous(labels=scales::percent) +
  theme_minimal()

k <- 1:20
fwer <- 1 - (1-.05)^k
ggplot(data.frame(k,fwer), aes(k,fwer)) +
  geom_line(color="red", linewidth=1.2) +
  geom_hline(yintercept=.05, linetype="dashed") +
  scale_y_continuous(labels=scales::percent) +
  theme_minimal()

cat("Bonferroni alpha:", .05/5, "\n")
