# Comparing two means: independent t-test, paired t-test, Wilcoxon, Cohen's d

library(ggplot2)
library(car)

told  <- c(4.2,3.8,4.5,4.1,3.9,4.7,4.3,4.6,4.0,4.4,4.8,3.7,4.2,4.5,4.1)
blind <- c(3.5,3.2,3.8,3.6,3.4,3.9,3.3,3.7,3.5,3.6,3.4,3.8,3.2,3.5,3.7)

t.test(told, blind, var.equal=FALSE)

df_plot <- data.frame(
  lpp       = c(told, blind),
  condition = rep(c("Told","Blind"), c(length(told), length(blind)))
)

ggplot(df_plot, aes(x=condition, y=lpp, fill=condition)) +
  geom_violin(alpha=.4) +
  geom_boxplot(width=.2, alpha=.8) +
  geom_jitter(width=.05, alpha=.5) +
  theme_minimal() + theme(legend.position="none")

leveneTest(lpp ~ condition, data=df_plot)

cohens_d <- function(x, y) {
  sp <- sqrt((var(x)*(length(x)-1) + var(y)*(length(y)-1)) / (length(x)+length(y)-2))
  (mean(x) - mean(y)) / sp
}
cat("Cohen's d:", round(cohens_d(told, blind), 3), "\n")

set.seed(42)
pre  <- round(rnorm(20, 60, 10))
post <- pre + round(rnorm(20, 8, 5))
t.test(post, pre, paired=TRUE)

shapiro.test(told)
wilcox.test(told, blind)
wilcox.test(post, pre, paired=TRUE)
