# One-way ANOVA: F-test, eta-squared, Tukey HSD, Kruskal-Wallis

library(tidyverse)
library(car)
library(FSA)

set.seed(2024)
n <- 20
df <- data.frame(
  condition = rep(c("told","blind","control"), each=n),
  lpp       = c(rnorm(n,4.3,.7), rnorm(n,3.8,.8), rnorm(n,3.2,.9))
)
df$condition <- factor(df$condition, levels=c("control","blind","told"))

model <- aov(lpp ~ condition, data=df)
summary(model)

aov_tab    <- summary(model)[[1]]
eta_sq     <- aov_tab["condition","Sum Sq"] / sum(aov_tab[,"Sum Sq"])
cat("eta²:", round(eta_sq, 3), "\n")

TukeyHSD(model)
pairwise.t.test(df$lpp, df$condition, p.adjust.method="bonferroni")

shapiro.test(residuals(model))
leveneTest(lpp ~ condition, data=df)

ggplot(df, aes(x=condition, y=lpp, fill=condition)) +
  geom_violin(alpha=.3) +
  geom_jitter(width=.1, alpha=.5) +
  stat_summary(fun=mean, geom="point", size=4, color="black") +
  stat_summary(fun.data=mean_se, geom="errorbar", width=.2) +
  theme_minimal() + theme(legend.position="none")

kruskal.test(lpp ~ condition, data=df)
dunnTest(lpp ~ condition, data=df, method="bonferroni")
