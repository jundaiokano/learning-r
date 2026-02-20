# Linear regression: simple, multiple, diagnostics, model comparison, prediction

library(tidyverse)
library(lm.beta)

set.seed(42)
n <- 60
training <- runif(n, 0, 15)
lpp      <- 2.5 + 0.12*training + rnorm(n, 0, .6)
age      <- round(runif(n, 18, 35))
exposure <- runif(n, 0, 10)
df       <- data.frame(lpp, training, age, exposure)

m1 <- lm(lpp ~ training, data=df)
summary(m1)
confint(m1)

ggplot(df, aes(x=training, y=lpp)) +
  geom_point(alpha=.6) +
  geom_smooth(method="lm", se=TRUE, color="red") +
  labs(subtitle=paste("R² =", round(summary(m1)$r.squared,3))) +
  theme_minimal()

m2 <- lm(lpp ~ training + age + exposure, data=df)
summary(m2)
lm.beta(m2)

par(mfrow=c(2,2)); plot(m2); par(mfrow=c(1,1))

resid_df <- data.frame(fitted=fitted(m2), res=residuals(m2))
ggplot(resid_df, aes(fitted, res)) +
  geom_point(alpha=.6) +
  geom_hline(yintercept=0, linetype="dashed", color="red") +
  geom_smooth(method="loess", se=FALSE, color="gray50") +
  theme_minimal()

m0 <- lm(lpp ~ 1, data=df)
AIC(m0, m1, m2)
anova(m1, m2)

new_data <- data.frame(training=c(0,5,10,15), age=25, exposure=5)
predict(m2, newdata=new_data, interval="confidence")
