# Data visualization with ggplot2

library(tidyverse)

set.seed(42)
n <- 80
df <- data.frame(
  emotion = rep(c("happy","sad"), each=n/2),
  lpp     = c(rnorm(n/2, 3.2, 0.8), rnorm(n/2, 4.1, 0.9)),
  tempo   = c(rnorm(n/2, 120, 8), rnorm(n/2, 75, 6)),
  rating  = c(sample(6:10, n/2, TRUE), sample(3:7, n/2, TRUE))
)

# histogram
ggplot(df, aes(x=lpp, fill=emotion)) +
  geom_histogram(bins=15, alpha=.6, position="identity") +
  theme_minimal()

# density
ggplot(df, aes(x=lpp, fill=emotion, color=emotion)) +
  geom_density(alpha=.3) +
  theme_minimal()

# boxplot + jitter
ggplot(df, aes(x=emotion, y=lpp, fill=emotion)) +
  geom_boxplot(alpha=.7) +
  geom_jitter(width=.1, alpha=.4) +
  theme_minimal()

# scatter + regression line
ggplot(df, aes(x=tempo, y=lpp, color=emotion)) +
  geom_point(alpha=.6) +
  geom_smooth(method="lm", se=TRUE) +
  theme_minimal()

# bar + error bar
df %>%
  group_by(emotion) %>%
  summarise(mean=mean(lpp), se=sd(lpp)/sqrt(n())) %>%
  ggplot(aes(x=emotion, y=mean, fill=emotion)) +
  geom_col(alpha=.8) +
  geom_errorbar(aes(ymin=mean-se, ymax=mean+se), width=.2) +
  theme_minimal()

# facet
ggplot(df, aes(x=lpp)) +
  geom_histogram(bins=12, fill="#4E79A7") +
  facet_wrap(~emotion) +
  theme_minimal()
