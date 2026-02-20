# Data frames, factors, tidyverse operations

library(dplyr)

df <- data.frame(
  participant = 1:8,
  condition   = c("happy","happy","sad","sad","happy","sad","happy","sad"),
  tempo_bpm   = c(120,115,80,75,125,78,118,82),
  lpp         = c(3.2,2.8,4.1,4.5,3.0,4.3,2.9,4.2),
  rating      = c(7,6,4,3,8,3,7,4)
)

str(df)
summary(df)

df$condition <- factor(df$condition, levels = c("happy","sad"))
levels(df$condition)
table(df$condition)

df %>%
  filter(condition == "happy") %>%
  select(participant, lpp, rating)

df %>%
  mutate(z_lpp = scale(lpp)[,1]) %>%
  group_by(condition) %>%
  summarise(n = n(), mean_lpp = mean(lpp), sd_lpp = sd(lpp))

study <- list(title = "Performer intention study", n = 30,
              conditions = c("told","blind"))
study$title
study[["n"]]
