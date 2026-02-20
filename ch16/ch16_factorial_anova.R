# Factorial ANOVA: main effects, interaction, simple effects, repeated measures

library(tidyverse)
library(ez)

set.seed(2024)
n <- 20
df <- expand.grid(emotion=c("happy","sad"), info=c("told","blind"), rep=1:n) %>%
  mutate(lpp = case_when(
    emotion=="happy" & info=="told"  ~ rnorm(n(),3.5,.6),
    emotion=="happy" & info=="blind" ~ rnorm(n(),3.0,.7),
    emotion=="sad"   & info=="told"  ~ rnorm(n(),4.5,.6),
    emotion=="sad"   & info=="blind" ~ rnorm(n(),3.6,.7)
  )) %>% select(-rep)

df$emotion <- factor(df$emotion); df$info <- factor(df$info)

model <- aov(lpp ~ emotion * info, data=df)
summary(model)

aov_tab <- summary(model)[[1]]
ss_err  <- aov_tab["Residuals","Sum Sq"]
partial_eta <- function(effect) {
  ss <- aov_tab[effect,"Sum Sq"]
  ss / (ss + ss_err)
}
cat("partial η² emotion:", round(partial_eta("emotion"),3), "\n")
cat("partial η² info:",    round(partial_eta("info"),3), "\n")
cat("partial η² interact:",round(partial_eta("emotion:info"),3), "\n")

df %>%
  group_by(emotion, info) %>%
  summarise(mean=mean(lpp), se=sd(lpp)/sqrt(n()), .groups="drop") %>%
  ggplot(aes(x=emotion, y=mean, color=info, group=info)) +
  geom_line(linewidth=1.2) +
  geom_point(size=4) +
  geom_errorbar(aes(ymin=mean-se, ymax=mean+se), width=.1) +
  theme_minimal()

t.test(lpp ~ emotion, data=filter(df, info=="told"))
t.test(lpp ~ emotion, data=filter(df, info=="blind"))

rm_df <- data.frame(
  subject = rep(factor(1:20), 4),
  emotion = rep(c("happy","sad"), each=40),
  info    = rep(rep(c("told","blind"), each=20), 2),
  lpp     = c(rnorm(20,3.5,.5), rnorm(20,3.0,.5),
              rnorm(20,4.5,.5), rnorm(20,3.6,.5))
)
rm_df$emotion <- factor(rm_df$emotion); rm_df$info <- factor(rm_df$info)

ezANOVA(data=rm_df, dv=lpp, wid=subject, within=.(emotion,info), type=3, detailed=TRUE)
