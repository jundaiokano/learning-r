# Pragmatic matters: NA handling, reshape, file I/O, apply

library(tidyverse)

df <- data.frame(
  id    = 1:10,
  score = c(72, NA, 85, 91, NA, 79, 88, 95, 63, 77),
  group = c("A","A","B","B","A","B","A","B","A","B")
)

sum(is.na(df$score))
mean(df$score, na.rm=TRUE)
na.omit(df)

df$score[is.na(df$score)] <- mean(df$score, na.rm=TRUE)

as.numeric("3.14")
factor(c("control","treatment","control"))

wide <- data.frame(id=1:5, pre=c(50,60,55,70,45), post=c(65,72,68,75,60))
long <- wide %>% pivot_longer(c(pre,post), names_to="time", values_to="score")
print(long)
long %>% pivot_wider(names_from=time, values_from=score)

scores_list <- list(A=c(72,85,91), B=c(88,95,63), C=c(70,65,90))
sapply(scores_list, mean)
sapply(scores_list, function(x) c(mean=mean(x), sd=sd(x)))

tmp <- tempfile(fileext=".csv")
write.csv(df, tmp, row.names=FALSE)
read.csv(tmp) |> head()
