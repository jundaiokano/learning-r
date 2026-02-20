# Scales of measurement & interrater reliability

scales_example <- data.frame(
  type     = c("Nominal", "Ordinal", "Interval", "Ratio"),
  example  = c("Music genre", "Performance rating", "IQ score", "Reaction time (ms)"),
  zero     = c(FALSE, FALSE, FALSE, TRUE),
  ordered  = c(FALSE, TRUE, TRUE, TRUE)
)
print(scales_example)

rater1 <- c(7, 8, 5, 9, 6, 8, 7, 9, 5, 7)
rater2 <- c(7, 8, 6, 9, 6, 8, 7, 8, 5, 7)
cat("Interrater correlation:", round(cor(rater1, rater2), 3), "\n")
