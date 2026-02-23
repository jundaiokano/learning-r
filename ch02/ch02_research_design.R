# Scales of measurement & interrater reliability

scales_example <- data.frame(
  type     = c("Nominal", "Ordinal", "Interval", "Ratio"),
  example  = c("Music genre", "Performance rating", "IQ score", "Reaction time (ms)"),
  zero     = c(FALSE, FALSE, FALSE, TRUE),
  ordered  = c(FALSE, TRUE, TRUE, TRUE)
)
print(scales_example)

      type            example  zero ordered
1  Nominal        Music genre FALSE   FALSE
2  Ordinal Performance rating FALSE    TRUE
3 Interval           IQ score FALSE    TRUE
4    Ratio Reaction time (ms)  TRUE    TRUE
> 

rater1 <- c(7, 8, 5, 9, 6, 8, 7, 9, 5, 7)
rater2 <- c(7, 8, 6, 9, 6, 8, 7, 8, 5, 7)
cat("Interrater correlation:", round(cor(rater1, rater2), 3), "\n")

Interrater correlation: 0.954 
> 

