# Simpson's Paradox

library(ggplot2)

dept_data <- data.frame(
  dept     = c("A", "A", "B", "B"),
  gender   = c("Male", "Female", "Male", "Female"),
  applied  = c(10, 90, 90, 10),
  admitted = c(9, 81, 51, 9)
)
dept_data$rate <- dept_data$admitted / dept_data$applied

ggplot(dept_data, aes(x = dept, y = rate, fill = gender)) +
  geom_bar(stat = "identity", position = "dodge") +
  scale_y_continuous(labels = scales::percent) +
  labs(title = "Simpson's Paradox", x = "Dept", y = "Admission Rate") +
  theme_minimal()
