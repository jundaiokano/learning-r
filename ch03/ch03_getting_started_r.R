# R basics: arithmetic, variables, vectors, indexing

2 + 3
10 / 4
2^8
(1 + 2) * 4

x <- 42
y <- 10
z <- x + y

scores <- c(72, 85, 91, 68, 79, 88, 95, 63, 77, 82)
length(scores)
mean(scores)
sum(scores)
max(scores)
min(scores)
sort(scores)

scores[1]
scores[2:5]
scores[scores > 80]

pitch_hz <- c(261.63, 293.66, 329.63, 349.23, 392.00)
names(pitch_hz) <- c("C4", "D4", "E4", "F4", "G4")
pitch_up <- pitch_hz * 2^(1/12)
round(pitch_up, 2)

x_str <- "hello"
nchar(x_str)
toupper(x_str)

3 > 2
TRUE & FALSE
TRUE | FALSE
scores[scores >= 80]
sum(scores >= 80)
