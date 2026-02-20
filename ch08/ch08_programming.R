# Programming: if/else, loops, functions, error handling

score <- 75
grade <- if (score >= 90) "A" else if (score >= 80) "B" else if (score >= 70) "C" else "F"
cat(grade, "\n")

ifelse(c(92,68,85,71,90), c(92,68,85,71,90) >= 80, "Pass", "Fail")

for (n in 1:8) cat(sprintf("Harmonic %d: %.2f Hz\n", n, 261.63 * n))

x <- 2; iter <- 0
while (abs(x^2 - 2) > 1e-6) { x <- (x + 2/x) / 2; iter <- iter + 1 }
cat("sqrt(2):", x, "in", iter, "iterations\n")

describe_vec <- function(x, na.rm=TRUE) {
  if (na.rm) x <- x[!is.na(x)]
  list(n=length(x), mean=mean(x), sd=sd(x), median=median(x))
}
describe_vec(c(72,85,NA,91,68,79))

bpm_to_sec  <- function(bpm) 60 / bpm
freq_to_midi <- function(f, a4=440) 69 + 12 * log2(f / a4)
midi_to_freq <- function(m, a4=440) a4 * 2^((m - 69) / 12)

bpm_to_sec(120)
freq_to_midi(440)
round(midi_to_freq(60), 2)

safe_log <- function(x) {
  tryCatch(
    { if (x <= 0) stop("non-positive"); log(x) },
    error = function(e) { message(e$message); NA }
  )
}
sapply(c(10, -1, 0, 100), safe_log)
