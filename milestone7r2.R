library(readr)
fars <- read_csv("fars_clean.csv", show_col_types = FALSE)

persons <- as.numeric(fars$persons)

persons <- persons[!is.na(persons)]
fatals <- as.numeric(fars$fatals)
fatals <- fatals[!is.na(fatals)]

#mean and 95% CI using t distribution .
get_ci <- function(x) {
  n <- length(x)
  m <- mean(x)
  
  s <- sd(x)
  se <- s / sqrt(n)
  margin <- qt(0.975, df = n - 1) * se
  c(mean = m, lower_95 = m - margin, upper_95 = m + margin, n = n)
}

ci_persons <- get_ci(persons)
ci_fatals <- get_ci(fatals)

ci_table <- data.frame(
  variable = c("persons", "fatals"),
  mean = c(ci_persons["mean"], ci_fatals["mean"]),
  lower_95 = c(ci_persons["lower_95"], ci_fatals["lower_95"]),
  upper_95 = c(ci_persons["upper_95"], ci_fatals["upper_95"]),
  n = c(ci_persons["n"], ci_fatals["n"]),
  row.names = NULL
)

print(ci_table)



