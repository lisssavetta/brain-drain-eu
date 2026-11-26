library(readr)
master <- read_csv("data/master.csv")
View(master)

head(master, 10)

# Вибираємо тільки числові змінні
numeric_data <- master[sapply(master, is.numeric)]

# Описова статистика
describe_stats <- data.frame(
  N = sapply(numeric_data, function(x) sum(!is.na(x))),
  Mean = sapply(numeric_data, function(x) mean(x, na.rm = TRUE)),
  SD = sapply(numeric_data, function(x) sd(x, na.rm = TRUE)),
  Min = sapply(numeric_data, function(x) min(x, na.rm = TRUE)),
  Q1 = sapply(numeric_data, function(x) quantile(x, 0.25, na.rm = TRUE)),
  Median = sapply(numeric_data, function(x) median(x, na.rm = TRUE)),
  Q3 = sapply(numeric_data, function(x) quantile(x, 0.75, na.rm = TRUE)),
  Max = sapply(numeric_data, function(x) max(x, na.rm = TRUE))
)

# Округлення до 2 знаків
describe_stats <- round(describe_stats, 2)

# Виведення результату
print(describe_stats)

variables <- c(
  "emig_rate",
  "educated_abroad_pct",
  "educated_abroad_per_1k",
  "nezam",
  "mzda",
  "poverty_risk_pct",
  "housing_burden_pct"
)

group_stats <- aggregate(
  master[variables],
  by = list(Group = master$skupina),
  FUN = function(x) mean(x, na.rm = TRUE)
)

group_stats[-1] <- lapply(group_stats[-1], round, digits = 2)

print(group_stats)