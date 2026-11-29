library(readr)
library(ggplot2)
library(dplyr)
library(tidyr)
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

str(master)
countries <- master %>%
  distinct(geo, country_name) %>%
  arrange(country_name)

print(countries)


# Загальні характеристики датасету
cat("Countries:", n_distinct(master$geo), "\n")
cat("Period:", min(master$year), "-", max(master$year), "\n")
cat("Observations:", nrow(master), "\n")

# Кількість країн у групах
master %>%
  distinct(geo, skupina) %>%
  count(skupina)

# Середні основні KPI
master %>%
  summarise(
    emigration_rate = mean(emig_rate, na.rm = TRUE),
    net_wage = mean(mzda, na.rm = TRUE),
    youth_unemployment = mean(nezam, na.rm = TRUE),
    tax_burden = mean(dan, na.rm = TRUE),
    poverty_risk = mean(poverty_risk_pct, na.rm = TRUE),
    housing_burden = mean(housing_burden_pct, na.rm = TRUE)
  ) %>%
  round(2)


#---------------

pop_young <- get_eurostat(
  "demo_pjan",
  time_format = "num",
  filters = list(
    geo = unique(master$geo),
    age = paste0("Y", 20:34),
    sex = "T"
  )
) %>%
  rename(year = any_of(c("TIME_PERIOD", "time"))) %>%
  group_by(geo, year) %>%
  summarise(
    age_groups = n_distinct(age[!is.na(values)]),
    pop_20_34_jan = if (age_groups == 15) {
      sum(values, na.rm = TRUE)
    } else {
      NA_real_
    },
    .groups = "drop"
  ) %>%
  arrange(geo, year) %>%
  group_by(geo) %>%
  mutate(
    pop_20_34 = (pop_20_34_jan + lead(pop_20_34_jan)) / 2
  ) %>%
  ungroup() %>%
  filter(year %in% 2010:2024) %>%
  select(geo, year, pop_20_34)

master_young <- master %>%
  left_join(pop_young, by = c("geo", "year")) %>%
  mutate(
    emig_rate_young = emigranti / pop_20_34 * 100
  )

master_young %>%
  summarise(
    missing_population = sum(is.na(pop_20_34)),
    missing_rate = sum(is.na(emig_rate_young))
  )

country_emig <- master_young %>%
  group_by(country_name, skupina) %>%
  summarise(
    emig_rate = mean(emig_rate_young, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(emig_rate)

ggplot(
  country_emig,
  aes(
    x = reorder(country_name, emig_rate),
    y = emig_rate,
    fill = skupina
  )
) +
  geom_col() +
  coord_flip() +
  labs(
    title = "Youth emigration rate by country (2010–2024)",
    subtitle = "Average annual emigration rate among population aged 20–34",
    x = "Country",
    y = "Emigration rate (%)",
    fill = "Country group"
  ) +
  theme_minimal()
#---------------




#Графік 1. Рейтинг країн за рівнем молодіжної еміграції
country_emig <- master %>%
  group_by(country_name, skupina) %>%
  summarise(
    emig_rate = mean(emig_rate, na.rm = TRUE),
    .groups = "drop"
  )

ggplot(country_emig,
       aes(x = reorder(country_name, emig_rate),
           y = emig_rate,
           fill = skupina)) +
  geom_col() +
  coord_flip() +
  labs(
    title = "Youth emigration by country (2010–2024)",
    x = "Country",
    y = "Emigrants aged 20–34 per 1,000 inhabitants",
    fill = "Country group"
  ) +
  theme_minimal()

#Графік 2. Кореляційна матриця між чисельними атрибутами
cor_data <- master %>%
  select(
    emig_rate,
    mzda,
    nezam,
    dan,
    hdp,
    poverty_risk_pct,
    housing_burden_pct,
    foreigners_pct,
    educated_abroad_pct
  )

cor_matrix <- cor(
  cor_data,
  use = "pairwise.complete.obs"
)

cor_long <- as.data.frame(as.table(cor_matrix))

ggplot(cor_long,
       aes(Var1, Var2, fill = Freq)) +
  geom_tile(color = "white") +
  geom_text(aes(label = round(Freq, 2)), size = 3) +
  scale_fill_gradient2(
    low = "blue",
    mid = "white",
    high = "red",
    midpoint = 0,
    limits = c(-1, 1)
  ) +
  labs(
    title = "Correlation matrix",
    x = "",
    y = "",
    fill = "Correlation"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1)
  )

# Графік 3. Динаміка еміграції за роками
# тут видно різкий спад у 2020 році (ковід)
year_emig <- master %>%
  group_by(year, skupina) %>%
  summarise(
    mean_emig = mean(emig_rate, na.rm = TRUE),
    .groups = "drop"
  )

ggplot(year_emig,
       aes(x = year, y = mean_emig, color = skupina)) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 2) +
  scale_x_continuous(breaks = seq(2010, 2024, 2)) +
  labs(
    title = "Youth emigration trends (2010–2024)",
    x = "Year",
    y = "Average emigration rate",
    color = "Country group"
  ) +
  theme_minimal() 

# Comparison of distributions of socioeconomic indicators between richer and less developed EU countries (2010–2024)
box_data <- master %>%
  select(
    skupina,
    emig_rate,
    mzda,
    nezam,
    dan,
    poverty_risk_pct,
    housing_burden_pct
  ) %>%
  pivot_longer(
    cols = -skupina,
    names_to = "variable",
    values_to = "value"
  )

ggplot(box_data,
       aes(x = skupina, y = value, fill = skupina)) +
  geom_boxplot(alpha = 0.7, na.rm = TRUE) +
  facet_wrap(~ variable, scales = "free_y") +
  labs(
    title = "Comparison of country groups",
    x = "Country group",
    y = "Value",
    fill = "Country group"
  ) +
  theme_minimal() +
  theme(legend.position = "none")