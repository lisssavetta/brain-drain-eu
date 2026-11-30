
# 03_eda.R — дослідницький аналіз
library(readr)
library(dplyr)
library(tidyr)
library(ggplot2)

d <- read_csv("data/master.csv", show_col_types = FALSE)
d$skupina <- factor(d$skupina,
                    levels = c("chudobnejšie", "bohatšie"))

theme_set(theme_minimal())

ciele <- c("emig_rate_per1k", "emig_real_rate_per1k",
           "educated_abroad_per_1k")
pred <- c("mzda", "nezam", "dan", "hdp",
          "crime_perception_pct", "poverty_risk_pct",
          "housing_burden_pct")
vars <- c(ciele, pred)

# A. ZÁKLADNÉ ŠTATISTIKY

dim(d)
n_distinct(d$geo)
range(d$year)
sum(is.na(d))
sum(duplicated(d[c("geo", "year")]))
sapply(d, class)

summary(d[vars])

# Mediány podľa skupiny krajín
d %>%
  group_by(skupina) %>%
  summarise(across(all_of(vars), ~median(.x, na.rm = TRUE)))

# Korelácie medzi ukazovateľmi
cor(d[vars], method = "spearman", use = "complete.obs")

# Oficiálna a reálna emigrácia
cor(d$emig_rate_per1k, d$emig_real_rate_per1k,
    method = "spearman", use = "complete.obs")

# Najvyššia reálna emigrácia
d %>%
  arrange(desc(emig_real_rate_per1k)) %>%
  select(geo, year, emig_real_rate_per1k) %>%
  head(10)


# B. GRAFY

# 1. Emigrácia podľa skupiny krajín
ggplot(d, aes(skupina, emig_real_rate_per1k, fill = skupina)) +
  geom_boxplot() +
  labs(title = "Reálna emigrácia podľa skupiny krajín",
       x = "Skupina krajín", y = "Emigranti na 1 000 obyvateľov")

#не дуже, можна замінити
# 2. Vývoj emigrácie v čase
ggplot(d, aes(year, emig_real_rate_per1k,
              group = geo, color = skupina)) +
  geom_line(alpha = 0.6) +
  facet_wrap(~skupina) +
  labs(title = "Vývoj emigrácie v rokoch 2010–2024",
       x = "Rok", y = "Emigranti na 1 000 obyvateľov")
#може бути
# 3. Vzťah mzdy a emigrácie
ggplot(d, aes(mzda, emig_real_rate_per1k, color = skupina)) +
  geom_point(alpha = 0.6) +
  geom_smooth(method = "lm", se = FALSE) +
  labs(title = "Vzťah medzi mzdou a emigráciou",
       x = "Čistá mzda (PPS)",
       y = "Emigranti na 1 000 obyvateľov")

#треба буде доробити
# 4. Rozdelenie ukazovateľov emigrácie
d %>%
  select(all_of(ciele)) %>%
  pivot_longer(everything()) %>%
  ggplot(aes(value)) +
  geom_histogram(bins = 25, fill = "steelblue") +
  facet_wrap(~name, scales = "free") +
  labs(title = "Rozdelenie ukazovateľov",
       x = "Hodnota", y = "Počet pozorovaní")

# 5. Korelácie prediktorov s emigráciou
d %>%
  group_by(skupina) %>%
  summarise(across(all_of(pred),
                   ~cor(.x, emig_real_rate_per1k,
                        method = "spearman", use = "complete.obs"))) %>%
  pivot_longer(-skupina) %>%
  ggplot(aes(name, value, fill = skupina)) +
  geom_col(position = "dodge") +
  coord_flip() +
  labs(title = "Korelácia faktorov s reálnou emigráciou",
       x = "Ukazovateľ", y = "Spearmanova korelácia")
