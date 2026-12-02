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

farby <- c("chudobnejšie" = "#d95f02", "bohatšie" = "#1b9e77")


# ============================================================
# A. ZÁKLADNÉ ŠTATISTIKY — VŠETKY DÁTA (2010–2024)
# ============================================================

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


# ============================================================
# B. SKOK V ROKU 2014 (ešte všetky roky)
# ============================================================

# G5. Vývoj v čase: skok v roku 2014
#рзділення в часі і чому ми беремо дані для моделей з 2014 року(там скачок який спричинений зміною способу обліку)
ggplot(d, aes(year, emig_real_rate_per1k, color = skupina)) +
  geom_line(aes(group = geo), alpha = 0.25, show.legend = FALSE) +
  stat_summary(fun = median, geom = "line", linewidth = 1.3, show.legend = FALSE) +
  geom_vline(xintercept = 2013.5, linetype = "dashed") +
  scale_color_manual(values = farby) + facet_wrap(~ skupina) +
  labs(title = "Reálna emigrácia skokovo rastie medzi rokmi 2013 a 2014", x = "Rok", y = "Na 1 000 obyv.")


# ============================================================
# C. ROZHODNUTIE: ďalej len 2014–2024 (zmena spôsobu evidencie)
# ============================================================

d_all <- d
d <- d %>% filter(year >= 2014)


# ============================================================
# D. ZÁKLADNÉ ŠTATISTIKY — PREPOČET NA DÁTACH 2014–2024
# ============================================================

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

cor(d$nezam, d$nezam_edu,
    method = "spearman", use = "complete.obs")

# Najvyššia reálna emigrácia
d %>%
  arrange(desc(emig_real_rate_per1k)) %>%
  select(geo, year, emig_real_rate_per1k) %>%
  head(10)


# ============================================================
# E. GRAFY (2014–2024)
# ============================================================

#-------------------
#просто розділення значень
#-------------------
# 1. Emigrácia podľa skupiny krajín
ggplot(d, aes(skupina, emig_real_rate_per1k, fill = skupina)) +
  geom_boxplot() +
  labs(title = "Reálna emigrácia podľa skupiny krajín",
       x = "Skupina krajín", y = "Emigranti na 1 000 obyvateľov")


# показує залежності 
#1.паверті ріск норм лише а багатих поганий через аутлаєри(нижче видно)
#2. незам там все норм,
#3. мзда норм
#4. хаусінг через скандинавів (DE,DK)
#5. hdp все норм 
#6. дань в багатих через стабільні країни(AT, DE, BE, DK)
#в цьому блоці цей графік і 1 нижче в першому показує недуже впевненні значення
#але графік нижчк показує що це через аутлаєри(скандинави зазвичай)
# 5. Korelácie prediktorov s emigráciou
# 6. Crime через ісландію(без неї все норм(нижче видно)) в багатих в бідних немає такого тренду 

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

# для того щоб побачити аутлаєри з кор графіку
# Один графік залежностей усіх факторів від реальної еміграції по всіх країнах
d %>%
  group_by(geo, skupina) %>%
  summarise(across(c(all_of(pred), emig_real_rate_per1k), ~mean(.x, na.rm = TRUE)), .groups = "drop") %>%
  pivot_longer(cols = all_of(pred), names_to = "faktor", values_to = "hodnota") %>%
  ggplot(aes(x = hodnota, y = emig_real_rate_per1k, color = skupina)) +
  geom_point(size = 2.5, alpha = 0.85) +
  geom_text(aes(label = geo), vjust = -0.6, size = 2.5, show.legend = FALSE) +
  geom_smooth(method = "lm", se = FALSE, linewidth = 0.9) +
  facet_wrap(~faktor, scales = "free_x", ncol = 3) +
  labs(title = "Závislosť reálnej emigrácie od ekonomických a sociálnych faktorov v EÚ",
       subtitle = "Priemerné hodnoty za jednotlivé krajiny (2014–2024)",
       x = "Hodnota ukazovateľa",
       y = "Reálna emigrácia (na 1 000 obyvateľov)",
       color = "Skupina krajín") +
  theme_minimal() +
  theme(legend.position = "bottom")

# Oficiálna vs. reálna emigrácia (logaritmická os), 2014–2024
ggplot(d, aes(emig_rate_per1k, emig_real_rate_per1k, color = skupina)) +
  geom_point(alpha = 0.7) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed") +
  scale_x_log10() + scale_y_log10() +
  labs(title = "Oficiálna a reálna miera emigrácie mladých (20–34 rokov) v EÚ",
       subtitle = "Krajina × rok, 2014–2024; prerušovaná čiara = rovnaké hodnoty (y = x)",
       x = "Oficiálni emigranti na 1 000 obyvateľov (log)",
       y = "Reálni emigranti na 1 000 obyvateľov (log)",
       color = "Skupina krajín")

#в результаті є 5 графіків позязвні між собою і пояснюють один одного, дані з 2014 року(бо в 2014 розі був скачок)
# є дата є прості виписи статистичні і є графіки з висновками(перевесити в коді треба) 
# можеш додаи 1-2 графіки з цвіків і з подмєнок для завдання

# !!перевірити що краще взяти для моделей  nezam чи nezam_edu? мають кореляцію 0.86, але nezam_edu більше підходить по темі

#1. Теплова карта кореляцій (усі 10 показників ciel + pred) 
cor(d[vars], method = "spearman", use = "complete.obs") %>%
  as.table() %>% as.data.frame() %>%
  ggplot(aes(Var1, Var2, fill = Freq)) +
  geom_tile() +
  geom_text(aes(label = round(Freq, 2)), size = 3) +
  scale_fill_gradient2(low = "#b2182b", mid = "white", high = "#2166ac",
                       limits = c(-1, 1)) +
  labs(title = "Spearmanova korelácia medzi ukazovateľmi",
       subtitle = "Riadky krajina × rok, 2014–2024",
       x = NULL, y = NULL, fill = "ρ") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))


# Рейтинг країн за реальною еміграцією
d %>%
  group_by(geo, skupina) %>%
  summarise(emig = mean(emig_real_rate_per1k, na.rm = TRUE), .groups = "drop") %>%
  ggplot(aes(reorder(geo, emig), emig, fill = skupina)) +
  geom_col() +
  coord_flip() +
  scale_fill_manual(values = farby) +
  labs(title = "Priemerná reálna emigrácia mladých (20–34 rokov) podľa krajín",
       subtitle = "Priemer za roky 2014–2024",
       x = NULL, y = "Emigranti na 1 000 obyvateľov", fill = "Skupina krajín")

