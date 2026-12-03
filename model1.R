# 04_modely.R — modely na všetkých krajinách spolu
#install.packages("tidymodels")
library(readr)
library(dplyr)
library(tidyr)
library(tidymodels)

set.seed(123)

# 1. Dáta (len 2014–2024) a výber premenných
pred <- c("mzda", "nezam", "dan",
          "crime_perception_pct", "poverty_risk_pct",
          "housing_burden_pct")

dat <- read_csv("data/master.csv", show_col_types = FALSE) %>%
  filter(year >= 2014) %>%
  select(geo, year, emig_real_rate_per1k, all_of(pred))

# 2. Rozdelenie: tréning 2014–2021, test 2022–2024
train <- dat %>% filter(year <= 2021)
test  <- dat %>% filter(year >= 2022)

# Metriky zvolené vopred: hlavná RMSE, pomocná MAE
metriky <- metric_set(rmse, mae)

# 3. Naivné modely
naiv_priemer <- mean(train$emig_real_rate_per1k)

naiv_posledna <- train %>%
  filter(year == 2021) %>%
  select(geo, odhad_posledna = emig_real_rate_per1k)

test <- test %>% left_join(naiv_posledna, by = "geo")

# 4. Recept: geo a year nie sú prediktory, ostatné štandardizujeme
recept <- recipe(emig_real_rate_per1k ~ ., data = train) %>%
  update_role(geo, year, new_role = "id") %>%
  step_normalize(all_predictors())

# 5. Lineárna regresia
wf_lm <- workflow() %>%
  add_recipe(recept) %>%
  add_model(linear_reg() %>% set_engine("lm"))

fit_lm <- fit(wf_lm, train)

# 6. LASSO: ladenie penalty 5-násobnou CV, skupiny podľa krajín
folds <- group_vfold_cv(train, group = geo, v = 5)

wf_lasso <- workflow() %>%
  add_recipe(recept) %>%
  add_model(linear_reg(penalty = tune(), mixture = 1) %>%
              set_engine("glmnet"))

lasso_tune <- tune_grid(
  wf_lasso,
  resamples = folds,
  grid = tibble(penalty = 10^seq(-3, 0.5, length.out = 30)),
  metrics = metriky
)

autoplot(lasso_tune)                      # kontrola: minimum nie je na kraji mriežky
best <- select_best(lasso_tune, metric = "rmse")
best

fit_lasso <- finalize_workflow(wf_lasso, best) %>% fit(train)

# 7. Hodnotenie na testovacej vzorke (jediné)
hodnot <- function(odhad, nazov) {
  tibble(truth = test$emig_real_rate_per1k, estimate = odhad) %>%
    metriky(truth, estimate) %>%
    mutate(model = nazov)
}

vysledky <- bind_rows(
  hodnot(naiv_priemer,                         "Naivný: priemer"),
  hodnot(test$odhad_posledna,                  "Naivný: posledná hodnota (2021)"),
  hodnot(predict(fit_lm, test)$.pred,          "Lineárna regresia"),
  hodnot(predict(fit_lasso, test)$.pred,       "LASSO")
) %>%
  select(model, .metric, .estimate) %>%
  pivot_wider(names_from = .metric, values_from = .estimate) %>%
  arrange(rmse)

vysledky

# 8. Koeficienty (smer a výber premenných)
tidy(fit_lm)
tidy(fit_lasso) %>% filter(estimate != 0)


#penalty .config         1   0.001 pre0_mod01_post0
#model                            rmse   mae
 # 1 Naivný: posledná hodnota (2021) 0.539 0.286
#2 LASSO                           1.46  1.22 
#3 Lineárna regresia               1.47  1.23 
#4 Naivný: priemer                 1.89  1.65 
# перевірка 

#> tidy(fit_lm)
#term                 estimate std.error statistic  p.value
#   1 (Intercept)             2.77      0.135    20.4   3.61e-41
# 2 mzda                   -2.81      0.397    -7.09  9.55e-11
# 3 nezam_edu              -0.370     0.209    -1.77  8.00e- 2
# 4 dan                     0.461     0.166     2.78  6.35e- 3
# 5 hdp                     1.15      0.336     3.42  8.46e- 4
# 6 crime_perception_pct   -1.16      0.186    -6.25  6.22e- 9
# 7 poverty_risk_pct        1.10      0.271     4.05  9.07e- 5
# 8 housing_burden_pct      0.178     0.198     0.901 3.69e- 1
# > tidy(fit_lasso) %>% filter(estimate != 0)

# <chr>                   <dbl>   <dbl>
#   1 (Intercept)             2.77    0.001
# 2 mzda                   -2.77    0.001
# 3 nezam_edu              -0.368   0.001
# 4 dan                     0.450   0.001
# 5 hdp                     1.12    0.001
# 6 crime_perception_pct   -1.15    0.001
# 7 poverty_risk_pct        1.09    0.001
# 8 housing_burden_pct      0.167   0.001

# перевіримо hdp mzda a dan - corr  0.9386593 (multikolinerita)
# запуск двох моделей на гдп і на мзду. 

# 1. Koreláciu a VIF (nad 5 = problém)
cor(train[c("mzda", "hdp", "dan")], method = "spearman")

f_vsetko <- emig_real_rate_per1k ~ mzda + nezam_edu + dan + hdp +
  crime_perception_pct + poverty_risk_pct + housing_burden_pct

car::vif(lm(f_vsetko, data = train))   # install.packages("car"), ak chýba

# 2. CV porovnanie troch variantov (rovnaké foldy ako pri LASSO)
varianty <- list(
  "všetko"   = f_vsetko,
  "bez hdp"  = update(f_vsetko, . ~ . - hdp),
  "bez mzda" = update(f_vsetko, . ~ . - mzda)
)

map_dfr(varianty, function(f) {
  workflow() %>%
    add_formula(f) %>%
    add_model(linear_reg()) %>%
    fit_resamples(folds, metrics = metriky) %>%
    collect_metrics()
}, .id = "variant") %>%
  select(variant, .metric, mean) %>%
  pivot_wider(names_from = .metric, values_from = mean)

# 3. Naivné modely
naiv_priemer <- mean(train$emig_real_rate_per1k)

naiv_posledna <- train %>%
  filter(year == 2021) %>%
  select(geo, odhad_posledna = emig_real_rate_per1k)

test <- test %>% left_join(naiv_posledna, by = "geo")

# 4. Recept: geo a year nie sú prediktory, ostatné štandardizujeme
recept <- recipe(emig_real_rate_per1k ~ ., data = train) %>%
  update_role(geo, year, new_role = "id") %>%
  step_normalize(all_predictors())

# 5. Lineárna regresia
wf_lm <- workflow() %>%
  add_recipe(recept) %>%
  add_model(linear_reg() %>% set_engine("lm"))

fit_lm <- fit(wf_lm, train)

# 6. LASSO: ladenie penalty 5-násobnou CV, skupiny podľa krajín
folds <- group_vfold_cv(train, group = geo, v = 5)

wf_lasso <- workflow() %>%
  add_recipe(recept) %>%
  add_model(linear_reg(penalty = tune(), mixture = 1) %>%
              set_engine("glmnet"))

lasso_tune <- tune_grid(
  wf_lasso,
  resamples = folds,
  grid = tibble(penalty = 10^seq(-3, 0.5, length.out = 30)),
  metrics = metriky
)

autoplot(lasso_tune)                      # kontrola: minimum nie je na kraji mriežky
best <- select_best(lasso_tune, metric = "rmse")
best

fit_lasso <- finalize_workflow(wf_lasso, best) %>% fit(train)

# 7. Hodnotenie na testovacej vzorke (jediné)
hodnot <- function(odhad, nazov) {
  tibble(truth = test$emig_real_rate_per1k, estimate = odhad) %>%
    metriky(truth, estimate) %>%
    mutate(model = nazov)
}

vysledky <- bind_rows(
  hodnot(naiv_priemer,                         "Naivný: priemer"),
  hodnot(test$odhad_posledna,                  "Naivný: posledná hodnota (2021)"),
  hodnot(predict(fit_lm, test)$.pred,          "Lineárna regresia"),
  hodnot(predict(fit_lasso, test)$.pred,       "LASSO")
) %>%
  select(model, .metric, .estimate) %>%
  pivot_wider(names_from = .metric, values_from = .estimate) %>%
  arrange(rmse)

vysledky

# 8. Koeficienty (smer a výber premenných)
tidy(fit_lm)
tidy(fit_lasso) %>% filter(estimate != 0)


#penalty .config           1   0.597 pre0_mod24_post0
# > vysledky
# model                            rmse   mae

#   1 Naivný: posledná hodnota (2021) 0.539 0.286
# 2 LASSO                           1.14  0.832
# 3 Lineárna regresia               1.47  1.23 
# 4 Naivný: priemer                 1.89  1.65 

#   > # 8. Koeficienty (smer a výber premenných)

# term                 estimate std.error statistic  p.value
# <chr>                   <dbl>     <dbl>     <dbl>    <dbl>
#   1 (Intercept)             2.77      0.135    20.4   3.61e-41
# 2 mzda                   -2.81      0.397    -7.09  9.55e-11
# 3 nezam_edu              -0.370     0.209    -1.77  8.00e- 2
# 4 dan                     0.461     0.166     2.78  6.35e- 3
# 5 hdp                     1.15      0.336     3.42  8.46e- 4
# 6 crime_perception_pct   -1.16      0.186    -6.25  6.22e- 9
# 7 poverty_risk_pct        1.10      0.271     4.05  9.07e- 5
# 8 housing_burden_pct      0.178     0.198     0.901 3.69e- 1
# > tidy(fit_lasso) %>% filter(estimate != 0)

# term        estimate penalty
#   1 (Intercept)     2.77   0.597
# 2 mzda           -1.48   0.597

# результати змінилися, без гдп краще. повертаємося на початок і прибираємо з pred "hdp"
# перевірка nezam a nezam_edu і бачимо результати нижче, що nezam справляється краще. тож маємо замінити в моделі і цей параметр
# variant     mae  rmse

#   1 nezam      2.41  2.99
# 2 nezam_edu  2.61  3.30
# 3 bez nezam  2.69  3.38
# результати на новій моделі лассо з nezam трохи прогіршилися 1,26 проти 1,18), але це не причина повертатися назад. На 51 рядку така різниця це шум, а змінну ми обрали за навчальними даними. Дивитися на тест при виборі змінних не можна.

#Зарплата і бідність пов'язані з еміграцією в очікуваному напрямку.
#Безробіття і злочинність мають несподівані знаки, треба коментар.
#Для прогнозу «минулорічна еміграція країни» надійніша, ніж усі показники разом.




