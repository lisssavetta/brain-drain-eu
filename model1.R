# 04_modely.R — modely na všetkých krajinách spolu (vyvážený panel 2014–2024)
library(readr)
library(dplyr)
library(tidyr)
library(tidymodels)

set.seed(123)

# 1. Dáta (2014–2024), výber premenných a filter krajín s kompletnými 11 rokmi
pred <- c("mzda", "nezam_edu", "dan",
          "crime_perception_pct", "poverty_risk_pct",
          "housing_burden_pct")

dat <- read_csv("data/master.csv", show_col_types = FALSE) %>%
  filter(year >= 2014) %>%
  group_by(geo) %>%
  filter(n() == 11) %>%                      # iba krajiny s kompletnými údajmi za 2014–2024 (15 krajín) тому що ми не можемо взяти країни яких немає історії або не згадувалися взагалі в тесті. наприклад як SK, IS etc. 
  ungroup() %>%
  select(geo, year, emig_real_rate_per1k, all_of(pred))

# Kontrola počtu krajín a riadkov
n_distinct(dat$geo)
nrow(dat)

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

autoplot(lasso_tune)                         # kontrola: minimum nie je na kraji mriežky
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
  hodnot(naiv_priemer,                    "Naivný: priemer"),
  hodnot(test$odhad_posledna,             "Naivný: posledná hodnota (2021)"),
  hodnot(predict(fit_lm, test)$.pred,     "Lineárna regresia"),
  hodnot(predict(fit_lasso, test)$.pred,  "LASSO")
) %>%
  select(model, .metric, .estimate) %>%
  pivot_wider(names_from = .metric, values_from = .estimate) %>%
  arrange(rmse)

vysledky

# 8. Koeficienty (smer a výber premenných)
tidy(fit_lm)
tidy(fit_lasso) %>% filter(estimate != 0)

# H1. Якість життя важить не менше за гроші Твердження: бідність, витрати на житло і відчуття злочинності пов'язані з еміграцією так само сильно, як зарплата.
# берем nezam_edu, з незам мають малу різницю по результатам, але це нам більше підходить по темі