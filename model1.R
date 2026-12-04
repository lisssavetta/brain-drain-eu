# 04_modely.R — modely na všetkých krajinách spolu (vyvážený panel 2014–2024)
library(readr)
library(dplyr)
library(tidyr)
library(purrr)
library(tidymodels)

# 1. Premenné (po kontrole v 05 prípadne vymeňte nezam za nezam_edu)
pred <- c("mzda", "nezam_edu", "dan",
          "crime_perception_pct", "poverty_risk_pct",
          "housing_burden_pct")

# 2. Dáta: len krajiny s kompletnými údajmi za všetkých 11 rokov
dat <- read_csv("data/master.csv", show_col_types = FALSE) %>%
  filter(year >= 2014) %>%
  group_by(geo) %>%
  filter(n_distinct(year) == 11) %>%
  ungroup() %>%
  select(geo, year, emig_real_rate_per1k, all_of(pred))

# 3. Rozdelenie: tréning 2014–2021, test 2022–2024
train <- dat %>% filter(year <= 2021)
test  <- dat %>% filter(year >= 2022)

# Kontrola dát
cat("Krajiny:", n_distinct(dat$geo), "| riadky:", nrow(dat),
    "| tréning:", nrow(train), "| test:", nrow(test), "\n")
stopifnot(!anyNA(dat), setequal(train$geo, test$geo))

metriky <- metric_set(rmse, mae)          # hlavná RMSE, pomocná MAE

# 4. Naivné modely
naiv_priemer <- mean(train$emig_real_rate_per1k)

naiv_posledna <- train %>%
  filter(year == 2021) %>%
  select(geo, odhad_posledna = emig_real_rate_per1k)

test <- test %>% left_join(naiv_posledna, by = "geo")
stopifnot(!anyNA(test$odhad_posledna))

# 5. Recept: geo a year nie sú prediktory, ostatné štandardizujeme
recept <- recipe(emig_real_rate_per1k ~ ., data = train) %>%
  update_role(geo, year, new_role = "id") %>%
  step_normalize(all_predictors())

# 6. Lineárna regresia
wf_lm <- workflow() %>%
  add_recipe(recept) %>%
  add_model(linear_reg() %>% set_engine("lm"))

fit_lm <- fit(wf_lm, train)

# 7. LASSO: ladenie penalty 5-násobnou CV, skupiny podľa krajín
mriezka <- tibble(penalty = 10^seq(-3, 0.5, length.out = 30))

wf_lasso <- workflow() %>%
  add_recipe(recept) %>%
  add_model(linear_reg(penalty = tune(), mixture = 1) %>%
              set_engine("glmnet"))

set.seed(123)
folds <- group_vfold_cv(train, group = geo, v = 5)

lasso_tune <- tune_grid(wf_lasso, resamples = folds,
                        grid = mriezka, metrics = metriky)

autoplot(lasso_tune)
best <- select_best(lasso_tune, metric = "rmse")
best

fit_lasso <- finalize_workflow(wf_lasso, best) %>% fit(train)

# 8. Hodnotenie na testovacej vzorke (jediné)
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

# 9. Koeficienty (smer a výber premenných)
tidy(fit_lm)
tidy(fit_lasso) %>% filter(estimate != 0)

# 10. Stabilita výberu premenných: 20 rôznych rozdelení do foldov (len tréning)
stabilita <- map_dfr(1:20, function(s) {
  set.seed(s)
  fl <- group_vfold_cv(train, group = geo, v = 5)
  tn <- tune_grid(wf_lasso, resamples = fl, grid = mriezka, metrics = metriky)
  b  <- select_best(tn, metric = "rmse")
  finalize_workflow(wf_lasso, b) %>% fit(train) %>%
    tidy() %>%
    filter(term != "(Intercept)") %>%
    mutate(seed = s, penalty = b$penalty, ponechana = estimate != 0)
})

stabilita %>%
  group_by(term) %>%
  summarise(ponechana_v_pct = mean(ponechana) * 100,
            priemerny_koef  = mean(estimate)) %>%
  arrange(desc(ponechana_v_pct))

summary(stabilita$penalty)