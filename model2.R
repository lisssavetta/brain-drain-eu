# 05_modely_skupiny.R — samostatné modely pre bohatšie a chudobnejšie krajiny (H2)
library(readr)
library(dplyr)
library(tidyr)
library(tidymodels)

set.seed(123)

# 1. Dáta (2014–2024), vyvážený panel (15 krajín s kompletnými 11 rokmi)
pred <- c("mzda", "nezam_edu", "dan",
          "crime_perception_pct", "poverty_risk_pct",
          "housing_burden_pct")

dat <- read_csv("data/master.csv", show_col_types = FALSE) %>%
  filter(year >= 2014) %>%
  group_by(geo) %>%
  filter(n() == 11) %>%                      # iba krajiny s kompletnými údajmi za 2014–2024
  ungroup() %>%
  select(geo, skupina, year, emig_real_rate_per1k, all_of(pred))

# Metriky zvolené vopred: hlavná RMSE, pomocná MAE
metriky <- metric_set(rmse, mae)

# 2. Funkcia na odhad naivných modelov a LASSO pre jednu skupinu krajín
modeluj_skupinu <- function(df_skupina, nazov_skupiny) {
  
  # Rozdelenie na tréning (2014–2021) a test (2022–2024)
  train <- df_skupina %>% filter(year <= 2021) %>% select(-skupina)
  test  <- df_skupina %>% filter(year >= 2022) %>% select(-skupina)
  
  # Naivné modely (priemer a posledná hodnota z roku 2021)
  naiv_priemer <- mean(train$emig_real_rate_per1k)
  
  naiv_posledna <- train %>%
    filter(year == 2021) %>%
    select(geo, odhad_posledna = emig_real_rate_per1k)
  
  test <- test %>% left_join(naiv_posledna, by = "geo")
  
  # Recept: geo a year sú ID, prediktory štandardizujeme
  recept <- recipe(emig_real_rate_per1k ~ ., data = train) %>%
    update_role(geo, year, new_role = "id") %>%
    step_normalize(all_predictors())
  
  # LASSO: ladenie penalty 5-násobnou CV podľa krajín
  set.seed(123)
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
  
  best <- select_best(lasso_tune, metric = "rmse")
  fit_lasso <- finalize_workflow(wf_lasso, best) %>% fit(train)
  
  # Hodnotenie na testovacej vzorke
  hodnot <- function(odhad, nazov_modelu) {
    tibble(truth = test$emig_real_rate_per1k, estimate = odhad) %>%
      metriky(truth, estimate) %>%
      mutate(skupina = nazov_skupiny, model = nazov_modelu)
  }
  
  vysledky <- bind_rows(
    hodnot(naiv_priemer,                   "Naivný: priemer"),
    hodnot(test$odhad_posledna,            "Naivný: posledná hodnota (2021)"),
    hodnot(predict(fit_lasso, test)$.pred, "LASSO")
  ) %>%
    select(skupina, model, .metric, .estimate) %>%
    pivot_wider(names_from = .metric, values_from = .estimate) %>%
    arrange(rmse)
  
  # Nenulové koeficienty LASSO modelu (výber faktorov pre danú skupinu)
  koef <- tidy(fit_lasso) %>%
    filter(estimate != 0) %>%
    mutate(skupina = nazov_skupiny) %>%
    select(skupina, term, estimate, penalty)
  
  list(
    vysledky = vysledky,
    koeficienty = koef,
    best_penalty = best,
    tune_plot = autoplot(lasso_tune) + ggtitle(paste("LASSO CV:", nazov_skupiny))
  )
}

# 3. Spustenie pre obe skupiny samostatne
res_bohatsie     <- modeluj_skupinu(filter(dat, skupina == "bohatšie"),     "bohatšie")
res_chudobnejsie <- modeluj_skupinu(filter(dat, skupina == "chudobnejšie"), "chudobnejšie")

# 4. Kontrola ladenia penalty (minimum by nemalo byť na kraji mriežky)
res_bohatsie$tune_plot
res_chudobnejsie$tune_plot

# 5. Porovnanie výsledkov na testovacej vzorke (2022–2024)
vysledky_skupiny <- bind_rows(res_bohatsie$vysledky, res_chudobnejsie$vysledky)
print(vysledky_skupiny)

# 6. Porovnanie vybraných faktorov (nenulové koeficienty LASSO)
koef_skupiny <- bind_rows(res_bohatsie$koeficienty, res_chudobnejsie$koeficienty)
print(koef_skupiny)

# 7. Stabilita výberu premenných v skupinách (20 rôznych rozdelení do foldov)
stabilita_skupiny <- function(df_skupina, nazov) {
  train <- df_skupina %>% filter(year <= 2021) %>% select(-skupina)
  
  recept <- recipe(emig_real_rate_per1k ~ ., data = train) %>%
    update_role(geo, year, new_role = "id") %>%
    step_normalize(all_predictors())
  
  wf <- workflow() %>%
    add_recipe(recept) %>%
    add_model(linear_reg(penalty = tune(), mixture = 1) %>%
                set_engine("glmnet"))
  
  mriezka <- tibble(penalty = 10^seq(-3, 0.5, length.out = 30))
  
  map_dfr(1:20, function(s) {
    set.seed(s)
    tn <- tune_grid(wf, resamples = group_vfold_cv(train, group = geo, v = 5),
                    grid = mriezka, metrics = metriky)
    b <- select_best(tn, metric = "rmse")
    finalize_workflow(wf, b) %>% fit(train) %>% tidy() %>%
      filter(term != "(Intercept)") %>%
      mutate(seed = s, ponechana = estimate != 0)
  }) %>%
    group_by(term) %>%
    summarise(ponechana_v_pct = mean(ponechana) * 100,
              priemerny_koef  = mean(estimate)) %>%
    mutate(skupina = nazov) %>%
    arrange(desc(ponechana_v_pct))
}

bind_rows(
  stabilita_skupiny(filter(dat, skupina == "bohatšie"),     "bohatšie"),
  stabilita_skupiny(filter(dat, skupina == "chudobnejšie"), "chudobnejšie")
)