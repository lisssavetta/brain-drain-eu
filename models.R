# 04_modely.R — modely pre všetky krajiny spolu aj pre bohatšie a chudobnejšie samostatne
library(readr)
library(tidymodels)    # načíta aj dplyr, tidyr, purrr, ggplot2

# 1. Premenné a dáta (2014–2024), vyvážený panel: len krajiny s kompletnými 11 rokmi
pred <- c("mzda", "nezam_edu", "dan", "crime_perception_pct", "poverty_risk_pct", "housing_burden_pct")

dat <- read_csv("data/master.csv", show_col_types = FALSE) %>%
  filter(year >= 2014) %>%
  group_by(geo) %>%
  filter(n_distinct(year) == 11) %>%
  ungroup() %>%
  select(geo, skupina, year, emig_real_rate_per1k, all_of(pred))

metriky <- metric_set(rmse, mae)                           # hlavná RMSE, pomocná MAE (zvolené vopred)
mriezka <- tibble(penalty = 10^seq(-3, 0.5, length.out = 30))

# 2. Funkcia: všetky modely pre jeden súbor dát (všetky krajiny alebo jedna skupina)
modeluj <- function(df, nazov) {
  # rozdelenie: tréning 2014–2021, test 2022–2024
  df    <- select(df, -skupina)
  train <- filter(df, year <= 2021)
  test  <- filter(df, year >= 2022)
  
  # naivné modely: priemer a posledná hodnota (2021)
  naiv_priemer  <- mean(train$emig_real_rate_per1k)
  naiv_posledna <- train %>% filter(year == 2021) %>%
    select(geo, odhad_posledna = emig_real_rate_per1k)
  test <- left_join(test, naiv_posledna, by = "geo")
  
  # kontrola dát
  stopifnot(!anyNA(df), setequal(train$geo, test$geo), !anyNA(test$odhad_posledna))
  cat(nazov, ": krajiny", n_distinct(df$geo), "| tréning", nrow(train), "| test", nrow(test), "\n")
  
  # recept: geo a year nie sú prediktory, ostatné štandardizujeme
  recept <- recipe(emig_real_rate_per1k ~ ., data = train) %>%
    update_role(geo, year, new_role = "id") %>%
    step_normalize(all_predictors())
  
  # lineárna regresia
  fit_lm <- fit(workflow(recept, linear_reg()), train)
  
  # LASSO: ladenie penalty 5-násobnou CV (skupiny podľa krajín)
  wf_lasso <- workflow(recept, linear_reg(penalty = tune(), mixture = 1) %>% set_engine("glmnet"))
  set.seed(123)
  lasso_tune <- tune_grid(wf_lasso, group_vfold_cv(train, group = geo, v = 5),
                          grid = mriezka, metrics = metriky)
  fit_lasso <- finalize_workflow(wf_lasso, select_best(lasso_tune, metric = "rmse")) %>% fit(train)
  
  # odhady na teste (pre dashboard)
  odhady <- tibble(geo = test$geo, truth = test$emig_real_rate_per1k,
                   `Naivný: posledná hodnota (2021)` = test$odhad_posledna,
                   `Lineárna regresia` = predict(fit_lm, test)$.pred,
                   LASSO = predict(fit_lasso, test)$.pred)
  
  # hodnotenie na testovacej vzorke
  vysledky <- list("Naivný: priemer"                 = naiv_priemer,
                   "Naivný: posledná hodnota (2021)" = test$odhad_posledna,
                   "Lineárna regresia"               = predict(fit_lm, test)$.pred,
                   "LASSO"                           = predict(fit_lasso, test)$.pred) %>%
    imap_dfr(~ metriky(tibble(truth = test$emig_real_rate_per1k, estimate = .x), truth, estimate), .id = "model") %>%
    pivot_wider(id_cols = model, names_from = .metric, values_from = .estimate) %>%
    arrange(rmse)
  
  # stabilita výberu premenných: 20 rôznych rozdelení do foldov (len tréning)
  stab <- map_dfr(1:20, ~ {
    set.seed(.x)
    tn <- tune_grid(wf_lasso, group_vfold_cv(train, group = geo, v = 5), grid = mriezka, metrics = metriky)
    finalize_workflow(wf_lasso, select_best(tn, metric = "rmse")) %>%
      fit(train) %>% tidy() %>% filter(term != "(Intercept)")
  }) %>%
    group_by(term) %>%
    summarise(ponechana_pct = mean(estimate != 0) * 100, priemerny_koef = mean(estimate)) %>%
    arrange(desc(ponechana_pct))
  
  list(vysledky = vysledky, lm = tidy(fit_lm), lasso = filter(tidy(fit_lasso), estimate != 0),
       lasso_all = tidy(fit_lasso), odhady = odhady,
       stabilita = stab, graf = autoplot(lasso_tune) + ggtitle(nazov))
}

# 3. Spustenie: všetky krajiny spolu a obe skupiny samostatne
sk <- list("všetky"       = dat,
           "bohatšie"     = filter(dat, skupina == "bohatšie"),
           "chudobnejšie" = filter(dat, skupina == "chudobnejšie"))
res <- imap(sk, modeluj)

# 4. Výsledky
res[["všetky"]]$graf; res[["bohatšie"]]$graf; res[["chudobnejšie"]]$graf  # minimum nemá byť na kraji mriežky
bind_rows(map(res, "vysledky"), .id = "skupina")     # chyby na teste (RMSE, MAE)
bind_rows(map(res, "lasso"), .id = "skupina")        # nenulové koeficienty LASSO
bind_rows(map(res, "stabilita"), .id = "skupina")    # ako často LASSO ponechá premennú
res[["všetky"]]$lm                                   # koeficienty regresie (smer vplyvu)


# 5. Uloženie výsledkov pre dashboard
dir.create("data", showWarnings = FALSE)
saveRDS(res, file.path("data", "dashboard_snimka.rds"))