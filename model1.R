library(tidyverse)
library(glmnet)

set.seed(42)

df <- read_csv("data/master.csv", show_col_types = FALSE)

target <- "emig_rate_per1k"
features <- c(
  "mzda", "nezam", "dan", "hdp",
  "educated_abroad_pct", "educated_abroad_per_1k",
  "crime_perception_pct", "poverty_risk_pct", "housing_burden_pct"
)

# Хронологічний спліт (Train: 2010–2021, Test: 2022–2024)
train <- df |> filter(year <= 2021)
test  <- df |> filter(year > 2021)

rmse <- function(y, yhat) sqrt(mean((y - yhat)^2, na.rm = TRUE))

# 1. Наївна (середнє)
pred_naive_mean <- rep(mean(train[[target]]), nrow(test))

# 2. Наївна (останнє відоме значення по кожній країні)
last_vals <- train |>
  group_by(geo) |>
  slice_max(year, n = 1, with_ties = FALSE) |>
  ungroup() |>
  select(geo, last_val = all_of(target))

pred_naive_last <- test |>
  left_join(last_vals, by = "geo") |>
  pull(last_val) |>
  replace_na(mean(train[[target]]))

# 3. Лінійна регресія
lm_mod  <- lm(reformulate(features, target), data = train)
pred_lm <- predict(lm_mod, newdata = test)

# 4. LASSO (усі країни разом)
lasso_mod  <- cv.glmnet(as.matrix(train[, features]), train[[target]],
                        alpha = 1, nfolds = 5, standardize = TRUE)
pred_lasso <- as.numeric(predict(lasso_mod, newx = as.matrix(test[, features]), s = "lambda.min"))

# Збираємо прогнози
res <- test |>
  mutate(
    y_true     = .data[[target]],
    naive_mean = pred_naive_mean,
    naive_last = pred_naive_last,
    lm         = pred_lm,
    lasso      = pred_lasso
  )

# Таблиця RMSE: загалом + розбивка тих самих прогнозів по групах (без нових моделей)
calc_rmse <- function(d) {
  tibble(
    Naive_Mean = rmse(d$y_true, d$naive_mean),
    Naive_Last = rmse(d$y_true, d$naive_last),
    LM         = rmse(d$y_true, d$lm),
    LASSO      = rmse(d$y_true, d$lasso)
  )
}

rmse_table <- bind_rows(
  calc_rmse(res) |> mutate(Scope = "Усі разом", .before = 1),
  res |> group_by(Scope = skupina) |> group_modify(~ calc_rmse(.x)) |> ungroup()
)

print(rmse_table)
print(coef(lasso_mod, s = "lambda.min"))