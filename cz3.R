# Specyfikacje modeli z tunowaniem hiperparametrów

# Model liniowy zwykły (lm) – brak hiperparametrów do tuningu
lm_spec <- 
  linear_reg() %>%
  set_engine("lm") %>%
  set_mode("regression")

# Ridge 
ridge_spec <- 
  linear_reg(
    penalty = tune(), 
    mixture = 0        
  ) %>%
  set_engine("glmnet") %>%
  set_mode("regression")

# Las losowy (Random Forest)
rf_spec <- 
  rand_forest(
    mtry = tune(), 
    min_n = tune(), 
    trees = tune()
  ) %>% 
  set_engine("ranger") %>% 
  set_mode("regression")

# Cubist
cubist_spec <- 
  cubist_rules(
    committees = tune(), 
    neighbors = tune()
  ) %>%
  set_engine("Cubist") %>% 
  set_mode("regression")

# XGBoost
xgb_spec <- 
  boost_tree(
    tree_depth = tune(),
    learn_rate = tune(),
    loss_reduction = tune(),
    min_n = tune(),
    sample_size = tune(),
    trees = tune()
  ) %>%
  set_engine("xgboost") %>%
  set_mode("regression")

# Lista modeli
models <- list(
  lm = lm_spec,
  ridge = ridge_spec,
  rf = rf_spec,
  xgb = xgb_spec,
  cubist = cubist_spec
)


# Testowanie przepisu + modelu
recipes <- list(
  base = rec_base,
  interact = rec_interact,
  interact2 = rec_interact2
)

wf_set <- workflow_set(preproc = recipes, models = models)
wf_set

# Random Forest
rf_param <- 
  rf_spec |>
  extract_parameter_set_dials() |> 
  update(
    min_n = min_n(c(8, 14)),
    mtry = mtry(c(3, 8)),
    trees = trees(c(50, 500))
  )

# XGBoost
xgb_param <- 
  xgb_spec |> 
  extract_parameter_set_dials() |> 
  update(
    min_n = min_n(c(8, 14)), 
    trees = trees(c(50, 500)), 
    tree_depth = tree_depth(c(2, 10)),
    learn_rate = learn_rate(c(0.01, 0.3)),
    loss_reduction = loss_reduction(c(0, 5)),
    sample_size = sample_prop(c(0.5, 1))
  )

# Cubist
cubist_param <- 
  cubist_spec |>
  extract_parameter_set_dials() |> 
  update(
    committees = committees(c(1, 10)),
    neighbors = neighbors(c(0, 5))
  )

# Ridge (regresja grzbietowa)
ridge_param <- 
  ridge_spec |>
  extract_parameter_set_dials() |>
  update(
    penalty = penalty(c(0.001, 1))
  )

# LM (brak parametrów do tuningu)
lm_param <- lm_spec |> extract_parameter_set_dials()

# Dodanie zakresów parametrów do workflow options
wf_set
wf_set <- wf_set |> option_add(param_info = rf_param, id = "base_rf")
wf_set <- wf_set |> option_add(param_info = xgb_param, id = "base_xgb")
wf_set <- wf_set |> option_add(param_info = cubist_param, id = "base_cubist")
wf_set <- wf_set |> option_add(param_info = ridge_param, id = "base_ridge")
wf_set <- wf_set |> option_add(param_info = lm_param, id = "base_lm")

wf_set <- wf_set |> option_add(param_info = rf_param, id = "interact_rf")
wf_set <- wf_set |> option_add(param_info = xgb_param, id = "interact_xgb")
wf_set <- wf_set |> option_add(param_info = cubist_param, id = "interact_cubist")
wf_set <- wf_set |> option_add(param_info = ridge_param, id = "interact_ridge")
wf_set <- wf_set |> option_add(param_info = lm_param, id = "interact_lm")

wf_set <- wf_set |> option_add(param_info = rf_param, id = "interact2_rf")
wf_set <- wf_set |> option_add(param_info = xgb_param, id = "interact2_xgb")
wf_set <- wf_set |> option_add(param_info = cubist_param, id = "interact2_cubist")
wf_set <- wf_set |> option_add(param_info = ridge_param, id = "interact2_ridge")
wf_set <- wf_set |> option_add(param_info = lm_param, id = "interact2_lm")

wf_set

wf_set |>
  split(~wflow_id) |>
  map(
    \(x) extract_parameter_set_dials(
      x = x,
      id = x$wflow_id
    ) |>
      _$object
  )

race_ctrl <-
  control_race(
    save_pred = TRUE,
    parallel_over = "everything",
    save_workflow = FALSE
  )

tune_result <-
  wf_set  |> 
  workflow_map(
    "tune_race_anova",
    seed = 1503,
    resamples = folds,
    grid = 50,                 
    control = race_ctrl,
    verbose = TRUE,
    metrics = metric_set(rmse, mae, rsq)
  )

best_results <-
  tune_result |>
  split(~wflow_id) |>
  map(
    \(x)
    extract_workflow_set_result(x = x, id = x$wflow_id) |>
      select_best(metric = "rmse",)
  )


best_models <-
  tune_result |>
  split(~wflow_id) |>
  map(
    \(x) 
    extract_workflow(x = x, id = x$wflow_id) |>
      finalize_workflow(best_results[[x$wflow_id]]) |>
      last_fit(
        split = split, 
        metrics = metric_set(rmse, rsq, mae)
      )
  )

tune_result
best_models
best_params_tbl <- map_dfr(names(best_results), function(id) {
  tibble(wflow_id = id, config = list(best_results[[id]]))
}) %>%
  mutate(config = map_chr(config, ~ paste(names(.x), "=", as.character(.x), collapse = "; ")))

#Najlepsze hiperparametry np. base_rf mtry=8 trees=270 min_n=8
best_params_tbl
