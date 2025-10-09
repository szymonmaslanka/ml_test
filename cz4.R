res <- tune_result
# Porównanie wyników 
collect_metrics(res) %>%
  ggplot(aes(x = wflow_id, y = mean, fill = .metric)) +
  geom_col(position = "dodge") +
  theme_minimal() +
  labs(title = "Porównanie modeli i przepisów")

tune_result |>
  split(~wflow_id) |>
  map(
    \(x) 
    extract_workflow_set_result(x = x, id = x$wflow_id) |> 
      show_best(metric = "rmse", n = 1) |> 
      select(-n, -.metric, -.config)
  ) |>
  knitr::kable()

tune_result |> 
  rank_results(select_best = T) |> 
  unite("rate", c("mean", "std_err"), sep = "/") |> 
  pivot_wider(names_from = .metric, values_from = rate) |>
  separate_wider_delim(
    cols = mae:rsq, 
    delim = "/", 
    names = c("", "_std_err"), 
    names_sep = "") |> 
  select(-preprocessor, -n, -model) |>
  mutate(.config = str_sub(.config, 20, 30)) |> 
  mutate(across(
    .cols = mae:rsq_std_err, 
    .fns = \(x) signif(x = as.numeric(x), digits = 3)
  )) |> arrange(mae) |> 
  gt::gt() |> 
  gt::tab_header(title = "Wyniki oceny dla zestawu walidacyjnego")

ranked_results <- tune_result |>  
  rank_results(select_best = TRUE) |>
  mutate(wflow_id = fct_reorder(wflow_id, rank))

# --- RMSE ---
plot_rmse <- ranked_results |> 
  filter(.metric == "rmse") |> 
  ggplot(aes(x = wflow_id, y = mean, colour = wflow_id)) +
  geom_point(size = 3) +
  geom_errorbar(aes(ymin = mean - 1.96 * std_err,
                    ymax = mean + 1.96 * std_err), width = 0.4) +
  theme_bw() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  labs(
    title = "Porównanie modeli – RMSE",
    x = "Model",
    y = "RMSE",
    colour = "Model"
  )

# --- MAE ---
plot_mae <- ranked_results |> 
  filter(.metric == "mae") |> 
  ggplot(aes(x = wflow_id, y = mean, colour = wflow_id)) +
  geom_point(size = 3) +
  geom_errorbar(aes(ymin = mean - 1.96 * std_err,
                    ymax = mean + 1.96 * std_err), width = 0.4) +
  theme_bw() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  labs(
    title = "Porównanie modeli – MAE",
    x = "Model",
    y = "MAE",
    colour = "Model"
  )

# --- R² ---
plot_rsq <- ranked_results |> 
  filter(.metric == "rsq") |> 
  ggplot(aes(x = wflow_id, y = mean, colour = wflow_id)) +
  geom_point(size = 3) +
  geom_errorbar(aes(ymin = mean - 1.96 * std_err,
                    ymax = mean + 1.96 * std_err), width = 0.4) +
  theme_bw() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  labs(
    title = "Porównanie modeli – R²",
    x = "Model",
    y = "R²",
    colour = "Model"
  )

# Wyświetlenie wykresów
plot_rmse
plot_mae
plot_rsq

all_fit_metrics <-
  tune_result |>
  split(~wflow_id) |>
  map(
    \(x)
    extract_workflow_set_result(x = x, id = x$wflow_id) |>
      _$.metrics |>
      _[[1]] |> 
      mutate(.config = str_sub(.config, 20, 24))
  )    
all_fit_metrics

#baseRanger
c("mae", "rmse", "rsq") |> 
  map_dfr(
    \(x) 
    tune_result |> 
      extract_workflow_set_result(id = "base_rf") |> 
      select_best(metric = x), .id = ".metric") |> 
  gt::gt()

all_fit_metrics[["base_rf"]] |>                              # Zmień model ...
  filter(.metric == "rsq") |>                               # Zmień statystykę rsq, mae 
  ggplot(aes(trees, .estimate, color = factor(min_n))) +
  geom_point() +
  facet_wrap(~mtry) +
  scale_x_continuous(limits = c(0, 300), breaks = seq(0, 300, 50)) +
  ggtitle(label = "ranger")

# Najlepszy model na zbiorze testowym

test_metrics_list <- list()
test_preds_list   <- list()

# Pętla po wszystkich najlepszych modelach
for (id in names(best_results)) {
  cat("Dopasowuję i oceniam model:", id, "\n")
  
  # Finalizacja i dopasowanie workflow
  final_wf <- 
    extract_workflow(wf_set, id = id) |>
    finalize_workflow(best_results[[id]]) |>
    fit(data = train)
  
  # Predykcje na zbiorze testowym
  preds <- 
    predict(final_wf, new_data = test) |>
    bind_cols(test %>% select(`Sleep Duration`)) |>
    mutate(wflow_id = id)
  
  # Predykcje
  test_preds_list[[id]] <- preds
  
  # Metryki
  mets <- 
    metrics(preds, truth = `Sleep Duration`, estimate = .pred) |>
    mutate(wflow_id = id)
  
  test_metrics_list[[id]] <- mets
}

test_metrics_df <- bind_rows(test_metrics_list)

test_metrics_df %>%
  select(wflow_id, .metric, .estimate) %>%
  pivot_wider(names_from = .metric, values_from = .estimate) %>%
  arrange(rmse) %>%
  gt::gt() %>%
  gt::tab_header(title = "Wyniki najlepszych modeli na zbiorze testowym")

# Wszystkie predykcje razem w jednej ramce
all_test_preds <- bind_rows(test_preds_list)

all_test_preds %>% 
  filter(wflow_id == "base_rf") %>% 
  head(20)

#Najlepsze wyniki base_cubist
#Interakcje między zmiennymi nie wpłyneły znacząco na poprawe modelu