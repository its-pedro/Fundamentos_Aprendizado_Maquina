source("R/dados.R")
source("R/exploracao.R")
source("R/modelos.R")

SEED <- 67
PATH_DATA <- "data-raw/all_pokemon_data.csv"
GEN_ANALYSIS <- T # T: gerar os graficos

data <- load_data(PATH_DATA)

if(GEN_ANALYSIS) data_analysis(data)

splits <- gen_split(data, train_start = 1, val_start = 8, test_start = 9)
train <- splits$train
val <- splits$val
test <- splits$test

# Proporção de linhas em relação ao total das três partições.
split_sizes <- vapply(splits, nrow, integer(1))
print(data.frame(
  Particao = names(split_sizes),
  Observacoes = unname(split_sizes),
  Percentual = round(100 * unname(split_sizes) / sum(split_sizes), 2)
), row.names = FALSE)

vars <- c(
  "Health", "Attack", "Defense",
  "Special.Attack", "Special.Defense", "Speed",
  "Base.Stat.Total", "Typing", "Primary.Type", "Secondary.Type"
)

train <- train |> dplyr::select(dplyr::all_of(vars))
val   <- val   |> dplyr::select(dplyr::all_of(vars))
test  <- test  |> dplyr::select(dplyr::all_of(vars))

# Preserva os dados originais para o reajuste final da normalização.
train_raw <- train
val_raw <- val
test_raw <- test

normalized <- normalize(train, val, test)
train <- normalized$train
val <- normalized$val
test <- normalized$test

# Treinamento e Validacao
## Random Forest
rf_search <- random_search_rf(train, val, n_trials = 20L, seed = SEED, use_class_weights = T)
print(rf_search$results)
rf_result <- rf_search$best_result
print_model_metrics(rf_result, "Random forest", "Validacao")

## AdaBoost
ada_search <- random_search_ada(train, val, n_tree = 200L, depths = 1L, seed = SEED, use_class_weights = T)
print(ada_search$results)
ada_result <- ada_search$best_result
print_model_metrics(ada_result, "AdaBoost", "Validacao")

## Gradient Boosting
### Busca de hiperparâmetros usando apenas treino e validação.
gb_search <- random_search_gb(train, val, n_trials = 20L, seed = SEED, use_class_weights = T)
print(gb_search$results)
gb_result <- gb_search$best_result
print_model_metrics(gb_result, "Gradient boosting", "Validacao")

# Comparação das métricas finais no mesmo conjunto de validação.
val_metrics <- save_model_metrics(list(
  "Random forest" = rf_result,
  "AdaBoost" = ada_result,
  "Gradient boosting" = gb_result
), dataset_name = "Validacao")

# Avaliação final
## Random Forest
rf_test_result <- test_random_forest(
  train_raw, val_raw, test_raw, best_result = rf_result, seed = SEED
)
print_model_metrics(rf_test_result, "Random forest", "Teste")
save_confusion_heatmap(rf_test_result, "Random forest", "random_forest")
rf_roc <- save_model_roc(
  rf_test_result, test_raw$Typing, "Random forest", "random_forest"
)
print(dplyr::arrange(rf_roc$auc_table, dplyr::desc(AUC)))

## AdaBoost
ada_test_result <- test_adaboost(
  train_raw, val_raw, test_raw, best_result = ada_result, seed = SEED
)
print_model_metrics(ada_test_result, "AdaBoost", "Teste")
save_confusion_heatmap(ada_test_result, "AdaBoost", "adaboost")
ada_roc <- save_model_roc(
  ada_test_result, test_raw$Typing, "AdaBoost", "adaboost"
)
print(dplyr::arrange(ada_roc$auc_table, dplyr::desc(AUC)))

## Gradient Boosting
gb_test_result <- test_gradient_boosting(
  train_raw, val_raw, test_raw, best_result = gb_result, seed = SEED
)
print_model_metrics(gb_test_result, "Gradient boosting", "Teste")
save_confusion_heatmap(gb_test_result, "Gradient boosting", "gradient_boosting")
gb_roc <- save_model_roc(
  gb_test_result, test_raw$Typing, "Gradient boosting", "gradient_boosting"
)
print(dplyr::arrange(gb_roc$auc_table, dplyr::desc(AUC)))

# Comparação das métricas finais no mesmo conjunto de teste.
final_metrics <- save_model_metrics(list(
  "Random forest" = rf_test_result,
  "AdaBoost" = ada_test_result,
  "Gradient boosting" = gb_test_result
))

# Avaliação complementar por pertencimento a qualquer um dos tipos.
any_type_results <- list(random_forest = rf_test_result,
                         adaboost = ada_test_result, gradient_boosting = gb_test_result)
any_type_names <- c(random_forest = "Random forest", adaboost = "AdaBoost",
                    gradient_boosting = "Gradient boosting")
any_type_graphs <- lapply(names(any_type_results), function(id) {
  result <- any_type_results[[id]]
  list(
    roc = save_model_roc(
      result, test_raw$Primary.Type, any_type_names[[id]], id,
      secondary = test_raw$Secondary.Type
    ),
    confusion = save_any_type_confusion(
      result, test_raw$Primary.Type, test_raw$Secondary.Type, any_type_names[[id]], id
    )
  )
})
names(any_type_graphs) <- names(any_type_results)
