source("R/dados.R")
source("R/exploracao.R")
source("R/modelos.R")

SEED <- 67
PATH_DATA <- "data-raw/all_pokemon_data.csv"
GEN_ANALYSIS <- F # T: gerar os graficos

data <- load_data(PATH_DATA, unique = T)

if(GEN_ANALYSIS) data_analysis(data)

splits <- gen_split(data, train_start = 1, val_start = 6, test_start = 8)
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
  "Base.Stat.Total", "Typing"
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

# Validacao
## TODO - Random Forest

## TODO - AdaBoost

## Gradient Boosting
### Busca de hiperparâmetros usando apenas treino e validação.
gb_search <- random_search_gb(train, val, n_trials = 20L, seed = SEED)
print(gb_search$results)
gb_result <- gb_search$best_result
print_model_metrics(gb_result, "Gradient boosting", "Validacao")
print(gb_result$metrics$confusion_matrix)

# Avaliação final
## TODO - Random Forest

## TODO - AdaBoost

## Gradient Boosting
gb_test_result <- test_gradient_boosting(
  train_raw, val_raw, test_raw, best_result = gb_result, seed = SEED
)
print_model_metrics(gb_test_result, "Gradient boosting", "Teste")
print(gb_test_result$metrics$confusion_matrix)
