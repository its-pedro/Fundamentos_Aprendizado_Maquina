if (!requireNamespace("tidyr", quietly = TRUE)) install.packages("tidyr")
if (!requireNamespace("dplyr", quietly = TRUE)) install.packages("dplyr")

# Le o CSV em path_data e retorna apenas Pokemon na forma Base.
# Transforma os dois tipos em linhas de Typing, descartando tipos ausentes/vazios.
# Com unique = TRUE, mantém apenas a linha do tipo primário de cada registro.
# Com unique = FALSE (padrão), mantém uma linha por tipo primário/secundário.
# Primary.Type e Secondary.Type preservam os tipos para avaliação, não como entradas.
load_data <- function(path_data, unique = FALSE) {
  if (!is.logical(unique) || length(unique) != 1L || is.na(unique)) {
    stop("unique deve ser TRUE ou FALSE.")
  }
  data <- read.csv(path_data) |>
    dplyr::mutate(
      Primary.Type = Primary.Typing,
      Secondary.Type = dplyr::na_if(Secondary.Typing, "")
    ) |>
    tidyr::pivot_longer(
                        cols = c("Primary.Typing", "Secondary.Typing"),
                        names_to = "Origin.Typing",
                        values_to = "Typing",
                        values_drop_na = T
                        ) |>
    dplyr::filter(
      !is.na(Typing), Typing != "", Form == "Base",
      !unique | Origin.Typing == "Primary.Typing"
    ) |>
    dplyr::mutate(Typing = factor(Typing))
  
    
  return(data)
}

# Divide data por geração, usando números de 1 a 9 para os limites de início.
# Treino: [train_start, val_start); validação: [val_start, test_start);
# teste: de test_start em diante. Gerações anteriores a train_start são excluídas.
# Retorna uma lista com train, val e test, preservando as colunas originais.
# As linhas dos dois tipos de um Pokémon permanecem na mesma partição.
gen_split <- function(data, train_start, val_start, test_start) {
  starts <- list(train_start, val_start, test_start)
  valid_start <- function(x) {
    is.numeric(x) && length(x) == 1L && !is.na(x) &&
      is.finite(x) && x == floor(x) && x >= 1 && x <= 9
  }
  if (!all(vapply(starts, valid_start, logical(1)))) {
    stop("Os inícios devem ser números inteiros de 1 a 9.")
  }
  if (!(train_start < val_start && val_start < test_start)) {
    stop("Use train_start < val_start < test_start.")
  }
  if (!is.data.frame(data) || !"Generation" %in% names(data)) {
    stop("data deve ser um data frame com a coluna Generation.")
  }

  generations <- paste0("generation-", c("i", "ii", "iii", "iv", "v", "vi", "vii", "viii", "ix"))
  generation_id <- match(as.character(data$Generation), generations)
  if (anyNA(generation_id)) {
    stop("Generation contém valores ausentes ou diferentes de generation-i a generation-ix.")
  }

  splits <- list(
    train = data[generation_id >= train_start & generation_id < val_start, , drop = FALSE],
    val = data[generation_id >= val_start & generation_id < test_start, , drop = FALSE],
    test = data[generation_id >= test_start, , drop = FALSE]
  )
  if (any(vapply(splits, nrow, integer(1)) == 0L)) {
    stop("Os limites escolhidos deixam pelo menos uma partição vazia.")
  }
  return(splits)
}

# Padroniza as colunas numéricas (exceto Typing) por Z-score: (x - média) / desvio.
# Calcula os parâmetros apenas no treino e os aplica aos três conjuntos.
# Colunas constantes no treino usam divisor 1; valores NA são preservados.
# Retorna train, val, test e params, com as médias e os divisores utilizados.
normalize <- function(train, val, test) {
  datasets <- list(train = train, val = val, test = test)
  if (!all(vapply(datasets, is.data.frame, logical(1)))) {
    stop("train, val e test devem ser data frames.")
  }
  columns <- setdiff(names(train)[vapply(train, is.numeric, logical(1))], "Typing")
  if (length(columns) == 0L || nrow(train) < 2L) {
    stop("O treino deve conter colunas numéricas e pelo menos duas linhas.")
  }
  for (dataset in datasets) {
    if (!all(columns %in% names(dataset)) ||
        !all(vapply(dataset[columns], is.numeric, logical(1)))) {
      stop("Os três conjuntos devem conter as mesmas colunas numéricas do treino.")
    }
  }

  centers <- vapply(train[columns], mean, numeric(1), na.rm = TRUE)
  scales <- vapply(train[columns], sd, numeric(1), na.rm = TRUE)
  if (any(!is.finite(centers)) || any(!is.finite(scales))) {
    stop("Cada coluna numérica do treino deve ter pelo menos dois valores válidos e desvio finito.")
  }
  scales[scales == 0] <- 1

  normalized <- lapply(datasets, function(dataset) {
    for (column in columns) {
      dataset[[column]] <- (dataset[[column]] - centers[[column]]) / scales[[column]]
    }
    dataset
  })
  normalized$params <- data.frame(
    Variable = columns, Mean = unname(centers), Scale = unname(scales)
  )
  return(normalized)
}
