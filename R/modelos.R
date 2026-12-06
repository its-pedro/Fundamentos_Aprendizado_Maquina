if (!requireNamespace("xgboost", quietly = TRUE)) install.packages("xgboost")
if (!requireNamespace("ranger", quietly = TRUE)) install.packages("ranger")
if (!requireNamespace("adabag", quietly = TRUE)) install.packages("adabag")
if (!requireNamespace("rpart", quietly = TRUE)) install.packages("rpart")

# Retorna acurácia do alvo, acurácia de qualquer tipo, F1/recall macro e matriz.
# F1, recall e matriz usam apenas actual (tipo primário no fluxo principal).
# Classes sem exemplos reais nem previsões não entram na média do F1.
# Recall macro considera apenas classes com exemplos reais no conjunto avaliado.
classification_metrics <- function(actual, predicted, secondary = NULL, primary = NULL) {
  if (length(actual) == 0L || length(actual) != length(predicted) ||
      anyNA(actual) || anyNA(predicted)) {
    stop("Os alvos e as previsões devem ter o mesmo tamanho, sem NA.")
  }
  classes <- sort(unique(c(as.character(actual), as.character(predicted))))
  confusion <- table(
    Real = factor(actual, levels = classes),
    Previsto = factor(predicted, levels = classes)
  )
  tp <- diag(confusion)
  # 2 TP / (2 TP + FP + FN); equivale a 2 TP / (total real + total previsto).
  f1 <- 2 * tp / (rowSums(confusion) + colSums(confusion))
  support <- rowSums(confusion)
  recall <- tp[support > 0] / support[support > 0]
  # Métrica complementar: uma única previsão pode acertar qualquer tipo válido.
  # Não modifica a matriz, F1, recall ou a métrica usada na seleção dos modelos.
  if (is.null(primary)) primary <- actual
  if (is.null(secondary)) secondary <- rep(NA_character_, length(actual))
  if (length(primary) != length(actual) || length(secondary) != length(actual) || anyNA(primary)) {
    stop("Os tipos auxiliares devem corresponder às linhas avaliadas, com primário sem NA.")
  }
  correct_any <- as.character(predicted) == as.character(primary) |
    (!is.na(secondary) & as.character(secondary) != "" &
       as.character(predicted) == as.character(secondary))
  list(
    accuracy = sum(tp) / sum(confusion),
    accuracy_any_type = mean(correct_any),
    f1_macro = mean(f1),
    recall_macro = mean(recall),
    confusion_matrix = confusion
  )
}

# Exibe as métricas de um resultado com o campo metrics, identificando modelo
# e conjunto. Retorna a tabela invisivelmente para permitir reunir comparações.
print_model_metrics <- function(result, model_name, dataset_name) {
  summary <- data.frame(
    Modelo = model_name,
    Conjunto = dataset_name,
    Accuracy_primary = result$metrics$accuracy,
    Accuracy_any_type = result$metrics$accuracy_any_type,
    F1_macro = result$metrics$f1_macro,
    Recall_macro = result$metrics$recall_macro
  )
  print(summary, row.names = FALSE)
  invisible(summary)
}

# Reúne uma lista nomeada de resultados finais em uma tabela e salva CSV e PNG.
# O CSV mantém a precisão original; a imagem apresenta quatro casas decimais.
# Retorna a tabela invisivelmente, com uma linha por modelo.
save_model_metrics <- function(results, dataset_name = "Teste", output_path = OUTPUT_PATH) {
  if (!is.character(dataset_name) || length(dataset_name) != 1L ||
      is.na(dataset_name) || !nzchar(dataset_name)) {
    stop("dataset_name deve ser o nome do conjunto avaliado.")
  }
  if (!is.list(results) || length(results) == 0L || is.null(names(results)) ||
      anyNA(names(results)) || any(names(results) == "")) {
    stop("results deve ser uma lista nomeada de resultados dos modelos.")
  }
  metrics <- c("accuracy", "accuracy_any_type", "f1_macro", "recall_macro")
  values <- lapply(results, function(result) {
    vapply(metrics, function(metric) {
      value <- result$metrics[[metric]]
      if (!is.numeric(value) || length(value) != 1L || !is.finite(value)) {
        stop("Métrica ausente ou inválida: ", metric)
      }
      value
    }, numeric(1))
  })
  values <- do.call(rbind, values)
  summary <- data.frame(
    Modelo = names(results), Conjunto = dataset_name,
    Accuracy_primary = unname(values[, "accuracy"]),
    Accuracy_any_type = unname(values[, "accuracy_any_type"]),
    F1_macro = unname(values[, "f1_macro"]),
    Recall_macro = unname(values[, "recall_macro"])
  )
  create_output_dir(output_path)
  # Preserva os nomes finais do teste e separa arquivos dos demais conjuntos.
  dataset_id <- if (dataset_name == "Teste") "final" else
    gsub("[^a-z0-9_-]", "_", tolower(dataset_name))
  stem <- paste0("model_metrics_", dataset_id)
  utils::write.csv(summary, file.path(output_path, paste0(stem, ".csv")), row.names = FALSE)
  display <- summary
  display[3:ncol(display)] <- lapply(display[3:ncol(display)], function(x) sprintf("%.4f", x))
  save_typing_table(display, output_path, filename = paste0(stem, ".png"))
  print(summary, row.names = FALSE)
  invisible(summary)
}

# Salva a matriz de confusão como heatmap de contagens absolutas.
# Linhas representam o tipo real e colunas o previsto; retorna o caminho do PNG.
save_confusion_heatmap <- function(result, model_name, model_id,
                                    dataset_name = "Teste", output_path = OUTPUT_PATH) {
  confusion <- as.matrix(result$metrics$confusion_matrix)
  if (!is.numeric(confusion) || length(dim(confusion)) != 2L ||
      any(dim(confusion) == 0L) || any(!is.finite(confusion)) ||
      any(confusion < 0) || is.null(rownames(confusion)) || is.null(colnames(confusion))) {
    stop("O resultado deve conter uma matriz de confusão numérica com nomes nas linhas e colunas.")
  }
  if (!is.character(model_id) || length(model_id) != 1L || is.na(model_id) ||
      !grepl("^[A-Za-z0-9_-]+$", model_id)) {
    stop("model_id deve conter apenas letras, números, hífen ou sublinhado.")
  }
  create_output_dir(output_path)
  dataset_id <- gsub("[^a-z0-9_-]", "_", tolower(dataset_name))
  filename <- file.path(output_path, paste0("confusion_", model_id, "_", dataset_id, ".png"))
  rows <- nrow(confusion)
  cols <- ncol(confusion)
  maximum <- max(1, confusion)
  colors <- grDevices::colorRampPalette(c("#FFFFFF", "#08306B"))(100)
  grDevices::png(filename, width = 2200, height = 1900, res = 180)
  on.exit(grDevices::dev.off(), add = TRUE)
  graphics::layout(matrix(1:2, nrow = 1), widths = c(6, 1))
  graphics::par(mar = c(8, 8, 4, 1))
  graphics::image(
    x = seq_len(cols), y = seq_len(rows), z = t(confusion[rows:1, , drop = FALSE]),
    col = colors, zlim = c(0, maximum), axes = FALSE, xlab = "", ylab = "",
    main = paste("Matriz de confusao -", model_name, "-", dataset_name)
  )
  graphics::axis(1, at = seq_len(cols), labels = colnames(confusion), las = 2, cex.axis = 0.8)
  graphics::axis(2, at = seq_len(rows), labels = rev(rownames(confusion)), las = 2, cex.axis = 0.8)
  graphics::mtext("Tipo previsto", side = 1, line = 6)
  graphics::mtext("Tipo real", side = 2, line = 6)
  for (i in seq_len(rows)) {
    for (j in seq_len(cols)) {
      graphics::text(j, rows - i + 1L, labels = confusion[i, j],
                     col = if (confusion[i, j] > maximum / 2) "white" else "black",
                     cex = min(1, 12 / max(rows, cols)))
    }
  }
  graphics::par(mar = c(8, 1, 4, 4))
  levels <- seq(0, maximum, length.out = 100)
  graphics::image(x = 1, y = levels, z = matrix(levels, nrow = 1),
                  col = colors, zlim = c(0, maximum), axes = FALSE, xlab = "", ylab = "")
  ticks <- pretty(c(0, maximum))
  ticks <- ticks[ticks >= 0 & ticks <= maximum & ticks == floor(ticks)]
  graphics::axis(4, at = ticks, labels = ticks, las = 1)
  graphics::mtext("Contagem", side = 3, line = 1, cex = 0.8)
  invisible(filename)
}

# Matrizes binárias por tipo: presença real (primário OU secundário) versus a
# única classe prevista. Cada matriz tem linhas/colunas Ausente, Presente.
any_type_confusion <- function(actual, predicted, secondary = NULL, classes = NULL) {
  if (length(actual) == 0L || length(actual) != length(predicted) ||
      anyNA(actual) || anyNA(predicted)) stop("Alvos e previsões devem corresponder e não ter NA.")
  if (is.null(secondary)) secondary <- rep(NA_character_, length(actual))
  if (length(secondary) != length(actual)) stop("secondary deve corresponder às linhas avaliadas.")
  classes <- sort(unique(c(as.character(classes), as.character(actual),
                           as.character(predicted), as.character(secondary))))
  classes <- classes[!is.na(classes) & classes != ""]
  matrices <- setNames(lapply(classes, function(class) {
    real <- actual == class | (!is.na(secondary) & secondary == class)
    pred <- predicted == class
    table(Real = factor(real, levels = c(FALSE, TRUE), labels = c("Ausente", "Presente")),
          Previsto = factor(pred, levels = c(FALSE, TRUE), labels = c("Ausente", "Presente")))
  }), classes)
  counts <- do.call(rbind, lapply(classes, function(class) {
    m <- matrices[[class]]
    data.frame(Typing = class, TN = m[1, 1], FP = m[1, 2], FN = m[2, 1], TP = m[2, 2])
  }))
  rownames(counts) <- NULL
  list(matrices = matrices, counts = counts)
}

# Salva um painel de matrizes 2x2 e um CSV de TP/FP/FN/TN por tipo.
# Não converte o modelo em multirrótulo: a saída continua sendo uma única classe.
save_any_type_confusion <- function(result, actual, secondary, model_name, model_id,
                                     dataset_name = "Teste", output_path = OUTPUT_PATH) {
  if (!is.character(model_id) || length(model_id) != 1L || is.na(model_id) ||
      !grepl("^[A-Za-z0-9_-]+$", model_id)) stop("model_id inválido.")
  out <- any_type_confusion(actual, result$predictions, secondary, result$classes)
  create_output_dir(output_path)
  dataset_id <- gsub("[^a-z0-9_-]", "_", tolower(dataset_name))
  stem <- paste0("confusion_", model_id, "_", dataset_id, "_any_type")
  png_path <- file.path(output_path, paste0(stem, ".png"))
  csv_path <- file.path(output_path, paste0(stem, ".csv"))
  utils::write.csv(out$counts, csv_path, row.names = FALSE)
  n <- length(out$matrices)
  ncols <- min(4L, n)
  nrows <- ceiling(n / ncols)
  grDevices::png(png_path, width = max(1000, 500 * ncols),
                 height = max(700, 400 * nrows + 180), res = 150)
  on.exit(grDevices::dev.off(), add = TRUE)
  graphics::par(mfrow = c(nrows, ncols), mar = c(4, 4, 2, 1), oma = c(0, 0, 4, 0))
  palette <- grDevices::colorRampPalette(c("white", "#08306B"))(100)
  maximum <- max(1, unlist(out$matrices))
  for (class in names(out$matrices)) {
    m <- out$matrices[[class]]
    graphics::image(1:2, 1:2, t(m[2:1, ]), col = palette, zlim = c(0, maximum),
                    axes = FALSE, xlab = "Previsto", ylab = "Real", main = class)
    graphics::axis(1, at = 1:2, labels = c("Ausente", "Presente"), cex.axis = 0.8)
    graphics::axis(2, at = 1:2, labels = c("Presente", "Ausente"), las = 2, cex.axis = 0.8)
    for (i in 1:2) for (j in 1:2) {
      cell <- paste0(c("TN", "FN", "FP", "TP")[(j - 1L) * 2L + i], " = ", m[i, j])
      graphics::text(j, 3 - i, cell, cex = 0.85,
                     col = if (m[i, j] > maximum / 2) "white" else "black")
    }
  }
  graphics::mtext(paste("Pertencimento ao tipo (primario ou secundario) -", model_name,
                        "-", dataset_name), outer = TRUE, side = 3, line = 1, cex = 1)
  out$files <- c(png = png_path, csv = csv_path)
  invisible(out)
}

# Calcula ROC one-vs-rest por classe a partir de probabilidades nomeadas.
# Se secondary for informado, positivo significa pertencer a qualquer um dos tipos.
# Empates usam o mesmo limiar; a AUC usa integração trapezoidal.
# Classes sem positivos ou negativos recebem AUC = NA e não geram curva.
classification_roc <- function(actual, probabilities, secondary = NULL) {
  if (is.null(secondary)) secondary <- rep(NA_character_, length(actual))
  if (length(secondary) != length(actual)) stop("secondary deve corresponder às linhas de actual.")
  probabilities <- as.matrix(probabilities)
  classes <- colnames(probabilities)
  if (!is.numeric(probabilities) || nrow(probabilities) != length(actual) ||
      length(actual) == 0L || anyNA(actual) || is.null(classes) ||
      anyNA(classes) || any(classes == "") || anyDuplicated(classes) ||
      !all(as.character(actual) %in% classes) ||
      any(!is.finite(probabilities)) || any(probabilities < 0 | probabilities > 1) ||
      any(abs(rowSums(probabilities) - 1) > 1e-5)) {
    stop("Forneça alvos válidos e uma matriz de probabilidades com uma coluna nomeada por classe e soma 1 por linha.")
  }
  curves <- setNames(vector("list", length(classes)), classes)
  auc_table <- data.frame(Typing = classes, Positives = 0L, Negatives = 0L,
                          AUC = NA_real_, Status = "ok")
  for (i in seq_along(classes)) {
    positive <- as.character(actual) == classes[i] |
      (!is.na(secondary) & as.character(secondary) == classes[i])
    n_positive <- sum(positive)
    n_negative <- length(actual) - n_positive
    auc_table$Positives[i] <- n_positive
    auc_table$Negatives[i] <- n_negative
    if (n_positive == 0L || n_negative == 0L) {
      auc_table$Status[i] <- "sem positivos ou negativos"
      next
    }
    scores <- probabilities[, i]
    order_id <- order(scores, decreasing = TRUE)
    sorted_positive <- positive[order_id]
    # Avalia apenas o fim de cada grupo de probabilidades empatadas.
    endpoints <- cumsum(rle(scores[order_id])$lengths)
    tpr <- c(0, cumsum(sorted_positive)[endpoints] / n_positive)
    fpr <- c(0, cumsum(!sorted_positive)[endpoints] / n_negative)
    curves[[i]] <- data.frame(FPR = fpr, TPR = tpr)
    auc_table$AUC[i] <- sum(diff(fpr) * (head(tpr, -1) + tail(tpr, -1)) / 2)
  }
  missing_classes <- setdiff(as.character(secondary[!is.na(secondary) & secondary != ""]), classes)
  for (class in missing_classes) {
    n_positive <- sum(as.character(actual) == class | (!is.na(secondary) & secondary == class))
    auc_table <- rbind(auc_table, data.frame(
      Typing = class, Positives = n_positive, Negatives = length(actual) - n_positive,
      AUC = NA_real_, Status = "sem escore do modelo"
    ))
    curves <- c(curves, setNames(list(NULL), class))
  }
  valid_auc <- auc_table$AUC[!is.na(auc_table$AUC)]
  list(curves = curves, auc_table = auc_table,
       auc_macro = if (length(valid_auc)) mean(valid_auc) else NA_real_)
}

# Salva ROC por tipo (one-vs-rest) em um PNG e AUCs em CSV, sem pacotes extras.
# Recebe result do modelo e os alvos na mesma ordem das previsões.
# model_id identifica os arquivos; model_name e dataset_name identificam a figura.
# Retorna curvas, tabela de AUCs, AUC macro das classes válidas e caminhos.
save_model_roc <- function(result, actual, model_name, model_id,
                            dataset_name = "Teste", output_path = OUTPUT_PATH,
                            secondary = NULL) {
  if (!is.character(model_id) || length(model_id) != 1L || is.na(model_id) ||
      !grepl("^[A-Za-z0-9_-]+$", model_id)) {
    stop("model_id deve conter apenas letras, números, hífen ou sublinhado.")
  }
  roc <- classification_roc(actual, result$probabilities, secondary)
  create_output_dir(output_path)
  dataset_id <- gsub("[^a-z0-9_-]", "_", tolower(dataset_name))
  stem <- paste(model_id, dataset_id, sep = "_")
  if (!is.null(secondary)) stem <- paste0(stem, "_any_type")
  png_path <- file.path(output_path, paste0("roc_", stem, ".png"))
  csv_path <- file.path(output_path, paste0("auc_", stem, ".csv"))
  utils::write.csv(roc$auc_table, csv_path, row.names = FALSE)

  grDevices::png(png_path, width = 2200, height = 1400, res = 180)
  on.exit(grDevices::dev.off(), add = TRUE)
  graphics::par(mar = c(5, 5, 4, 17))
  graphics::plot(c(0, 1), c(0, 1), type = "n", xlim = c(0, 1), ylim = c(0, 1),
                 xaxs = "i", yaxs = "i", xlab = "Taxa de falsos positivos",
                 ylab = "Recall (taxa de verdadeiros positivos)",
                 main = paste("ROC -", model_name, "-", dataset_name,
                              if (is.null(secondary)) "(primario)" else "(ambos os tipos)"))
  graphics::grid()
  graphics::abline(a = 0, b = 1, lty = 2, col = "gray60")
  valid <- which(!is.na(roc$auc_table$AUC))
  paired <- grDevices::palette.colors(12L, palette = "Paired")
  # Interpola a paleta para comportar mais de 12 tipos sem repetir cores.
  colors <- grDevices::colorRampPalette(paired)(max(1L, length(valid)))
  for (j in seq_along(valid)) {
    curve <- roc$curves[[valid[j]]]
    graphics::lines(curve$FPR, curve$TPR, col = colors[j], lwd = 2)
  }
  if (length(valid)) {
    graphics::legend(x = 1.04, y = 1, xjust = 0, yjust = 1,
                     xpd = NA, bty = "n", cex = 0.75,
                     legend = sprintf("%s (AUC %.3f)", roc$auc_table$Typing[valid],
                                      roc$auc_table$AUC[valid]),
                     col = colors[seq_along(valid)], lwd = 2)
  }
  graphics::mtext(sprintf("AUC macro (classes validas): %.3f", roc$auc_macro), side = 3, cex = 0.8)
  skipped <- roc$auc_table$Typing[is.na(roc$auc_table$AUC)]
  if (length(skipped)) message("ROC indisponível para: ", paste(skipped, collapse = ", "))
  roc$files <- c(png = png_path, csv = csv_path)
  invisible(roc)
}

# Calcula pesos N / (K * frequência) apenas para classes presentes em y.
# Retorna um vetor nomeado; níveis sem observações não geram pesos infinitos.
class_weights <- function(y) {
  if (length(y) == 0L || anyNA(y)) {
    stop("O alvo deve conter observações e não pode ter NA.")
  }
  counts <- table(droplevels(factor(y)))
  weights <- sum(counts) / (length(counts) * counts)
  setNames(as.numeric(weights), names(counts))
}

##############################################################
#                       RANDOM FOREST
##############################################################

# Treina Random Forest com ranger apenas em train e avalia em val.
# Com use_class_weights = TRUE, pondera pela frequência inversa em train.
# Recebe atributos numéricos e Typing; n_tree é o número de árvores, mtry é o
# número de atributos candidatos por divisão e min_node_size controla o tamanho
# mínimo do nó para tentar uma divisão (não o tamanho mínimo das folhas).
# Retorna modelo, previsões de validação, métricas, classes e hiperparâmetros.
random_forest <- function(train, val, n_tree = 500L, mtry = NULL,
                          min_node_size = 1L, seed = 67L, use_class_weights = TRUE) {
  if (!is.logical(use_class_weights) || length(use_class_weights) != 1L || is.na(use_class_weights)) {
    stop("use_class_weights deve ser TRUE ou FALSE.")
  }
  if (!is.data.frame(train) || !is.data.frame(val) ||
      !"Typing" %in% names(train) || !"Typing" %in% names(val) ||
      nrow(train) == 0L || nrow(val) == 0L) {
    stop("train e val devem ser data frames não vazios com o alvo Typing.")
  }
  predictors <- setdiff(names(train), c("Typing", "Primary.Type", "Secondary.Type"))
  if (length(predictors) == 0L || !all(predictors %in% names(val)) ||
      !all(vapply(train[predictors], is.numeric, logical(1))) ||
      !all(vapply(val[predictors], is.numeric, logical(1)))) {
    stop("Selecione os mesmos atributos numéricos em train e val antes de treinar.")
  }
  valid_integer <- function(x) {
    is.numeric(x) && length(x) == 1L && is.finite(x) && x >= 1 && x == floor(x)
  }
  if (is.null(mtry)) mtry <- max(1L, floor(sqrt(length(predictors))))
  if (!valid_integer(n_tree) || !valid_integer(mtry) ||
      mtry > length(predictors) || !valid_integer(min_node_size)) {
    stop("n_tree e min_node_size devem ser inteiros positivos; mtry deve estar entre 1 e o número de atributos.")
  }
  if (!is.numeric(seed) || length(seed) != 1L || !is.finite(seed) ||
      seed < 1 || seed > .Machine$integer.max || seed != floor(seed)) {
    stop("seed deve ser um inteiro positivo válido para set.seed.")
  }
  if (anyNA(train$Typing) || anyNA(val$Typing)) {
    stop("Typing não pode conter valores ausentes.")
  }
  classes <- sort(unique(as.character(train$Typing)))
  if (length(classes) < 2L) stop("O treino deve conter pelo menos duas classes.")
  unseen <- setdiff(as.character(val$Typing), classes)
  if (length(unseen) > 0L) {
    stop("Tipos da validação sem exemplos no treino: ", paste(unseen, collapse = ", "))
  }
  if (any(!is.finite(as.matrix(train[predictors]))) ||
      any(!is.finite(as.matrix(val[predictors])))) {
    stop("Os atributos devem ser finitos, sem NA, NaN ou Inf.")
  }

  weights <- if (use_class_weights) class_weights(train$Typing) else setNames(rep(1, length(classes)), classes)
  set.seed(seed)
  model <- ranger::ranger(
    x = train[predictors], y = factor(train$Typing, levels = classes),
    num.trees = n_tree, mtry = mtry, min.node.size = min_node_size,
    probability = TRUE, splitrule = "gini", write.forest = TRUE,
    class.weights = unname(weights[classes]),
    seed = seed, num.threads = 1L
  )
  probabilities <- predict(
    model, data = val[predictors], seed = seed, num.threads = 1L
  )$predictions
  probabilities <- as.matrix(probabilities)[, classes, drop = FALSE]
  predictions <- factor(classes[max.col(probabilities, ties.method = "first")], levels = classes)
  list(
    model = model,
    predictions = predictions,
    probabilities = probabilities,
    metrics = classification_metrics(val$Typing, predictions, val$Secondary.Type, val$Primary.Type),
    classes = classes,
    predictors = predictors,
    class_weights = weights[classes],
    hyperparameters = list(n_tree = n_tree, mtry = mtry,
                           min_node_size = min_node_size, seed = seed,
                           use_class_weights = use_class_weights)
  )
}

# Busca aleatória de mtry e min_node_size, mantendo n_tree árvores por tentativa.
# Sorteia combinações sem repetição; se n_trials exceder o espaço, testa todas.
# Usa só treino/validação e escolhe por F1 macro, com acurácia como desempate.
# Retorna best_result, best_trial e results ordenada da melhor para a pior.
random_search_rf <- function(train, val, n_trials = 20L, n_tree = 500L,
                             mtry_values = NULL, min_node_sizes = c(1L, 3L, 5L, 10L),
                             seed = 67L, use_class_weights = TRUE) {
  if (!is.logical(use_class_weights) || length(use_class_weights) != 1L || is.na(use_class_weights)) {
    stop("use_class_weights deve ser TRUE ou FALSE.")
  }
  positive_integers <- function(x) {
    is.numeric(x) && length(x) > 0L &&
      all(is.finite(x)) && all(x >= 1 & x == floor(x))
  }
  if (!positive_integers(n_trials) || length(n_trials) != 1L ||
      !positive_integers(n_tree) || length(n_tree) != 1L) {
    stop("n_trials e n_tree devem ser inteiros positivos.")
  }
  if (!positive_integers(seed) || length(seed) != 1L || seed > .Machine$integer.max) {
    stop("seed deve ser um inteiro positivo válido para set.seed.")
  }
  if (!is.data.frame(train) || !"Typing" %in% names(train)) {
    stop("train deve ser um data frame com o alvo Typing.")
  }
  n_predictors <- length(setdiff(names(train), c("Typing", "Primary.Type", "Secondary.Type")))
  if (n_predictors == 0L) stop("O treino deve conter atributos preditores.")
  if (is.null(mtry_values)) mtry_values <- seq_len(n_predictors)
  if (!positive_integers(mtry_values) || any(mtry_values > n_predictors)) {
    stop("mtry_values deve conter inteiros de 1 ao número de atributos.")
  }
  if (!positive_integers(min_node_sizes)) {
    stop("min_node_sizes deve conter inteiros positivos.")
  }
  space <- expand.grid(
    mtry = unique(mtry_values), min_node_size = unique(min_node_sizes)
  )
  n_selected <- min(n_trials, nrow(space))
  if (n_selected < n_trials) {
    message("O espaço contém ", n_selected, " combinações; todas serão avaliadas.")
  }
  # Sorteia antes do treinamento, pois random_forest redefine a semente.
  set.seed(seed)
  candidates <- space[sample.int(nrow(space), n_selected, replace = FALSE), , drop = FALSE]
  candidates$trial <- seq_len(n_selected)
  results <- vector("list", n_selected)
  best_result <- NULL
  best_trial <- NULL
  for (i in seq_len(n_selected)) {
    result <- random_forest(
      train, val, n_tree = n_tree, mtry = candidates$mtry[i],
      min_node_size = candidates$min_node_size[i], seed = seed,
      use_class_weights = use_class_weights
    )
    results[[i]] <- data.frame(
      trial = i, n_tree = n_tree, mtry = candidates$mtry[i],
      min_node_size = candidates$min_node_size[i],
      use_class_weights = use_class_weights,
      accuracy = result$metrics$accuracy, accuracy_any_type = result$metrics$accuracy_any_type,
      f1_macro = result$metrics$f1_macro,
      recall_macro = result$metrics$recall_macro
    )
    if (is.null(best_result) || result$metrics$f1_macro > best_result$metrics$f1_macro ||
        (result$metrics$f1_macro == best_result$metrics$f1_macro &&
         result$metrics$accuracy > best_result$metrics$accuracy)) {
      best_result <- result
      best_trial <- i
    }
    message(sprintf("Random Forest - Tentativa %d/%d: mtry=%d, min_node_size=%d, F1 macro=%.4f",
                    i, n_selected, candidates$mtry[i], candidates$min_node_size[i],
                    result$metrics$f1_macro))
  }
  results <- do.call(rbind, results)
  results <- results[order(-results$f1_macro, -results$accuracy, results$trial), ]
  rownames(results) <- NULL
  list(best_result = best_result, best_trial = best_trial, results = results)
}

# Reajusta Random Forest em treino + validação e avalia no teste.
# Recebe dados antes da normalização e best_result de random_search_rf.
# Usa os hiperparâmetros já escolhidos, sem fazer nova busca no teste.
# Retorna modelo, previsões, métricas e parâmetros da normalização final.
test_random_forest <- function(train, val, test, best_result, seed = 67L) {
  combined <- rbind(train, val)
  final_data <- normalize(combined, test[0, , drop = FALSE], test)
  result <- random_forest(
    final_data$train, final_data$test,
    n_tree = best_result$hyperparameters$n_tree,
    mtry = best_result$hyperparameters$mtry,
    min_node_size = best_result$hyperparameters$min_node_size,
    seed = seed, use_class_weights = best_result$hyperparameters$use_class_weights
  )
  result$normalization_params <- final_data$params
  result
}

##############################################################
#                     GRADIENT BOOSTING
##############################################################

# Treina XGBoost multiclasse apenas em train e avalia uma configuração em val.
# Recebe apenas os atributos numéricos selecionados e o alvo Typing.
# Retorna modelo, previsões, métricas, classes, preditores e hiperparâmetros.
# O conjunto de teste não participa desta função.
gradient_boosting <- function(train, val, n_tree = 500L, depth = 3L,
                              lr = 0.05, seed = 67L, early_stopping_rounds = NULL,
                              use_class_weights = TRUE) {
  if (!is.logical(use_class_weights) || length(use_class_weights) != 1L || is.na(use_class_weights)) {
    stop("use_class_weights deve ser TRUE ou FALSE.")
  }
  if (!is.data.frame(train) || !is.data.frame(val) ||
      !"Typing" %in% names(train) || !"Typing" %in% names(val) ||
      nrow(train) == 0L || nrow(val) == 0L) {
    stop("train e val devem ser data frames não vazios com o alvo Typing.")
  }
  valid_integer <- function(x) {
    is.numeric(x) && length(x) == 1L && is.finite(x) && x >= 1 && x == floor(x)
  }
  if (!valid_integer(n_tree) || !valid_integer(depth) ||
      !is.numeric(lr) || length(lr) != 1L || !is.finite(lr) || lr <= 0 || lr > 1) {
    stop("n_tree e depth devem ser inteiros positivos; lr deve estar entre 0 e 1.")
  }
  if (!is.null(early_stopping_rounds) && !valid_integer(early_stopping_rounds)) {
    stop("early_stopping_rounds deve ser NULL ou um inteiro positivo.")
  }
  predictors <- setdiff(names(train), c("Typing", "Primary.Type", "Secondary.Type"))
  if (length(predictors) == 0L || !all(predictors %in% names(val)) ||
      !all(vapply(train[predictors], is.numeric, logical(1))) ||
      !all(vapply(val[predictors], is.numeric, logical(1)))) {
    stop("Selecione os mesmos atributos numéricos em train e val antes de treinar.")
  }
  if (anyNA(train$Typing) || anyNA(val$Typing)) {
    stop("Typing não pode conter valores ausentes.")
  }
  classes <- sort(unique(as.character(train$Typing)))
  if (length(classes) < 2L) stop("O treino deve conter pelo menos duas classes.")
  unseen <- setdiff(as.character(val$Typing), classes)
  if (length(unseen) > 0L) {
    stop("Tipos da validação sem exemplos no treino: ", paste(unseen, collapse = ", "))
  }
  x_train <- as.matrix(train[predictors])
  x_val <- as.matrix(val[predictors])
  if (any(is.infinite(x_train)) || any(is.infinite(x_val))) {
    stop("Os atributos não podem conter valores infinitos.")
  }
  # A interface de baixo nível do XGBoost espera classes de 0 a K - 1.
  y_train <- match(as.character(train$Typing), classes) - 1L
  # Pesos calculados somente no treino; validação e métricas não são ponderadas.
  weights <- if (use_class_weights) class_weights(train$Typing) else setNames(rep(1, length(classes)), classes)
  sample_weights <- unname(weights[as.character(train$Typing)])
  dtrain <- xgboost::xgb.DMatrix(x_train, label = y_train, weight = sample_weights)
  dval <- xgboost::xgb.DMatrix(
    x_val, label = match(as.character(val$Typing), classes) - 1L
  )
  # Early stopping minimiza a log-loss da validação. Preserva o histórico para
  # escolher a rodada sem depender do campo best_iteration do pacote.
  # XGBoost 1.x usa cb.early.stop/watchlist; versões recentes usam
  # xgb.cb.early.stop/evals. Detecta a interface instalada em vez de presumir.
  callback_name <- if ("xgb.cb.early.stop" %in% getNamespaceExports("xgboost")) {
    "xgb.cb.early.stop"
  } else {
    "cb.early.stop"
  }
  callbacks <- if (is.null(early_stopping_rounds)) list() else list(
    getExportedValue("xgboost", callback_name)(
      stopping_rounds = early_stopping_rounds,
      maximize = FALSE, verbose = FALSE, save_best = FALSE
    )
  )
  set.seed(seed)
  train_args <- list(
    params = list(
      booster = "gbtree", objective = "multi:softprob",
      num_class = length(classes), max_depth = depth, eta = lr,
      seed = seed, nthread = 1L, eval_metric = "mlogloss"
    ),
    data = dtrain, nrounds = n_tree, verbose = 0, callbacks = callbacks
  )
  eval_arg <- if ("evals" %in% names(formals(xgboost::xgb.train))) "evals" else "watchlist"
  # Com rodadas fixas não monitora o conjunto avaliado durante o treinamento.
  train_args[[eval_arg]] <- if (is.null(early_stopping_rounds)) list() else list(val = dval)
  model <- do.call(xgboost::xgb.train, train_args)
  evaluation_log <- attr(model, "evaluation_log")
  if (is.null(evaluation_log)) {
    evaluation_log <- tryCatch(model[["evaluation_log"]], error = function(e) NULL)
  }
  best_iteration <- if (is.null(early_stopping_rounds)) n_tree else {
    metric_name <- names(evaluation_log)[
      gsub("-", "_", names(evaluation_log), fixed = TRUE) == "val_mlogloss"
    ]
    if (length(metric_name) != 1L ||
        !any(is.finite(evaluation_log[[metric_name]]))) {
      stop("Histórico val_mlogloss ausente ou inválido no XGBoost. Campos disponíveis: ",
           paste(names(evaluation_log), collapse = ", "))
    }
    losses <- evaluation_log[[metric_name]]
    losses[!is.finite(losses)] <- Inf
    as.integer(which.min(losses))
  }
  if (!is.null(early_stopping_rounds)) {
    # Reajusta só no treino com o número escolhido de rodadas. Isso evita
    # diferenças de índices e de seleção automática de árvores entre versões.
    train_args$nrounds <- best_iteration
    train_args$callbacks <- list()
    train_args[[eval_arg]] <- list()
    set.seed(seed)
    model <- do.call(xgboost::xgb.train, train_args)
  }
  probabilities <- predict(model, dval)
  # Versões antigas podem retornar um vetor por linha; as atuais usam matriz.
  if (is.null(dim(probabilities))) {
    probabilities <- matrix(probabilities, ncol = length(classes), byrow = TRUE)
  }
  probabilities <- as.matrix(probabilities)
  stopifnot(nrow(probabilities) == nrow(val), ncol(probabilities) == length(classes))
  colnames(probabilities) <- classes
  predictions <- factor(classes[max.col(probabilities, ties.method = "first")], levels = classes)

  list(
    model = model,
    predictions = predictions,
    probabilities = probabilities,
    metrics = classification_metrics(val$Typing, predictions, val$Secondary.Type, val$Primary.Type),
    classes = classes,
    predictors = predictors,
    best_iteration = best_iteration,
    evaluation_log = evaluation_log,
    class_weights = weights[classes],
    hyperparameters = list(n_tree = n_tree, depth = depth, lr = lr, seed = seed,
                           early_stopping_rounds = early_stopping_rounds,
                           use_class_weights = use_class_weights)
  )
}

# Reajusta a configuração selecionada em treino + validação e avalia no teste.
# Recebe os três conjuntos ANTES da normalização e best_result da busca.
# Recalcula a normalização no conjunto combinado; nunca escolhe rodadas pelo teste.
# Retorna o resultado final, incluindo modelo, métricas e parâmetros de normalização.
test_gradient_boosting <- function(train, val, test, best_result, seed = 67L) {
  combined <- rbind(train, val)
  final_data <- normalize(combined, test[0, , drop = FALSE], test)
  result <- gradient_boosting(
    final_data$train, final_data$test,
    n_tree = best_result$best_iteration,
    depth = best_result$hyperparameters$depth,
    lr = best_result$hyperparameters$lr,
    seed = seed, early_stopping_rounds = NULL,
    use_class_weights = best_result$hyperparameters$use_class_weights
  )
  result$normalization_params <- final_data$params
  result
}

# Sorteia configurações e escolhe o maior F1 macro de validação.
# Sorteia lr na escala logarítmica; n_tree é o limite de rodadas de cada tentativa.
# Early stopping usa log-loss; o ranking entre modelos usa F1 macro e acurácia.
# Retorna best_result (modelo incluído) e results, ordenada da melhor para a pior.
random_search_gb <- function(train, val, n_trials = 20L, n_tree = 1500L,
                             depths = 2:6, lr_range = c(0.01, 0.2),
                             early_stopping_rounds = 50L, seed = 67L,
                             use_class_weights = TRUE) {
  if (!is.logical(use_class_weights) || length(use_class_weights) != 1L || is.na(use_class_weights)) {
    stop("use_class_weights deve ser TRUE ou FALSE.")
  }
  if (!is.numeric(n_trials) || length(n_trials) != 1L ||
      !is.finite(n_trials) || n_trials < 1 || n_trials != floor(n_trials)) {
    stop("n_trials deve ser um inteiro positivo.")
  }
  if (!is.numeric(depths) || length(depths) == 0L ||
      any(!is.finite(depths)) || any(depths < 1 | depths != floor(depths))) {
    stop("depths deve conter inteiros positivos.")
  }
  if (!is.numeric(lr_range) || length(lr_range) != 2L ||
      any(!is.finite(lr_range)) || lr_range[1] <= 0 ||
      lr_range[1] > lr_range[2] || lr_range[2] > 1) {
    stop("lr_range deve conter os limites mínimo e máximo entre 0 e 1.")
  }
  # Sorteia tudo antes de treinar, pois cada treinamento redefine a semente.
  set.seed(seed)
  candidates <- data.frame(
    trial = seq_len(n_trials),
    depth = depths[sample.int(length(depths), n_trials, replace = TRUE)],
    lr = exp(runif(n_trials, log(lr_range[1]), log(lr_range[2])))
  )
  results <- vector("list", n_trials)
  best_result <- NULL
  best_trial <- NULL
  for (i in seq_len(n_trials)) {
    result <- gradient_boosting(
      train, val, n_tree = n_tree, depth = candidates$depth[i],
      lr = candidates$lr[i], seed = seed,
      early_stopping_rounds = early_stopping_rounds,
      use_class_weights = use_class_weights
    )
    results[[i]] <- data.frame(
      candidates[i, ], max_rounds = n_tree, best_iteration = result$best_iteration,
      use_class_weights = use_class_weights,
      accuracy = result$metrics$accuracy, accuracy_any_type = result$metrics$accuracy_any_type,
      f1_macro = result$metrics$f1_macro,
      recall_macro = result$metrics$recall_macro
    )
    if (is.null(best_result) || result$metrics$f1_macro > best_result$metrics$f1_macro ||
        (result$metrics$f1_macro == best_result$metrics$f1_macro &&
         result$metrics$accuracy > best_result$metrics$accuracy)) {
      best_result <- result
      best_trial <- i
    }
    message(sprintf("Gradient Boosting - Tentativa %d/%d: depth=%d, lr=%.4f, F1 macro=%.4f",
                    i, n_trials, candidates$depth[i], candidates$lr[i], result$metrics$f1_macro))
  }
  results <- do.call(rbind, results)
  results <- results[order(-results$f1_macro, -results$accuracy, results$trial), ]
  rownames(results) <- NULL
  list(best_result = best_result, best_trial = best_trial, results = results)
}

##############################################################
#                         ADABOOST
##############################################################

# Soma, por classe, os alfas das árvores que votaram nela (SAMME).
# model precisa ter trees, alphas, classes e predictors (ver adaboost()).
# Retorna matriz n x K de votos acumulados, com colunas nomeadas pelas classes.
adaboost_votes <- function(model, newdata) {
  x <- newdata[model$predictors]
  # Nomes internos V1..Vp evitam problemas de fórmula com nomes de colunas.
  names(x) <- paste0("V", seq_along(model$predictors))
  votes <- matrix(0, nrow = nrow(x), ncol = length(model$classes),
                  dimnames = list(NULL, model$classes))
  rows <- seq_len(nrow(x))
  for (m in seq_along(model$trees)) {
    pred <- as.character(predict(model$trees[[m]], newdata = x, type = "class"))
    idx <- cbind(rows, match(pred, model$classes))
    votes[idx] <- votes[idx] + model$alphas[m]
  }
  votes
}

# Treina AdaBoost multiclasse (SAMME) com árvores rpart rasas apenas em train
# e avalia uma configuração em val. Recebe apenas os atributos numéricos
# selecionados e o alvo Typing. depth = 1 gera stumps (o AdaBoost clássico).
# Com use_class_weights = TRUE, os pesos iniciais das observações seguem a
# frequência inversa das classes em train.
# Com early_stopping_rounds, para quando o F1 macro da validação não melhora
# por essa quantidade de rodadas e mantém as melhores rodadas. Como o boosting
# é sequencial, as primeiras b árvores já são o modelo da rodada b: não há refit.
# Retorna modelo, previsões, probabilidades (fração dos votos), métricas,
# classes, preditores, best_iteration, evaluation_log e hiperparâmetros.
# O conjunto de teste não participa desta função.
adaboost <- function(train, val, n_tree = 200L, depth = 1L, lr = 1,
                     seed = 67L, early_stopping_rounds = NULL,
                     use_class_weights = TRUE) {
  if (!is.logical(use_class_weights) || length(use_class_weights) != 1L || is.na(use_class_weights)) {
    stop("use_class_weights deve ser TRUE ou FALSE.")
  }
  if (!is.data.frame(train) || !is.data.frame(val) ||
      !"Typing" %in% names(train) || !"Typing" %in% names(val) ||
      nrow(train) == 0L || nrow(val) == 0L) {
    stop("train e val devem ser data frames não vazios com o alvo Typing.")
  }
  valid_integer <- function(x) {
    is.numeric(x) && length(x) == 1L && is.finite(x) && x >= 1 && x == floor(x)
  }
  if (!valid_integer(n_tree) || !valid_integer(depth) || depth > 30L ||
      !is.numeric(lr) || length(lr) != 1L || !is.finite(lr) || lr <= 0 || lr > 1) {
    stop("n_tree e depth devem ser inteiros positivos (depth <= 30); lr deve estar entre 0 e 1.")
  }
  if (!is.null(early_stopping_rounds) && !valid_integer(early_stopping_rounds)) {
    stop("early_stopping_rounds deve ser NULL ou um inteiro positivo.")
  }
  if (!is.numeric(seed) || length(seed) != 1L || !is.finite(seed) ||
      seed < 1 || seed > .Machine$integer.max || seed != floor(seed)) {
    stop("seed deve ser um inteiro positivo válido para set.seed.")
  }
  predictors <- setdiff(names(train), c("Typing", "Primary.Type", "Secondary.Type"))
  if (length(predictors) == 0L || !all(predictors %in% names(val)) ||
      !all(vapply(train[predictors], is.numeric, logical(1))) ||
      !all(vapply(val[predictors], is.numeric, logical(1)))) {
    stop("Selecione os mesmos atributos numéricos em train e val antes de treinar.")
  }
  if (anyNA(train$Typing) || anyNA(val$Typing)) {
    stop("Typing não pode conter valores ausentes.")
  }
  classes <- sort(unique(as.character(train$Typing)))
  if (length(classes) < 2L) stop("O treino deve conter pelo menos duas classes.")
  unseen <- setdiff(as.character(val$Typing), classes)
  if (length(unseen) > 0L) {
    stop("Tipos da validação sem exemplos no treino: ", paste(unseen, collapse = ", "))
  }
  if (any(!is.finite(as.matrix(train[predictors]))) ||
      any(!is.finite(as.matrix(val[predictors])))) {
    stop("Os atributos devem ser finitos, sem NA, NaN ou Inf.")
  }
  
  K <- length(classes)
  n <- nrow(train)
  y_chr <- as.character(train$Typing)
  x_train <- train[predictors]
  names(x_train) <- paste0("V", seq_along(predictors))
  data_train <- data.frame(x_train, y = factor(y_chr, levels = classes))
  x_val <- val[predictors]
  names(x_val) <- paste0("V", seq_along(predictors))
  
  # Pesos iniciais das observações (somam 1); o AdaBoost os atualiza a cada rodada.
  weights <- if (use_class_weights) class_weights(train$Typing) else setNames(rep(1, K), classes)
  w <- unname(weights[y_chr])
  w <- w / sum(w)
  
  # rpart é determinístico com xval = 0; a semente fica na assinatura apenas
  # para manter as chamadas intercambiáveis com random_forest/gradient_boosting.
  set.seed(seed)
  control <- rpart::rpart.control(
    maxdepth = depth, cp = 0, minsplit = 2L, minbucket = 1L,
    xval = 0L, maxcompete = 0L, maxsurrogate = 0L
  )
  monitor <- !is.null(early_stopping_rounds)
  votes_val <- matrix(0, nrow = nrow(val), ncol = K)
  val_rows <- seq_len(nrow(val))
  trees <- list(); alphas <- numeric(0); errors <- numeric(0); val_f1 <- numeric(0)
  best_f1 <- -Inf
  best_iteration <- 0L
  
  for (m in seq_len(n_tree)) {
    # rpart recebe os pesos na escala n para evitar valores minúsculos.
    tree <- rpart::rpart(y ~ ., data = data_train, weights = w * n,
                         method = "class", control = control)
    wrong <- as.character(predict(tree, x_train, type = "class")) != y_chr
    err <- sum(w[wrong])
    # Aprendiz não melhor que o acaso (1 - 1/K): descarta e encerra.
    if (err >= 1 - 1 / K) {
      if (m == 1L) stop("O primeiro aprendiz fraco não superou o acaso; aumente depth.")
      break
    }
    # Erro zero: mantém a árvore com alfa 1 e encerra (os pesos não mudariam).
    alpha <- if (err <= 0) 1 else lr * (log((1 - err) / err) + log(K - 1))
    trees[[m]] <- tree
    alphas[m] <- alpha
    errors[m] <- err
    if (monitor) {
      pred_val <- as.character(predict(tree, x_val, type = "class"))
      idx <- cbind(val_rows, match(pred_val, classes))
      votes_val[idx] <- votes_val[idx] + alpha
      f1 <- classification_metrics(
        val$Typing, classes[max.col(votes_val, ties.method = "first")]
      )$f1_macro
      val_f1[m] <- f1
      if (f1 > best_f1) {
        best_f1 <- f1
        best_iteration <- m
      }
      if (m - best_iteration >= early_stopping_rounds) break
    }
    if (err <= 0) break
    w <- w * exp(alpha * wrong)
    w <- w / sum(w)
  }
  if (!monitor) best_iteration <- length(trees)
  keep <- seq_len(best_iteration)
  model <- list(trees = trees[keep], alphas = alphas[keep],
                classes = classes, predictors = predictors)
  
  votes <- adaboost_votes(model, val)
  # Fração do peso total dos votos: soma 1 por linha, mas não é calibrada.
  probabilities <- votes / rowSums(votes)
  predictions <- factor(classes[max.col(probabilities, ties.method = "first")], levels = classes)
  
  list(
    model = model,
    predictions = predictions,
    probabilities = probabilities,
    metrics = classification_metrics(val$Typing, predictions, val$Secondary.Type, val$Primary.Type),
    classes = classes,
    predictors = predictors,
    best_iteration = best_iteration,
    evaluation_log = data.frame(
      iter = seq_along(alphas), alpha = alphas, weighted_error = errors,
      val_f1_macro = if (monitor) val_f1 else NA_real_
    ),
    class_weights = weights[classes],
    hyperparameters = list(n_tree = n_tree, depth = depth, lr = lr, seed = seed,
                           early_stopping_rounds = early_stopping_rounds,
                           use_class_weights = use_class_weights)
  )
}

# Reajusta a configuração selecionada em treino + validação e avalia no teste.
# Recebe os três conjuntos ANTES da normalização e best_result da busca.
# Recalcula a normalização no conjunto combinado; nunca escolhe rodadas pelo teste.
# Retorna o resultado final, incluindo modelo, métricas e parâmetros de normalização.
test_adaboost <- function(train, val, test, best_result, seed = 67L) {
  combined <- rbind(train, val)
  final_data <- normalize(combined, test[0, , drop = FALSE], test)
  result <- adaboost(
    final_data$train, final_data$test,
    n_tree = best_result$best_iteration,
    depth = best_result$hyperparameters$depth,
    lr = best_result$hyperparameters$lr,
    seed = seed, early_stopping_rounds = NULL,
    use_class_weights = best_result$hyperparameters$use_class_weights
  )
  result$normalization_params <- final_data$params
  result
}

# Sorteia configurações e escolhe o maior F1 macro de validação.
# Sorteia lr na escala logarítmica; n_tree é o limite de rodadas de cada tentativa.
# Early stopping usa o F1 macro da validação; o ranking entre modelos usa F1
# macro e acurácia (desempate).
# Retorna best_result (modelo incluído) e results, ordenada da melhor para a pior.
random_search_ada <- function(train, val, n_trials = 20L, n_tree = 500L,
                              depths = 1:4, lr_range = c(0.05, 1),
                              early_stopping_rounds = 30L, seed = 67L,
                              use_class_weights = TRUE) {
  if (!is.logical(use_class_weights) || length(use_class_weights) != 1L || is.na(use_class_weights)) {
    stop("use_class_weights deve ser TRUE ou FALSE.")
  }
  if (!is.numeric(n_trials) || length(n_trials) != 1L ||
      !is.finite(n_trials) || n_trials < 1 || n_trials != floor(n_trials)) {
    stop("n_trials deve ser um inteiro positivo.")
  }
  if (!is.numeric(depths) || length(depths) == 0L ||
      any(!is.finite(depths)) || any(depths < 1 | depths != floor(depths))) {
    stop("depths deve conter inteiros positivos.")
  }
  if (!is.numeric(lr_range) || length(lr_range) != 2L ||
      any(!is.finite(lr_range)) || lr_range[1] <= 0 ||
      lr_range[1] > lr_range[2] || lr_range[2] > 1) {
    stop("lr_range deve conter os limites mínimo e máximo entre 0 e 1.")
  }
  # Sorteia tudo antes de treinar, como nas outras buscas.
  set.seed(seed)
  candidates <- data.frame(
    trial = seq_len(n_trials),
    depth = depths[sample.int(length(depths), n_trials, replace = TRUE)],
    lr = exp(runif(n_trials, log(lr_range[1]), log(lr_range[2])))
  )
  results <- vector("list", n_trials)
  best_result <- NULL
  best_trial <- NULL
  for (i in seq_len(n_trials)) {
    result <- adaboost(
      train, val, n_tree = n_tree, depth = candidates$depth[i],
      lr = candidates$lr[i], seed = seed,
      early_stopping_rounds = early_stopping_rounds,
      use_class_weights = use_class_weights
    )
    results[[i]] <- data.frame(
      candidates[i, ], max_rounds = n_tree, best_iteration = result$best_iteration,
      use_class_weights = use_class_weights,
      accuracy = result$metrics$accuracy, accuracy_any_type = result$metrics$accuracy_any_type,
      f1_macro = result$metrics$f1_macro,
      recall_macro = result$metrics$recall_macro
    )
    if (is.null(best_result) || result$metrics$f1_macro > best_result$metrics$f1_macro ||
        (result$metrics$f1_macro == best_result$metrics$f1_macro &&
         result$metrics$accuracy > best_result$metrics$accuracy)) {
      best_result <- result
      best_trial <- i
    }
    message(sprintf("AdaBoost - Tentativa %d/%d: depth=%d, lr=%.4f, rodadas=%d, F1 macro=%.4f",
                    i, n_trials, candidates$depth[i], candidates$lr[i],
                    result$best_iteration, result$metrics$f1_macro))
  }
  results <- do.call(rbind, results)
  results <- results[order(-results$f1_macro, -results$accuracy, results$trial), ]
  rownames(results) <- NULL
  list(best_result = best_result, best_trial = best_trial, results = results)
}
