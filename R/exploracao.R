if (!requireNamespace("tidyr", quietly = TRUE)) install.packages("tidyr")
if (!requireNamespace("dplyr", quietly = TRUE)) install.packages("dplyr")
if (!requireNamespace("ggplot2", quietly = TRUE)) install.packages("ggplot2")

# Pasta padrão das imagens; pode ser substituída pelo argumento output_path.
OUTPUT_PATH = "outputs"

# Cria a pasta de saída e seus diretórios pais apenas se ela não existir.
# Retorna o caminho invisivelmente; interrompe a execução se não puder criá-la.
create_output_dir <- function(output_path = OUTPUT_PATH) {
  if (!dir.exists(output_path)) {
    dir.create(output_path, recursive = TRUE, showWarnings = FALSE)
  }
  if (!dir.exists(output_path)) {
    stop("Não foi possível criar a pasta de saída: ", output_path)
  }
  invisible(output_path)
}

# Remove Typing e Origin.Typing de data e retorna as linhas distintas restantes.
# Evita contar duas vezes nos boxplots por geração um Pokémon com dois tipos.
unique_pokemon <- function(data) {
  data |>
    dplyr::select(-dplyr::any_of(c("Typing", "Origin.Typing"))) |>
    dplyr::distinct()
}

# Recebe data com Generation e Typing e retorna uma tabela de contagens:
# gerações nas linhas, tipos nas colunas e Total com o número de linhas da geração.
# Nos dados de load_data, Total conta ocorrências de tipos, não Pokémon distintos.
typing_by_generation <- function(data) {
  counts <- data |>
    dplyr::filter(!is.na(Typing), Typing != "") |>
    dplyr::count(Generation, Typing) |>
    tidyr::pivot_wider(
      names_from = Typing,
      values_from = n,
      values_fill = 0,
      names_sort = TRUE
    )

  totals <- data |>
    dplyr::count(Generation, name = "Total")

  dplyr::left_join(totals, counts, by = "Generation") |>
    dplyr::mutate(dplyr::across(-c(Generation, Total), ~ tidyr::replace_na(.x, 0))) |>
    dplyr::relocate(Total, .after = dplyr::last_col())
}

# Recebe os dados de load_data e retorna um ggplot de geração x tipo.
# A cor indica a contagem dividida pelo Total da geração; o texto mostra a contagem.
# Cria output_path e salva heatmap_gen_type.png nessa pasta.
typing_heatmap <- function(data, output_path = OUTPUT_PATH) {
  heatmap_data <- typing_by_generation(data) |>
    tidyr::pivot_longer(
      cols = -c(Generation, Total),
      names_to = "Typing",
      values_to = "Count"
    ) |>
    dplyr::mutate(
      Percentage = ifelse(Total > 0, 100 * Count / Total, 0),
      Generation = factor(
        Generation,
        levels = rev(paste0("generation-", c("i", "ii", "iii", "iv", "v", "vi", "vii", "viii", "ix")))
      ),
      Typing = factor(Typing, levels = sort(unique(Typing)))
    )

  plot <- ggplot2::ggplot(
    heatmap_data, ggplot2::aes(x = Typing, y = Generation, fill = Percentage)
  ) +
    ggplot2::geom_tile(color = "white") +
    ggplot2::geom_text(ggplot2::aes(label = Count), size = 3) +
    ggplot2::scale_fill_gradient(
      low = "#FFFFFF", high = "#4393C3",
      labels = function(x) paste0(round(x, 1), "%")
    ) +
    ggplot2::labs(
      title = "Tipos por geracao",
      subtitle = "Cor: percentual das ocorrencias de tipos na geracao; numero: contagem",
      x = "Tipo", y = "Geracao", fill = "% na geracao"
    ) +
    ggplot2::theme_minimal() +
    ggplot2::theme(
      panel.grid = ggplot2::element_blank(),
      axis.text.x = ggplot2::element_text(angle = 45, hjust = 1)
    )

  create_output_dir(output_path)
  ggplot2::ggsave(
    filename = file.path(output_path, "heatmap_gen_type.png"),
    plot = plot, width = 14, height = 7, dpi = 300, bg = "white"
  )
  plot
}

# Retorna uma lista de sete boxplots de atributos por geração, sem repetir Pokémon
# por causa dos tipos. Salva boxplot_gen_<atributo>.png em output_path.
stats_by_generation <- function(data, output_path = OUTPUT_PATH) {
  stats_boxplots(data, "gen", output_path)
}

# Retorna uma lista de sete boxplots de atributos por tipo; um Pokémon com dois
# tipos participa de ambos. Salva boxplot_type_<atributo>.png em output_path.
stats_by_type <- function(data, output_path = OUTPUT_PATH) {
  stats_boxplots(data, "type", output_path)
}

# Implementação compartilhada dos boxplots: group = "gen" ou "type".
# Recebe data com Generation/Typing, os seis atributos e Base.Stat.Total.
# Retorna uma lista nomeada de ggplots e salva os PNGs em output_path (criada
# se necessário). O eixo Y tem marcações a cada 100; o total vem de Base.Stat.Total.
stats_boxplots <- function(data, group = c("gen", "type"), output_path = OUTPUT_PATH) {
  group <- match.arg(group)
  stats <- c("Health", "Attack", "Defense", "Special.Attack", "Special.Defense", "Speed", "Base.Stat.Total")

  if (group == "gen") {
    pokemon <- unique_pokemon(data) |>
      dplyr::mutate(
        Group = factor(
          Generation,
          levels = paste0("generation-", c("i", "ii", "iii", "iv", "v", "vi", "vii", "viii", "ix"))
        )
      )
    x_label <- "Geracao"
  } else {
    # Cada Pokemon participa de cada um dos seus tipos.
    pokemon <- data |>
      dplyr::filter(!is.na(Typing), Typing != "") |>
      dplyr::mutate(Group = factor(Typing, levels = sort(unique(Typing))))
    x_label <- "Tipo"
  }

  long_data <- pokemon |>
    tidyr::pivot_longer(
      cols = dplyr::all_of(stats),
      names_to = "Attribute",
      values_to = "Value"
    ) |>
    dplyr::mutate(
      Attribute = factor(Attribute, levels = stats)
    )

  create_output_dir(output_path)
  plots <- setNames(vector("list", length(stats)), stats)

  for (attribute in names(plots)) {
    plot_data <- dplyr::filter(long_data, Attribute == attribute)
    plot <- ggplot2::ggplot(plot_data, ggplot2::aes(x = Group, y = Value)) +
      ggplot2::geom_boxplot(na.rm = TRUE) +
      ggplot2::scale_y_continuous(
        breaks = function(limits) {
          seq(floor(limits[1] / 100) * 100,
              ceiling(limits[2] / 100) * 100, by = 100)
        }
      ) +
      ggplot2::labs(title = paste(attribute, "por", x_label), x = x_label, y = attribute) +
      ggplot2::theme_minimal() +
      ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 45, hjust = 1))

    ggplot2::ggsave(
      filename = file.path(output_path, paste0("boxplot_", group, "_", attribute, ".png")),
      plot = plot, width = 10, height = 6, dpi = 300, bg = "white"
    )
    plots[[attribute]] <- plot
  }

  plots
}

# Recebe a tabela retornada por typing_by_generation e a salva como imagem.
# Cria output_path e retorna invisivelmente o caminho de typing_by_generation.png.
save_typing_table <- function(table, output_path = OUTPUT_PATH,
                              filename = "typing_by_generation.png") {
  create_output_dir(output_path)
  filename <- file.path(output_path, filename)
  cells <- rbind(names(table), as.matrix(table))
  rows <- nrow(cells)
  cols <- ncol(cells)
  widths <- pmax(nchar(names(table)), vapply(table, function(x) max(c(0, nchar(as.character(x))), na.rm = TRUE), numeric(1))) + 3

  grDevices::png(filename, width = max(1600, sum(widths) * 24),
                 height = max(400, rows * 80), res = 180)
  on.exit(grDevices::dev.off(), add = TRUE)
  grid::grid.newpage()
  grid::pushViewport(grid::viewport(layout = grid::grid.layout(
    rows, cols, widths = grid::unit(widths, "null")
  )))

  for (i in seq_len(rows)) {
    for (j in seq_len(cols)) {
      grid::pushViewport(grid::viewport(layout.pos.row = i, layout.pos.col = j))
      fill <- if (i == 1) "#DCE6F1" else if (i %% 2 == 0) "#F3F4F6" else "white"
      grid::grid.rect(gp = grid::gpar(fill = fill, col = "#D1D5DB"))
      grid::grid.text(cells[i, j], gp = grid::gpar(
        fontsize = 10, fontface = if (i == 1) "bold" else "plain"
      ))
      grid::popViewport()
    }
  }
  grid::popViewport()
  invisible(filename)
}

# Coordena a exploração dos dados de load_data: salva tabela, heatmap e os dois
# conjuntos de boxplots em output_path. Exibe a tabela no console e retorna
# invisivelmente uma lista com a tabela, o heatmap e as listas de boxplots.
data_analysis <- function(data, output_path = OUTPUT_PATH) {
  typing_table <- typing_by_generation(data)
  save_typing_table(typing_table, output_path)

  results <- list(
    typing_table = typing_table,
    typing_heatmap = typing_heatmap(data, output_path),
    stats_boxplot = stats_by_generation(data, output_path),
    stats_boxplot_type = stats_by_type(data, output_path)
  )

  invisible(results)
}
