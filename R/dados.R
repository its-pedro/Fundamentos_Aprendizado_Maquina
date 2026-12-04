if (!requireNamespace("tidyr", quietly = TRUE)) install.packages("tidyr")
if (!requireNamespace("dplyr", quietly = TRUE)) install.packages("dplyr")


# Le o CSV em path_data e retorna apenas Pokemon na forma Base.
# Transforma os dois tipos em linhas de Typing, descartando tipos ausentes/vazios.
load_data <- function(path_data) {
  data <- read.csv(path_data) |>
    tidyr::pivot_longer(
                        cols = c("Primary.Typing", "Secondary.Typing"),
                        names_to = "Origin.Typing",
                        values_to = "Typing",
                        values_drop_na = T
                        ) |>
    dplyr::filter(!is.na(Typing), !Typing == "", Form == "Base")
  
  return(data)
}
