source("R/dados.R")
source("R/exploracao.R")

SEED = 67

PATH_DATA = "data-raw/all_pokemon_data.csv"

data = load_data(PATH_DATA)

data_analysis(data)

# TODO - Separar os dados em conjuntos de treino, val e teste

# TODO - Aplicar os algoritmos de aprendizado de maquina