install.packages(c("readr"))

library(readr)

dados_brutos <-read.csv("data-raw/all_pokemon_data.csv")
dim(dados_brutos)