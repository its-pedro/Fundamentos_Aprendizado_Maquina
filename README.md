# Classificação de tipos de Pokémon

Projeto da disciplina "EST0161 - FUNDAMENTOS DE APRENDIZADO DE MÁQUINA". O objetivo é
prever o tipo de um Pokémon a partir de seus atributos: HP, ataque, defesa, ataque
especial, defesa especial, velocidade e soma dos atributos (`Base.Stat.Total`).

Estão implementados **Random Forest** (`ranger`) e **Gradient Boosting**
(`xgboost`). O AdaBoost está previsto, mas ainda não foi implementado.

## Estrutura

| Arquivo ou pasta | Função |
| --- | --- |
| `codigo.R` | Executa o fluxo: leitura, exploração opcional, partição, normalização, busca de hiperparâmetros e avaliação final. |
| `R/dados.R` | Carrega e filtra os dados (`load_data`), divide por geração (`gen_split`) e normaliza as entradas (`normalize`). |
| `R/exploracao.R` | Cria a pasta de saída e gera tabela, heatmap de tipos por geração e boxplots de atributos por geração e tipo. |
| `R/modelos.R` | Implementa os modelos, buscas aleatórias, pesos por classe, métricas, reajuste final e exportação de ROC e matrizes de confusão. |
| `data-raw/all_pokemon_data.csv` | Base de dados usada pelo projeto. |
| `outputs/` | Imagens e tabelas geradas, criadas automaticamente e ignoradas pelo Git. |
| `Trabalho_Final_FAM.Rproj` | Projeto para abrir a pasta no RStudio. |

## Como executar

Use R 4.1 ou superior, com versões dos pacotes compatíveis com seu R. Abra o
arquivo `.Rproj` no RStudio ou defina a raiz do repositório como pasta de trabalho.
Instale as dependências:

```r
install.packages(c("dplyr", "tidyr", "ggplot2", "ranger", "xgboost"))
```

Depois execute:

```r
source("codigo.R")
```

O script imprime as proporções das partições, o ranking das buscas e as métricas
de validação e teste. As buscas treinam vários modelos e podem levar algum tempo.

## Funcionamento

1. **Leitura:** mantém apenas Pokémon com `Form == "Base"` e tipos preenchidos.
   Na configuração atual, `unique = TRUE` mantém somente o tipo primário como
   alvo `Typing`. Com `FALSE`, tipos primário e secundário viram linhas separadas.
2. **Partição por geração:** atualmente, gerações 1–7 formam o treino, geração 8
   a validação e geração 9 o teste. A divisão avalia a generalização para gerações
   posteriores; não é uma divisão aleatória estratificada.
3. **Preparação:** seleciona os sete atributos e `Typing`, que é um fator.
   A normalização Z-score usa média e desvio padrão calculados apenas no treino.
4. **Busca:** cada modelo avalia até 20 configurações na validação. A escolha usa
   F1 macro, com acurácia como desempate. O boosting também usa early stopping
   baseado na log-loss da validação para selecionar o número de rodadas.
5. **Avaliação final:** reúne treino e validação, recalcula a normalização nesse
   conjunto e reajusta os modelos com as configurações escolhidas. O teste é
   usado para avaliação, sem escolher hiperparâmetros.

## Configurações principais

Em `codigo.R`, é possível alterar:

- `PATH_DATA`: caminho do CSV.
- `SEED`: semente usada para reproduzir sorteios e treinamentos.
- `GEN_ANALYSIS`: use `TRUE` para gerar também os gráficos exploratórios.
- `unique` em `load_data`: escolhe entre prever apenas o tipo primário ou manter
  uma observação por tipo.
- `train_start`, `val_start` e `test_start` em `gen_split`: definem os inícios dos
  intervalos. Gerações anteriores a `train_start` são descartadas.
- `n_trials` e os espaços de busca de `random_search_rf` e `random_search_gb`.
- `use_class_weights`: ativa pesos inversamente proporcionais à frequência das
  classes. Atualmente está desativado no Random Forest e ativado no boosting.

As funções de teste preservam a opção de pesos da busca e os recalculam no
conjunto de treino + validação. Validação, teste e métricas não são ponderados.
`OUTPUT_PATH`, definido em `R/exploracao.R`, controla a pasta dos resultados.

## Resultados

A avaliação apresenta acurácia, F1 macro e recall macro. Também são gerados:

- `confusion_<modelo>_teste.png`: matriz de confusão com contagens; linhas são
  tipos reais e colunas são tipos previstos.
- `roc_<modelo>_teste.png`: curvas ROC de cada tipo contra os demais
  (*one-vs-rest*), com a paleta Paired.
- `auc_<modelo>_teste.csv`: AUC por tipo. Classes sem exemplos positivos ou
  negativos no teste recebem `NA`.

A AUC macro mostrada no gráfico considera as classes com
AUC válida. Com a exploração ativada, também são salvos os boxplots, a tabela e
o heatmap de tipos por geração.

Ao comparar os modelos, mantenha o mesmo carregamento e as mesmas partições.
Mudanças de configuração devem ser avaliadas na validação; o teste fica reservado
para reportar o desempenho final.
