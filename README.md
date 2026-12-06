# Classificação de tipos de Pokémon

Projeto da disciplina "EST0161 - FUNDAMENTOS DE APRENDIZADO DE MÁQUINA". O objetivo é
responder à pergunta: **um modelo treinado em Pokémon de gerações antigas consegue
classificar corretamente os de gerações mais recentes?** Os modelos usam HP, ataque, defesa, ataque
especial, defesa especial, velocidade e soma dos atributos (`Base.Stat.Total`).

Estão implementados **Random Forest** (`ranger`), **AdaBoost multiclasse (SAMME)**
com árvores do `rpart` e **Gradient Boosting** (`xgboost`). Na configuração atual,
o alvo é o **tipo primário** do Pokémon.

## Estrutura

| Arquivo ou pasta | Função |
| --- | --- |
| `codigo.R` | Executa o fluxo: leitura, exploração opcional, partição, normalização, busca de hiperparâmetros e avaliação final. |
| `R/dados.R` | Carrega e filtra os dados (`load_data`), divide por geração (`gen_split`) e normaliza as entradas (`normalize`). |
| `R/exploracao.R` | Cria a pasta de saída e gera tabela, heatmap de tipos por geração e boxplots de atributos por geração e tipo. |
| `R/modelos.R` | Implementa os modelos, buscas aleatórias, pesos por classe, métricas, reajuste final e exportação de ROC e matrizes de confusão. |
| `data-raw/all_pokemon_data.csv` | Base de dados usada pelo projeto. |
| `outputs/` | Imagens e tabelas geradas, criadas automaticamente e ignoradas pelo Git. |
| `docs/relatorio.qmd` | Fonte do relatório em Quarto. |
| `docs/trabalho.pdf` | Documento do trabalho. |
| `Trabalho_Final_FAM.Rproj` | Projeto para abrir a pasta no RStudio. |

## Como executar

Use R 4.1 ou superior, com versões dos pacotes compatíveis com seu R. Abra o
arquivo `.Rproj` no RStudio ou defina a raiz do repositório como pasta de trabalho.
Instale as dependências:

```r
install.packages(c("dplyr", "tidyr", "ggplot2", "ranger", "xgboost", "rpart", "adabag"))
```

Depois execute:

```r
source("codigo.R")
```

O script imprime as proporções das partições, o ranking das buscas e as métricas
de validação e teste. As buscas treinam vários modelos e podem levar algum tempo.
Os scripts também tentam instalar pacotes ausentes ao serem carregados.
O treinamento do AdaBoost usa `rpart`; `adabag` ainda é solicitado pelo código
na inicialização de `R/modelos.R`.

## Funcionamento

1. **Leitura:** mantém apenas Pokémon com `Form == "Base"` e tipos preenchidos.
   Na configuração atual, `unique = TRUE` mantém somente o tipo primário como
   alvo `Typing`. Com `FALSE`, tipos primário e secundário viram linhas separadas.
   `Primary.Type` e `Secondary.Type` preservam os tipos reais como informações
   auxiliares para avaliação, sem serem usadas como entradas dos modelos.
2. **Partição por geração:** atualmente, gerações 1–7 formam o treino, geração 8
   a validação e geração 9 o teste. A divisão avalia a generalização para gerações
   posteriores; não é uma divisão aleatória estratificada.
3. **Preparação:** seleciona os sete atributos, `Typing` (fator) e os tipos
   auxiliares. Os modelos excluem explicitamente os tipos auxiliares dos preditores.
   A normalização Z-score usa média e desvio padrão calculados apenas no treino.
4. **Busca:** Random Forest avalia 10 configurações; AdaBoost e Gradient Boosting
   avaliam 20 cada. A escolha usa F1 macro, com acurácia como desempate.
   O early stopping seleciona as rodadas usando F1 macro no AdaBoost e log-loss
   no Gradient Boosting, sempre na validação.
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
- `n_trials` e os espaços de busca de `random_search_rf`, `random_search_ada`
  e `random_search_gb`.
- `use_class_weights`: ativa pesos inversamente proporcionais à frequência das
  classes. Atualmente está desativado no Random Forest e no AdaBoost, e ativado
  no Gradient Boosting.

Configuração atual das buscas:

| Modelo | Tentativas | Árvores/rodadas | Parâmetros explorados |
| --- | --- | --- | --- |
| Random Forest | 20 | 500 árvores | `mtry` de 1 a 7 e tamanho mínimo do nó em 1, 3, 5 ou 10 |
| AdaBoost | 20 | Até 200 rodadas | Profundidade fixa em 1 e taxa de aprendizado de 0,05 a 1 |
| Gradient Boosting | 20 | Até 1.500 rodadas | Profundidade de 2 a 6 e taxa de aprendizado de 0,01 a 0,2 |

As taxas de aprendizado são sorteadas em escala logarítmica. O early stopping
usa paciência de 30 rodadas no AdaBoost e 50 no Gradient Boosting. No XGBoost
multiclasse, uma rodada pode gerar várias árvores.

As funções de teste preservam a opção de pesos da busca e os recalculam no
conjunto de treino + validação. Validação, teste e métricas não são ponderados.
`OUTPUT_PATH`, definido em `R/exploracao.R`, controla a pasta dos resultados.

## Resultados

A avaliação apresenta duas acurácias lado a lado:

- `Accuracy_primary`: exige acertar o tipo primário.
- `Accuracy_any_type`: aceita o tipo primário ou o secundário, quando existir.
  Por exemplo, prever `fairy` para Primarina (`water/fairy`) conta como acerto
  apenas nesta segunda métrica.

O treinamento continua tendo apenas `Typing` como alvo primário: não é uma
classificação multirrótulo. F1 macro, recall macro, matriz de confusão e ROC/AUC
originais continuam avaliando o tipo primário. A seleção de hiperparâmetros continua usando
F1 macro do primário, com a acurácia do primário como desempate.

Também são gerados:

- `model_metrics_final.csv` e `model_metrics_final.png`: tabela comparativa das
  métricas finais dos três modelos no teste, incluindo as duas acurácias.
- `model_metrics_validacao.csv` e `.png`: a mesma comparação na validação.
- `confusion_<modelo>_teste.png`: matriz de confusão com contagens; linhas são
  tipos reais e colunas são tipos previstos.
- `roc_<modelo>_teste.png`: curvas ROC de cada tipo contra os demais
  (*one-vs-rest*), com a paleta Paired.
- `auc_<modelo>_teste.csv`: AUC por tipo. Classes sem exemplos positivos ou
  negativos no teste recebem `NA`.
- `roc_<modelo>_teste_any_type.png` e `auc_<modelo>_teste_any_type.csv`:
  ROC/AUC complementares, considerando positivo um Pokémon que tenha o tipo
  como primário ou secundário. Tipos sem escore disponível recebem AUC `NA`.
- `confusion_<modelo>_teste_any_type.png` e `.csv`: painel de matrizes binárias
  e contagens TP, FP, FN e TN por tipo, considerando os dois tipos reais.

Nas matrizes binárias, o modelo ainda prevê somente uma classe. Para Primarina,
prever `fairy` gera um TP de fairy, mas também um FN de water, que não foi previsto.
Isso mede o reconhecimento de cada tipo; a acurácia `Accuracy_any_type`, por sua
vez, considera essa previsão um acerto completo por Pokémon. Assim, as matrizes
complementares não devem ser interpretadas como uma matriz multiclasse única.

A AUC macro mostrada no gráfico considera as classes com
AUC válida. Os identificadores dos arquivos são `random_forest`, `adaboost` e
`gradient_boosting`. As tabelas de AUC são exibidas no console em ordem decrescente;
o CSV preserva a ordem das classes. No AdaBoost, os escores usados na ROC são
frações dos votos ponderados das árvores, não probabilidades calibradas.

Com a exploração ativada, também são salvos os boxplots, a tabela e
o heatmap de tipos por geração.

Com `unique = TRUE`, tabela e heatmap exploratórios contam apenas tipos primários.
Com `FALSE`, contam as ocorrências de ambos os tipos; nesse caso, `Total` não é
o número de Pokémon distintos.

Ao comparar os modelos, mantenha o mesmo carregamento e as mesmas partições.
Mudanças de configuração devem ser avaliadas na validação; o teste fica reservado
para reportar o desempenho final.
