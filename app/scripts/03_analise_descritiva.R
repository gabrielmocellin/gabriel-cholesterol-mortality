# ==============================================================================
# 03_analise_descritiva.R
# Funções para análise descritiva, perfil da amostra, tendências temporais
# e coeficientes de correlação entre os indicadores lipídicos
# ==============================================================================

library(dplyr)
library(tidyr)
library(purrr)

# 1. Carregamento da base já processada (limpa)
carregar_dados_limpos <- function(caminho = "data/processed/cholesterol_clean.rds") {
  if (!file.exists(caminho)) {
    stop("Arquivo não encontrado em: ", caminho, ". Execute R/02_limpeza.R primeiro.")
  }
  readRDS(caminho)
}

# 2. Resumo da amostra (indicadores principais)
resumo_geral_amostra <- function(df) {
  tibble(
    n_total              = nrow(df),
    n_obitos             = sum(df$died == 1, na.rm = TRUE),
    taxa_mortalidade_pct = round(100 * mean(df$died == 1, na.rm = TRUE), 2),
    idade_media          = round(mean(df$age, na.rm = TRUE), 1),
    idade_mediana        = median(df$age, na.rm = TRUE),
    followup_mediana_mes = median(df$followup_months, na.rm = TRUE),
    followup_mediana_ano = round(median(df$followup_years, na.rm = TRUE), 1),
    n_subamostra_jejum   = sum(df$subamostra_jejum, na.rm = TRUE),
    pct_subamostra_jejum = round(100 * mean(df$subamostra_jejum, na.rm = TRUE), 1)
  )
}

# 3. Estatísticas descritivas dos 7 indicadores lipídicos
resumo_lipidios_estatisticas <- function(df) {
  variaveis <- c(
    total_chol    = "Colesterol Total (mg/dL)",
    hdl           = "HDL (mg/dL)",
    ldl           = "LDL (mg/dL)",
    triglycerides = "Triglicerídeos (mg/dL)",
    non_hdl       = "Não-HDL (mg/dL)",
    tc_hdl_ratio  = "Razão CT / HDL",
    ldl_hdl_ratio = "Razão LDL / HDL"
  )

  imap_dfr(variaveis, function(rotulo, col) {
    x <- df[[col]]

    tibble(
      variavel  = col,
      indicador = rotulo,
      n_validos = sum(!is.na(x)),
      pct_na    = round(100 * mean(is.na(x)), 2),
      media     = round(mean(x, na.rm = TRUE), 2),
      dp        = round(sd(x, na.rm = TRUE), 2),
      mediana   = round(median(x, na.rm = TRUE), 2),
      q25       = round(quantile(x, 0.25, na.rm = TRUE), 2),
      q75       = round(quantile(x, 0.75, na.rm = TRUE), 2),
      iqr       = round(IQR(x, na.rm = TRUE), 2)
    )
  })
}

# 4. Tabela 1: Perfil comparativo entre vivos e óbitos
tabela_perfil_por_obito <- function(df) {
  vars_num <- c(
    age            = "Idade (anos)",
    followup_years = "Acompanhamento (anos)",
    total_chol     = "Colesterol Total (mg/dL)",
    hdl            = "HDL (mg/dL)",
    ldl            = "LDL (mg/dL)",
    triglycerides  = "Triglicerídeos (mg/dL)",
    non_hdl        = "Não-HDL (mg/dL)",
    tc_hdl_ratio   = "Razão CT / HDL",
    ldl_hdl_ratio  = "Razão LDL / HDL"
  )

  # Variáveis numéricas: Mediana [Q1 - Q3] e Média
  bloco_num <- imap_dfr(vars_num, function(rotulo, col) {
    vivos  <- df[[col]][df$died == 0]
    obitos <- df[[col]][df$died == 1]

    fmt <- function(v) {
      sprintf(
        "%.1f [%.1f - %.1f]",
        median(v, na.rm = TRUE),
        quantile(v, 0.25, na.rm = TRUE),
        quantile(v, 0.75, na.rm = TRUE)
      )
    }

    tibble(
      variavel = rotulo,
      tipo     = "Numérica (Mediana [Q1-Q3])",
      vivo     = fmt(vivos),
      obito    = fmt(obitos)
    )
  })

  # Variáveis categóricas: contagem e percentual n (%)
  calc_cat <- function(col, nome) {
    df |>
      # Conta quantas observações existem em cada categoria da variável para cada status de óbito
      filter(!is.na(.data[[col]])) |>
      count(categoria = .data[[col]], status_obito) |>
      
      # calculando o percentual dentro de cada status de óbito e formata como "n (%)"
      group_by(status_obito) |>
      mutate(pct = 100 * n / sum(n), texto = sprintf("%d (%.1f%%)", n, pct)) |>
      ungroup() |>
      
      # coloca vivo e óbito lado a lado mas em colunas separada
      select(categoria, status_obito, texto) |>
      pivot_wider(names_from = status_obito, values_from = texto) |>
      
      # padronizamos nomes e colunas para combinar com o bloco numérico
      mutate(
        variavel = paste0(nome, ": ", categoria),
        tipo     = "Categórica (n (%))"
      ) |>
      select(variavel, tipo, vivo = Vivo, obito = `Óbito`)
  }
  
  # Aplica a função para Sexo e Raça/Etnia e empilha os resultados
  bloco_cat <- bind_rows(
    calc_cat("sexo", "Sexo"),
    calc_cat("raca_etnia", "Raça/Etnia")
  )
  
  # Junta o bloco numérico e o bloco categórico em uma única tabela final
  bind_rows(bloco_num, bloco_cat)
}

# 5. Tendência temporal ao longo dos 10 ciclos do NHANES (1999-2018)
tendencia_temporal_ciclos <- function(df, variavel = "total_chol", grupo = NULL) {
  base <- df |> filter(!is.na(.data[[variavel]]))
  
  if (is.null(grupo)) { # Se não tem grupo definido como parâmetro
    base_agrupada <- base |>
      group_by(cycle, ano_inicio_ciclo)
  } else { # Se possui grupo definido como parâmetro
    base_agrupada <- base |>
      filter(!is.na(.data[[grupo]])) |>
      group_by(cycle, ano_inicio_ciclo, grupo = .data[[grupo]])
  }
  
  # análise da base agrupada por ciclo e outro grupo (se houver)
  base_agrupada |>
    summarise(
      n       = n(),
      media   = round(mean(.data[[variavel]], na.rm = TRUE), 2),
      dp      = round(sd(.data[[variavel]], na.rm = TRUE), 2),
      mediana = round(median(.data[[variavel]], na.rm = TRUE), 2),
      .groups = "drop"
    )
}


# 6. Matriz de correlação entre os indicadores lipídicos (dá pra usar pearson ou spearman)
# defini de pearson: cov(a,b)/(desvio(a) x desvio(b))
matriz_correlacao_lipidios <- function(df, metodo = "pearson") {
  cols <- c(
    "total_chol", "hdl", "ldl", "triglycerides",
    "non_hdl", "tc_hdl_ratio", "ldl_hdl_ratio"
  ) # listando colunas da tabela (numéricos) do perfil lipídicop

  # A partir do df limpo e das colunas que selecionamos, o cálculo de correlação é feito
  # Matriz 7x7
  # tem que colocar use = "pairwise.complete.obs" pois ele usa todos os pares válidos disponíveis (ou seja != NA) para cada dupla de variáveis
  mat <- df |>
    select(all_of(cols)) |>
    cor(use = "pairwise.complete.obs", method = metodo) # selecionando apenas as colunas que defini
  # Aqui a matriz se torna 49x3 porque usamos pivot longer para verificar mais
  # facilmente qual par retornou o valor da correlação 
  as_tibble(mat, rownames = "var_x") |>
    pivot_longer(-var_x, names_to = "var_y", values_to = "correlacao") |>
    mutate(correlacao = round(correlacao, 3)) # Arredondamento.
}
