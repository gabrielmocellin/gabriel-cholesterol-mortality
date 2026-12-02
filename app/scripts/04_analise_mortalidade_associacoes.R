# ==============================================================================
# 04_analise_mortalidade_associacoes.R
# Funções para investigar a relação entre lipídios e mortalidade:
# curva em U por quantis, faixas clínicas, regressão linear 
# (e talvez também logística)
# ==============================================================================

library(dplyr)
library(broom)

# 1. Taxa de mortalidade por quantis (ex.: decis) de um indicador lipídico
# Permite visualizar o padrão em 10 grupos separados igualmente verificando por faixa etária ou sexo
taxa_mortalidade_por_quantis <- function(df,
                                         variavel = "total_chol",
                                         n_grupos = 10,
                                         grupo = NULL) {
  base <- df |>
    filter(!is.na(.data[[variavel]]), !is.na(died)) |>
    mutate(quantil = ntile(.data[[variavel]], n_grupos))

  if (is.null(grupo)) {
    base_agrupada <- base |>
      group_by(quantil)
  } else {
    base_agrupada <- base |>
      filter(!is.na(.data[[grupo]])) |>
      group_by(grupo = .data[[grupo]], quantil)
  }

  base_agrupada |>
    summarise(
      n                    = n(),
      obitos               = sum(died == 1),
      taxa_mortalidade_pct = round(100 * mean(died == 1), 2),
      valor_min            = min(.data[[variavel]]),
      valor_mediano        = median(.data[[variavel]]),
      valor_max            = max(.data[[variavel]]),
      idade_media          = round(mean(age, na.rm = TRUE), 1),
      .groups              = "drop"
    ) |>
    mutate(faixa_label = sprintf("%.0f-%.0f", valor_min, valor_max))
}

# 2. Mortalidade descritiva por faixa clínica que calculei com base na referencia do (Johns Hopkins)
mortalidade_por_faixa_clinica <- function(df, var_categoria = "cat_total_chol") {
  df |>
    filter(!is.na(.data[[var_categoria]]), !is.na(died)) |>
    group_by(faixa = .data[[var_categoria]]) |>
    summarise(
      n                    = n(),
      obitos               = sum(died == 1),
      taxa_mortalidade_pct = round(100 * mean(died == 1), 2),
      idade_media          = round(mean(age, na.rm = TRUE), 1),
      followup_mediano_ano = round(median(followup_years, na.rm = TRUE), 1),
      .groups              = "drop"
    )
}

# 3. Regressão Linear: modela um indicador lipídico em função de idade, sexo e raça
modelo_linear_lipidio <- function(df, variavel = "total_chol") {
  formula_lm <- as.formula(paste(variavel, "~ age + sexo + raca_etnia")) # O "~" quer dizer que total_chol vai ser "explicada" pela equação à direita
  ajuste     <- lm(formula_lm, data = df) # Aplicação da fórmula (cálculo)
  
  list( # Retornando tanto o r2 calculado como a tabela de coeficiente
    r2          = round(summary(ajuste)$r.squared, 4),
    tabela_coef = tidy(ajuste) |> mutate(across(where(is.numeric), ~ round(.x, 3)))
  )
}