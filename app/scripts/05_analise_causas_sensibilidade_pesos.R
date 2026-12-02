# ==============================================================================
# 05_analise_causas_sensibilidade_pesos.R
# Funções para causas de óbito por faixa lipídica, análise de sensibilidade
# (exclusão de óbitos precoces) e impacto dos pesos amostrais do NHANES
# ==============================================================================

library(dplyr)
library(purrr)
library(forcats)

# 1. Distribuição descritiva das causas de óbito (ou seja, died==1) por faixa clínica
# (por categoria que pegamos na referência do Johns Hopkins)
distribuicao_causas_por_faixa <- function(df, var_categoria = "cat_total_chol", top_n = 5) {
  df |>
    filter(died == 1, !is.na(.data[[var_categoria]]), !is.na(causa_obito)) |>
    mutate(
      faixa     = .data[[var_categoria]],
      causa_grp = fct_lump_n(causa_obito, n = top_n, other_level = "Demais causas")
    ) |> # fct_lump_n pega só as n categorias mais frequentes, o restante junta em uma categoria 
    count(faixa, causa_grp, name = "n_obitos") |>
    group_by(faixa) |>
    mutate(
      total_faixa = sum(n_obitos),
      pct_faixa   = round(100 * n_obitos / total_faixa, 2)
    ) |>
    ungroup()
}

# 2. Análise de sensibilidade para causalidade reversa (exclusão de óbitos precoces)
#    compara a taxa de mortalidade por quantis excluindo acompanhamentos <= janela
# isso ajuda a gente a verificar se há causalidade reversa
# nesse caso a taxa demortalidade era alta porque provavelmente muitos já estavam doentes
sensibilidade_obitos_precoces <- function(df,
                                          variavel = "total_chol",
                                          n_grupos = 5,
                                          janelas_meses = c(0, 12, 24, 36)) {
  # Define os cortes dos quantis na amostra completa para manter faixas comparáveis
  base_valida <- df |>
    filter(!is.na(.data[[variavel]]), !is.na(followup_months), !is.na(died)) |>
    mutate(quantil = ntile(.data[[variavel]], n_grupos))
  # Aqui só crio o texto do quantil com os limites.
  limites <- base_valida |>
    group_by(quantil) |>
    summarise(
      faixa_label = sprintf("Q%d (%.0f-%.0f)", first(quantil), min(.data[[variavel]]), max(.data[[variavel]])),
      .groups = "drop"
    )

  map_dfr(janelas_meses, function(m) {
    rotulo <- ifelse(m == 0, "Amostra completa (0m)", paste0("Excluindo <= ", m, " meses"))

    base_valida |>
      filter(followup_months > m) |>
      group_by(quantil) |>
      summarise(
        n                    = n(),
        obitos               = sum(died == 1),
        taxa_mortalidade_pct = round(100 * mean(died == 1), 2),
        .groups              = "drop"
      ) |>
      mutate(janela_meses = m, cenario = rotulo)
  }) |>
    left_join(limites, by = "quantil")
}

# 3. Comparação entre estimativas brutas e ponderadas (pesos amostrais NHANES)
comparar_bruto_vs_ponderado <- function(df, variavel = "total_chol", grupo = NULL) {
  base <- df |>
    filter(!is.na(.data[[variavel]]), !is.na(peso_amostral_10ciclos), peso_amostral_10ciclos > 0)

  calc_resumo <- function(d) {
    d |>
      summarise(
        n                     = n(),
        media_bruta           = round(mean(.data[[variavel]], na.rm = TRUE), 2),
        media_ponderada       = round(weighted.mean(.data[[variavel]], w = peso_amostral_10ciclos, na.rm = TRUE), 2),
        diff_media_abs        = round(media_ponderada - media_bruta, 2),
        diff_media_pct        = round(100 * (media_ponderada - media_bruta) / media_bruta, 2),
        mortalidade_bruta_pct = round(100 * mean(died == 1, na.rm = TRUE), 2),
        mortalidade_pond_pct  = round(100 * weighted.mean(died == 1, w = peso_amostral_10ciclos, na.rm = TRUE), 2),
        diff_mort_pp          = round(mortalidade_pond_pct - mortalidade_bruta_pct, 2),
        .groups               = "drop"
      )
  }

  if (is.null(grupo)) {
    calc_resumo(base) |> mutate(estrato = "Geral", .before = 1)
  } else {
    base |>
      filter(!is.na(.data[[grupo]])) |>
      group_by(estrato = as.character(.data[[grupo]])) |>
      calc_resumo()
  }
}
