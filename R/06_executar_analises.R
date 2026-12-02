# ==============================================================================
# 06_executar_analises.R
# Executa todas as análises principais dos módulos 03, 04 e 05 e salva
# os resultados consolidados em data/processed/resultados_analises.rds
# ==============================================================================
library(dplyr)
library(tidyr)
library(purrr)

source("R/03_analise_descritiva.R")
source("R/04_analise_mortalidade_associacoes.R")
source("R/05_analise_causas_sensibilidade_pesos.R")

# 1. Carregamento dos dados limpos
dados <- carregar_dados_limpos()

# 2. Análise descritiva, tendências temporais e correlações (funções armazenadas/definidas no 03_analise_descritiva)
res_geral    <- resumo_geral_amostra(dados) # Função para trazer infos gerais
res_lipidios <- resumo_lipidios_estatisticas(dados) # Calcula estatístic s para cada tipo de lipidios
tab_perfil   <- tabela_perfil_por_obito(dados) # Cria uma tabela para verificar estatísticas a partir do status de vida
tend_ct      <- tendencia_temporal_ciclos(dados, "total_chol") # Estatísticas do total de colesterol geral por ciclo
tend_ct_sexo <- tendencia_temporal_ciclos(dados, "total_chol", grupo = "sexo") # Estatísticas do total de colesterol geral separado por ciclo e sexo
tend_hdl     <- tendencia_temporal_ciclos(dados, "hdl") # Estatísticas do total do hdl geral por ciclo
cor_pearson  <- matriz_correlacao_lipidios(dados, metodo = "pearson") # matriz de correlação dos lipidios

# 3. Curva em U por quantis, faixas clínicas, regressão linear e regressão logística
decis_ct       <- taxa_mortalidade_por_quantis(dados, "total_chol", n_grupos = 10)
decis_ct_idade <- taxa_mortalidade_por_quantis(dados, "total_chol", n_grupos = 5, grupo = "faixa_etaria")
decis_hdl      <- taxa_mortalidade_por_quantis(dados, "hdl", n_grupos = 10)
decis_ldl      <- taxa_mortalidade_por_quantis(dados, "ldl", n_grupos = 10)

faixa_ct  <- mortalidade_por_faixa_clinica(dados, "cat_total_chol")
faixa_hdl <- mortalidade_por_faixa_clinica(dados, "cat_hdl")
faixa_ldl <- mortalidade_por_faixa_clinica(dados, "cat_ldl")

lm_ct     <- modelo_linear_lipidio(dados, "total_chol")
# logit_ct  <- modelo_logistico_mortalidade(dados, "cat_total_chol")
# logit_hdl <- modelo_logistico_mortalidade(dados, "cat_hdl")
# logit_ldl <- modelo_logistico_mortalidade(dados, "cat_ldl")

# 4. Causas de óbito, causalidade reversa e pesos amostrais
causas_ct      <- distribuicao_causas_por_faixa(dados, "cat_total_chol", top_n = 5)
sens_ct        <- sensibilidade_obitos_precoces(dados, "total_chol", n_grupos = 5, janelas_meses = c(0, 12, 24, 36))
sens_ldl       <- sensibilidade_obitos_precoces(dados, "ldl",        n_grupos = 5, janelas_meses = c(0, 12, 24, 36))

pesos_ct_geral <- comparar_bruto_vs_ponderado(dados, "total_chol", grupo = NULL)
pesos_ct_sexo  <- comparar_bruto_vs_ponderado(dados, "total_chol", grupo = "sexo")
pesos_ct_raca  <- comparar_bruto_vs_ponderado(dados, "total_chol", grupo = "raca_etnia")

# 5. Exportação consolidada para uso no relatório Quarto e no Shiny
resultados_analises <- list(
  resumo_geral        = res_geral,
  resumo_lipidios     = res_lipidios,
  tabela_perfil_obito = tab_perfil,
  tendencia_ct        = tend_ct,
  tendencia_ct_sexo   = tend_ct_sexo,
  tendencia_hdl       = tend_hdl,
#  correlacao_spearman = cor_spearman,
  correlacao_pearson  = cor_pearson,
  decis_ct            = decis_ct,
  decis_ct_idade      = decis_ct_idade,
  decis_hdl           = decis_hdl,
  decis_ldl           = decis_ldl,
  faixa_ct            = faixa_ct,
  faixa_hdl           = faixa_hdl,
  faixa_ldl           = faixa_ldl,
  lm_ct               = lm_ct,
#  logit_ct            = logit_ct,
#  logit_hdl           = logit_hdl,
#  logit_ldl           = logit_ldl,
  causas_ct           = causas_ct,
  sensibilidade_ct    = sens_ct,
  sensibilidade_ldl   = sens_ldl,
  pesos_ct_geral      = pesos_ct_geral,
  pesos_ct_sexo       = pesos_ct_sexo,
  pesos_ct_raca       = pesos_ct_raca
)

saveRDS(resultados_analises, "data/processed/resultados_analises.rds")

# 6. Conferência rápida
cat("Resultados salvos em data/processed/resultados_analises.rds\n")

cat("\n--- Faixas clínicas de Colesterol Total ---\n")
print(faixa_ct)

cat("\n--- Regressão Linear (Colesterol Total ~ Idade + Sexo + Raça | R2 =", lm_ct$r2, ") ---\n")
print(lm_ct$tabela_coef)

#cat("\n--- Regressão Logística (Óbito ~ Faixa CT + Idade + Sexo + Raça) ---\n")
#print(logit_ct$tabela_or |> select(termo, beta, or_ic, p_valor_fmt))

cat("\n--- Bruto vs. Ponderado (NHANES) ---\n")
print(pesos_ct_geral)
