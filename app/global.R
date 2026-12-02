# ==============================================================================
# global.R
# Configurações globais, pacotes, base limpa e helpers compartilhados pelas abas
# ==============================================================================

library(shiny)
library(bslib)
library(dplyr)
library(tidyr)
library(purrr)
library(forcats)
library(broom)
library(ggplot2)
library(plotly)
library(DT)

# 1. Funções de análise estatística (cópias autocontidas para deploy no shinyapps.io)
source("scripts/03_analise_descritiva.R")
source("scripts/04_analise_mortalidade_associacoes.R")
source("scripts/05_analise_causas_sensibilidade_pesos.R")

# 2. Carregamento da base processada
dados <- carregar_dados_limpos("data/cholesterol_clean.rds")

# 3. Opções e dicionários de rótulos reutilizados nos módulos
opcoes_lipidios <- c(
  "Colesterol Total (mg/dL)" = "total_chol",
  "HDL (mg/dL)"              = "hdl",
  "LDL (mg/dL)"              = "ldl",
  "Triglicerídeos (mg/dL)"   = "triglycerides",
  "Não-HDL (mg/dL)"          = "non_hdl",
  "Razão CT / HDL"           = "tc_hdl_ratio",
  "Razão LDL / HDL"          = "ldl_hdl_ratio"
)

rotulos_lipidios <- setNames(names(opcoes_lipidios), unname(opcoes_lipidios))

opcoes_faixas_clinicas <- c(
  "Colesterol Total (Johns Hopkins)" = "cat_total_chol",
  "HDL (Johns Hopkins)"              = "cat_hdl",
  "LDL (Johns Hopkins)"              = "cat_ldl",
  "Triglicerídeos (Johns Hopkins)"   = "cat_triglycerides"
)

ciclos_disponiveis <- levels(dados$cycle)
racas_disponiveis  <- levels(dados$raca_etnia)
faixas_etarias     <- levels(dados$faixa_etaria)

# 4. Tema gráfico padronizado (coerente com o relatório científico)
tema_app <- theme_minimal(base_size = 12) +
  theme(
    plot.title       = element_text(face = "bold", color = "#163a5f"),
    axis.title       = element_text(face = "bold", color = "#2d3748"),
    panel.grid.minor = element_blank(),
    legend.position  = "bottom"
  )

# 5. Funções auxiliares de formatação e tabelas DT em português
fmt_int <- function(x) {
  format(round(x), big.mark = ".", decimal.mark = ",", scientific = FALSE)
}

render_dt_padrao <- function(df, page_len = 10) {
  datatable(
    df,
    rownames = FALSE,
    options  = list(
      pageLength = page_len,
      scrollX    = TRUE,
      language   = list(
        search      = "Buscar:",
        lengthMenu  = "Mostrar _MENU_ registros",
        info        = "Mostrando _START_ a _END_ de _TOTAL_ registros",
        zeroRecords = "Nenhum registro encontrado",
        paginate    = list(previous = "Anterior", `next` = "Próximo")
      )
    )
  )
}
