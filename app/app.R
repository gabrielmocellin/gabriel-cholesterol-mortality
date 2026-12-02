# ==============================================================================
# app.R
# Aplicativo Shiny modularizado — Perfil Lipídico e Mortalidade (NHANES)
# Os 10 módulos em app/R/ são carregados automaticamente pelo Shiny.
# Autor: Gabriel Mocellin
# ==============================================================================

source("global.R")

# ==============================================================================
# INTERFACE DO USUÁRIO (UI) — ORQUESTRAÇÃO DAS 10 ABAS
# ==============================================================================
ui <- page_fluid(
  theme = bs_theme(
    version    = 5,
    bootswatch = "flatly",
    primary    = "#1f5a96",
    secondary  = "#64748b"
  ),
  tags$head(
    tags$link(rel = "stylesheet", type = "text/css", href = "styles.css")
  ),

  # Cabeçalho principal
  div(
    class = "app-header",
    div(
      h2("Perfil Lipídico e Mortalidade em Adultos nos EUA (NHANES 1999–2018)"),
      p("Painel interativo em Shiny • 52.678 adultos • 10 ciclos bienais • Gabriel Mocellin (UFPR)")
    ),
    actionButton(
      "btn_sobre_ia",
      "Sobre & Declaração de IA",
      class = "btn btn-light btn-sm fw-semibold"
    )
  ),

  # Menu vertical com as 10 abas (cada uma implementada em seu módulo em app/R/)
  navset_pill_list(
    widths = c(2, 10),
    id     = "aba_ativa",
    nav_panel("1. Panorama Geral",        mod_01_ui("aba01")),
    nav_panel("2. Distribuição Lipídica", mod_02_ui("aba02")),
    nav_panel("3. Vivos vs. Óbitos",      mod_03_ui("aba03")),
    nav_panel("4. Tendências (1999–2018)",mod_04_ui("aba04")),
    nav_panel("5. Correlações (Pearson)", mod_05_ui("aba05")),
    nav_panel("6. Curva em U (Quantis)",  mod_06_ui("aba06")),
    nav_panel("7. Faixas Clínicas",       mod_07_ui("aba07")),
    nav_panel("8. Causas de Óbito",       mod_08_ui("aba08")),
    nav_panel("9. Causalidade Reversa",   mod_09_ui("aba09")),
    nav_panel("10. Pesos & Regressão",    mod_10_ui("aba10"))
  ),

  # Rodapé fixo com declaração resumida de uso de IA
  div(
    class = "app-footer",
    HTML(
      "<strong>Declaração de Uso de IA:</strong> A ferramenta de Inteligência Artificial generativa <em>Gemini</em> foi utilizada de forma auxiliar na organização do código R, layout do aplicativo Shiny e revisão textual; todas as escolhas analíticas e conferências finais foram conduzidas pelo autor (Gabriel Mocellin — UFPR, 2026)."
    )
  )
)

# ==============================================================================
# SERVIDOR (SERVER) — CHAMADA DOS 10 MÓDULOS
# ==============================================================================
server <- function(input, output, session) {

  # Modal com informações do projeto e Declaração completa de Uso de IA
  observeEvent(input$btn_sobre_ia, {
    showModal(modalDialog(
      title     = "Sobre o Projeto & Declaração de Uso de Inteligência Artificial",
      size      = "l",
      easyClose = TRUE,
      footer    = modalButton("Fechar"),
      p(
        strong("Conjunto de dados: "),
        "Cholesterol and Mortality in US Adults (TidyTuesday 2026-11-17 / NHANES 1999–2018 vinculado ao NCHS)."
      ),
      p(
        strong("Autor: "),
        "Gabriel Mocellin — Elementos de Programação para Estatística (UFPR)."
      ),
      hr(),
      h5("Declaração de Uso de Inteligência Artificial"),
      p(
        "Em conformidade com as diretrizes do trabalho final da disciplina, declara-se que a ferramenta de Inteligência Artificial generativa (assistente de programação baseado em LLM) Gemini foi utilizada de forma auxiliar durante o desenvolvimento deste projeto para: (i) apoio na organização da estrutura de pastas, fluxo de branches no GitHub e revisão de boas práticas em código R; (ii) esclarecimento de dúvidas sobre sintaxe do tidyverse, ggplot2, Quarto e Shiny; e (iii) auxílio na revisão ortográfica e formatação visual. Todas as escolhas metodológicas, decisões de simplificação, validação dos scripts, interpretação dos resultados estatísticos e revisão final do conteúdo foram conduzidas e conferidas pelo autor."
      )
    ))
  })

  # Inicialização dos 10 módulos independentes
  mod_01_server("aba01", dados)
  mod_02_server("aba02", dados)
  mod_03_server("aba03", dados)
  mod_04_server("aba04", dados)
  mod_05_server("aba05", dados)
  mod_06_server("aba06", dados)
  mod_07_server("aba07", dados)
  mod_08_server("aba08", dados)
  mod_09_server("aba09", dados)
  mod_10_server("aba10", dados)
}

shinyApp(ui = ui, server = server)
