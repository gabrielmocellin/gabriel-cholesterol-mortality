# ==============================================================================
# mod_09_causalidade_reversa.R
# Módulo Shiny — Aba 9: Análise de Sensibilidade (Exclusão de Óbitos Precoces)
# ==============================================================================

mod_09_ui <- function(id) {
  ns <- NS(id)

  layout_sidebar(
    sidebar = sidebar(
      width = 270,
      h6("Filtros — Exclusão de Óbitos Precoces", class = "fw-bold text-primary"),
      selectInput(ns("var"), "Indicador Lipídico:", choices = opcoes_lipidios[1:5], selected = "total_chol"),
      sliderInput(ns("ngrupos"), "Número de quantis:", min = 4, max = 8, value = 5, step = 1),
      checkboxGroupInput(
        ns("janelas"), "Janelas de exclusão (meses):",
        choices  = c("0 meses (amostra completa)" = 0, "12 meses" = 12, "24 meses" = 24, "36 meses" = 36, "60 meses" = 60),
        selected = c(0, 12, 24, 36)
      )
    ),
    card(
      card_header("Efeito da Exclusão de Acompanhamentos Curtos na Curva em U"),
      plotlyOutput(ns("plot"), height = "380px")
    ),
    card(
      card_header("Tabela — Mortalidade (%) por Quantil em Cada Cenário de Exclusão"),
      DTOutput(ns("table"))
    )
  )
}

mod_09_server <- function(id, dados) {
  moduleServer(id, function(input, output, session) {

    res <- reactive({
      validate(need(length(input$janelas) > 0, "Selecione ao menos uma janela de exclusão."))
      janelas <- sort(as.numeric(input$janelas))
      sensibilidade_obitos_precoces(
        dados,
        variavel      = input$var,
        n_grupos      = input$ngrupos,
        janelas_meses = janelas
      )
    })

    output$plot <- renderPlotly({
      df <- res() |>
        mutate(cenario = factor(cenario, levels = unique(cenario[order(janela_meses)])))

      p <- ggplot(df, aes(
        x     = faixa_label,
        y     = taxa_mortalidade_pct,
        color = cenario,
        group = cenario,
        text  = paste0(
          "Cenário: ", cenario, "<br>Faixa: ", faixa_label,
          "<br>Mortalidade: ", taxa_mortalidade_pct, "%",
          "<br>N: ", n, " | Óbitos: ", obitos
        )
      )) +
        geom_line(linewidth = 1.1) +
        geom_point(size = 2.8) +
        labs(
          x     = paste0("Quantis de ", rotulos_lipidios[[input$var]]),
          y     = "Taxa de Mortalidade (%)",
          color = "Cenário"
        ) +
        tema_app +
        theme(axis.text.x = element_text(angle = 15, hjust = 1))
      ggplotly(p, tooltip = "text") |> layout(legend = list(orientation = "h", y = -0.28))
    })

    output$table <- renderDT({
      res() |>
        select(cenario, faixa_label, n, obitos, taxa_mortalidade_pct) |>
        rename(
          `Cenário` = cenario, Quantil = faixa_label, N = n,
          `Óbitos` = obitos, `Mortalidade (%)` = taxa_mortalidade_pct
        ) |>
        render_dt_padrao(page_len = 10)
    })
  })
}
