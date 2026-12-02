# ==============================================================================
# mod_02_distribuicao.R
# Módulo Shiny — Aba 2: Distribuição dos Indicadores Lipídicos
# ==============================================================================

mod_02_ui <- function(id) {
  ns <- NS(id)

  layout_sidebar(
    sidebar = sidebar(
      width = 270,
      h6("Filtros — Distribuição", class = "fw-bold text-primary"),
      selectInput(ns("var"), "Indicador Lipídico:", choices = opcoes_lipidios, selected = "total_chol"),
      selectInput(ns("idade"), "Faixa Etária:", choices = c("Todas", faixas_etarias), selected = "Todas"),
      sliderInput(ns("bins"), "Número de barras (bins):", min = 15, max = 60, value = 35),
      checkboxInput(ns("trim"), "Recortar valores acima do percentil 99", value = TRUE)
    ),
    card(
      card_header("Histograma com Marcação da Mediana"),
      plotlyOutput(ns("plot"), height = "370px")
    ),
    card(
      card_header("Tabela — Estatísticas Descritivas dos 7 Indicadores Lipídicos"),
      DTOutput(ns("table"))
    )
  )
}

mod_02_server <- function(id, dados) {
  moduleServer(id, function(input, output, session) {

    dados_filtrados <- reactive({
      base <- dados
      if (input$idade != "Todas") {
        base <- base |> filter(faixa_etaria == input$idade)
      }
      base
    })

    output$plot <- renderPlotly({
      v <- input$var
      base <- dados_filtrados() |> filter(!is.na(.data[[v]]))
      if (input$trim) {
        lim  <- quantile(base[[v]], 0.99, na.rm = TRUE)
        base <- base |> filter(.data[[v]] <= lim)
      }
      med <- median(base[[v]], na.rm = TRUE)

      p <- ggplot(base, aes(x = .data[[v]])) +
        geom_histogram(bins = input$bins, fill = "#1f5a96", color = "white", alpha = 0.85) +
        geom_vline(xintercept = med, color = "#c0392b", linetype = "dashed", linewidth = 1) +
        labs(
          title = paste0(rotulos_lipidios[[v]], " — Mediana: ", round(med, 1)),
          x     = rotulos_lipidios[[v]],
          y     = "Frequência (n)"
        ) +
        tema_app
      ggplotly(p)
    })

    output$table <- renderDT({
      resumo_lipidios_estatisticas(dados_filtrados()) |>
        select(indicador, n_validos, pct_na, media, dp, mediana, q25, q75, iqr) |>
        rename(
          Indicador = indicador, `N válidos` = n_validos, `% NA` = pct_na,
          `Média` = media, DP = dp, Mediana = mediana, Q25 = q25, Q75 = q75, IQR = iqr
        ) |>
        render_dt_padrao(page_len = 7)
    })
  })
}
