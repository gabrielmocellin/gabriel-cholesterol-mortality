# ==============================================================================
# mod_06_curva_u.R
# Módulo Shiny — Aba 6: Curva em U (Taxa de Mortalidade por Quantis)
# ==============================================================================

mod_06_ui <- function(id) {
  ns <- NS(id)

  layout_sidebar(
    sidebar = sidebar(
      width = 270,
      h6("Filtros — Curva em U", class = "fw-bold text-primary"),
      selectInput(ns("var"), "Indicador Lipídico:", choices = opcoes_lipidios, selected = "total_chol"),
      sliderInput(ns("ngrupos"), "Número de quantis (grupos):", min = 4, max = 10, value = 10, step = 1),
      selectInput(
        ns("grupo"), "Estratificar por:",
        choices  = c("Geral (sem grupo)" = "nenhum", "Sexo" = "sexo", "Faixa Etária" = "faixa_etaria"),
        selected = "nenhum"
      )
    ),
    card(
      card_header("Taxa de Mortalidade (%) por Quantis do Indicador Lipídico"),
      plotlyOutput(ns("plot"), height = "380px")
    ),
    card(
      card_header("Tabela — Mortalidade, Faixas de mg/dL e Idade Média por Quantil"),
      DTOutput(ns("table"))
    )
  )
}

mod_06_server <- function(id, dados) {
  moduleServer(id, function(input, output, session) {

    res <- reactive({
      grp <- if (input$grupo == "nenhum") NULL else input$grupo
      taxa_mortalidade_por_quantis(
        dados,
        variavel = input$var,
        n_grupos = input$ngrupos,
        grupo    = grp
      )
    })

    output$plot <- renderPlotly({
      df <- res()
      if (input$grupo == "nenhum") {
        p <- ggplot(df, aes(
          x     = factor(quantil),
          y     = taxa_mortalidade_pct,
          group = 1,
          text  = paste0(
            "Quantil ", quantil, " (", faixa_label, ")",
            "<br>Mortalidade: ", taxa_mortalidade_pct, "%",
            "<br>Idade média: ", idade_media, " anos"
          )
        )) +
          geom_line(color = "#1f5a96", linewidth = 1.2) +
          geom_point(color = "#1f5a96", size = 3) +
          labs(
            x = paste0("Quantil de ", rotulos_lipidios[[input$var]], " (1 = menor; ", input$ngrupos, " = maior)"),
            y = "Taxa de Mortalidade (%)"
          ) +
          tema_app
      } else {
        p <- ggplot(df, aes(
          x     = factor(quantil),
          y     = taxa_mortalidade_pct,
          color = grupo,
          group = grupo,
          text  = paste0(
            "Grupo: ", grupo, "<br>Quantil ", quantil, " (", faixa_label, ")",
            "<br>Mortalidade: ", taxa_mortalidade_pct, "%"
          )
        )) +
          geom_line(linewidth = 1.1) +
          geom_point(size = 2.8) +
          labs(
            x     = paste0("Quantil de ", rotulos_lipidios[[input$var]]),
            y     = "Taxa de Mortalidade (%)",
            color = "Grupo"
          ) +
          tema_app
      }
      ggplotly(p, tooltip = "text") |> layout(legend = list(orientation = "h", y = -0.25))
    })

    output$table <- renderDT({
      res() |> render_dt_padrao(page_len = 10)
    })
  })
}
