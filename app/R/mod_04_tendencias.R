# ==============================================================================
# mod_04_tendencias.R
# Módulo Shiny — Aba 4: Tendências Temporais ao Longo dos 10 Ciclos (1999-2018)
# ==============================================================================

mod_04_ui <- function(id) {
  ns <- NS(id)

  layout_sidebar(
    sidebar = sidebar(
      width = 270,
      h6("Filtros — Evolução Temporal", class = "fw-bold text-primary"),
      selectInput(ns("var"), "Indicador Lipídico:", choices = opcoes_lipidios, selected = "total_chol"),
      selectInput(
        ns("grupo"), "Estratificar por:",
        choices  = c("Geral (sem grupo)" = "nenhum", "Sexo" = "sexo", "Raça/Etnia" = "raca_etnia", "Faixa Etária" = "faixa_etaria"),
        selected = "sexo"
      ),
      radioButtons(ns("metrica"), "Métrica exibida:", choices = c("Média" = "media", "Mediana" = "mediana"), selected = "media")
    ),
    card(
      card_header("Evolução ao Longo dos 10 Ciclos do NHANES (1999–2018)"),
      plotlyOutput(ns("plot"), height = "370px")
    ),
    card(
      card_header("Tabela — Estatísticas por Ciclo Bienal"),
      DTOutput(ns("table"))
    )
  )
}

mod_04_server <- function(id, dados) {
  moduleServer(id, function(input, output, session) {

    res <- reactive({
      grp <- if (input$grupo == "nenhum") NULL else input$grupo
      tendencia_temporal_ciclos(dados, variavel = input$var, grupo = grp)
    })

    output$plot <- renderPlotly({
      df    <- res()
      y_col <- input$metrica
      y_lab <- paste0(ifelse(y_col == "media", "Média — ", "Mediana — "), rotulos_lipidios[[input$var]])

      if (input$grupo == "nenhum") {
        p <- ggplot(df, aes(x = cycle, y = .data[[y_col]], group = 1)) +
          geom_line(color = "#1f5a96", linewidth = 1.1) +
          geom_point(color = "#1f5a96", size = 2.8) +
          labs(x = "Ciclo NHANES", y = y_lab) +
          tema_app +
          theme(axis.text.x = element_text(angle = 30, hjust = 1))
      } else {
        p <- ggplot(df, aes(x = cycle, y = .data[[y_col]], color = grupo, group = grupo)) +
          geom_line(linewidth = 1.1) +
          geom_point(size = 2.6) +
          labs(x = "Ciclo NHANES", y = y_lab, color = "Grupo") +
          tema_app +
          theme(axis.text.x = element_text(angle = 30, hjust = 1))
      }
      ggplotly(p) |> layout(legend = list(orientation = "h", y = -0.25))
    })

    output$table <- renderDT({
      res() |> render_dt_padrao(page_len = 10)
    })
  })
}
