# ==============================================================================
# mod_08_causas_obito.R
# Módulo Shiny — Aba 8: Distribuição das Causas de Óbito por Faixa Clínica
# ==============================================================================

mod_08_ui <- function(id) {
  ns <- NS(id)

  layout_sidebar(
    sidebar = sidebar(
      width = 270,
      h6("Filtros — Causas de Óbito", class = "fw-bold text-primary"),
      selectInput(ns("cat"), "Faixa Clínica Lipídica:", choices = opcoes_faixas_clinicas, selected = "cat_total_chol"),
      sliderInput(ns("topn"), "Principais causas exibidas (Top N):", min = 3, max = 8, value = 5, step = 1),
      selectInput(ns("sexo"), "Sexo:", choices = c("Todos", "Masculino", "Feminino"), selected = "Todos")
    ),
    card(
      card_header("Distribuição Percentual das Causas de Óbito por Faixa Clínica"),
      plotlyOutput(ns("plot"), height = "380px")
    ),
    card(
      card_header("Tabela — Contagem e Percentual por Causa de Óbito"),
      DTOutput(ns("table"))
    )
  )
}

mod_08_server <- function(id, dados) {
  moduleServer(id, function(input, output, session) {

    res <- reactive({
      base <- dados
      if (input$sexo != "Todos") base <- base |> filter(sexo == input$sexo)
      distribuicao_causas_por_faixa(base, var_categoria = input$cat, top_n = input$topn)
    })

    output$plot <- renderPlotly({
      df <- res()
      p <- ggplot(df, aes(
        x    = faixa,
        y    = pct_faixa,
        fill = causa_grp,
        text = paste0(
          "Faixa: ", faixa, "<br>Causa: ", causa_grp,
          "<br>Óbitos: ", n_obitos, " (", pct_faixa, "%)"
        )
      )) +
        geom_col(position = "stack", width = 0.62) +
        scale_fill_brewer(palette = "Set2") +
        labs(x = "Faixa Clínica", y = "Participação nos Óbitos (%)", fill = "Causa de Óbito") +
        tema_app +
        theme(axis.text.x = element_text(angle = 15, hjust = 1))
      ggplotly(p, tooltip = "text") |> layout(legend = list(orientation = "h", y = -0.3))
    })

    output$table <- renderDT({
      res() |>
        rename(
          `Faixa Clínica` = faixa, `Causa de Óbito` = causa_grp,
          `Óbitos` = n_obitos, `Total na Faixa` = total_faixa, `Participação (%)` = pct_faixa
        ) |>
        render_dt_padrao(page_len = 10)
    })
  })
}
