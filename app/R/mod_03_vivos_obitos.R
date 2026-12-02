# ==============================================================================
# mod_03_vivos_obitos.R
# Módulo Shiny — Aba 3: Comparação Vivos vs. Óbitos
# ==============================================================================

mod_03_ui <- function(id) {
  ns <- NS(id)

  layout_sidebar(
    sidebar = sidebar(
      width = 270,
      h6("Filtros — Comparação por Desfecho", class = "fw-bold text-primary"),
      selectInput(
        ns("var"), "Variável para o Boxplot:",
        choices  = c("Idade (anos)" = "age", opcoes_lipidios),
        selected = "triglycerides"
      ),
      selectInput(ns("sexo"), "Filtrar por Sexo:", choices = c("Todos", "Masculino", "Feminino"), selected = "Todos"),
      checkboxInput(ns("trim"), "Recortar extremos acima do percentil 99", value = TRUE)
    ),
    card(
      card_header("Comparação da Distribuição: Vivos vs. Óbitos"),
      plotlyOutput(ns("plot"), height = "370px")
    ),
    card(
      card_header("Tabela — Perfil Comparativo Completo (Vivos vs. Óbitos)"),
      DTOutput(ns("table"))
    )
  )
}

mod_03_server <- function(id, dados) {
  moduleServer(id, function(input, output, session) {

    dados_filtrados <- reactive({
      base <- dados
      if (input$sexo != "Todos") {
        base <- base |> filter(sexo == input$sexo)
      }
      base
    })

    output$plot <- renderPlotly({
      v    <- input$var
      rot  <- if (v == "age") "Idade (anos)" else rotulos_lipidios[[v]]
      base <- dados_filtrados() |> filter(!is.na(.data[[v]]))
      if (input$trim) {
        lim  <- quantile(base[[v]], 0.99, na.rm = TRUE)
        base <- base |> filter(.data[[v]] <= lim)
      }

      p <- ggplot(base, aes(x = status_obito, y = .data[[v]], fill = status_obito)) +
        geom_boxplot(alpha = 0.85, outlier.alpha = 0.15) +
        scale_fill_manual(values = c("Vivo" = "#2f855a", "Óbito" = "#c0392b")) +
        labs(x = "Status ao final do acompanhamento", y = rot, fill = "Status") +
        tema_app
      ggplotly(p) |> layout(showlegend = FALSE)
    })

    output$table <- renderDT({
      tabela_perfil_por_obito(dados_filtrados()) |>
        rename(`Variável` = variavel, Tipo = tipo, Vivo = vivo, `Óbito` = obito) |>
        render_dt_padrao(page_len = 16)
    })
  })
}
