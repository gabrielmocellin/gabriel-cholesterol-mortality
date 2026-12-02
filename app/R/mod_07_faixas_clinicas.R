# ==============================================================================
# mod_07_faixas_clinicas.R
# Módulo Shiny — Aba 7: Mortalidade por Faixas Clínicas (Johns Hopkins)
# ==============================================================================

mod_07_ui <- function(id) {
  ns <- NS(id)

  layout_sidebar(
    sidebar = sidebar(
      width = 270,
      h6("Filtros — Faixas Clínicas", class = "fw-bold text-primary"),
      selectInput(ns("cat"), "Classificação Clínica:", choices = opcoes_faixas_clinicas, selected = "cat_total_chol"),
      selectInput(ns("sexo"), "Sexo:", choices = c("Todos", "Masculino", "Feminino"), selected = "Todos"),
      selectInput(ns("idade"), "Faixa Etária:", choices = c("Todas", faixas_etarias), selected = "Todas")
    ),
    card(
      card_header("Taxa de Mortalidade (%) por Faixa Clínica (Johns Hopkins Medicine)"),
      plotlyOutput(ns("plot"), height = "370px")
    ),
    card(
      card_header("Tabela — Resumo por Faixa Clínica"),
      DTOutput(ns("table"))
    )
  )
}

mod_07_server <- function(id, dados) {
  moduleServer(id, function(input, output, session) {

    res <- reactive({
      base <- dados
      if (input$sexo != "Todos")  base <- base |> filter(sexo == input$sexo)
      if (input$idade != "Todas") base <- base |> filter(faixa_etaria == input$idade)
      mortalidade_por_faixa_clinica(base, var_categoria = input$cat)
    })

    output$plot <- renderPlotly({
      df <- res()
      p <- ggplot(df, aes(
        x    = faixa,
        y    = taxa_mortalidade_pct,
        fill = faixa,
        text = paste0(
          "Faixa: ", faixa,
          "<br>Mortalidade: ", taxa_mortalidade_pct, "%",
          "<br>N: ", n, " | Óbitos: ", obitos,
          "<br>Idade média: ", idade_media, " anos"
        )
      )) +
        geom_col(width = 0.6) +
        scale_fill_brewer(palette = "Blues") +
        labs(x = "Faixa Clínica (Johns Hopkins)", y = "Taxa de Mortalidade (%)") +
        tema_app +
        theme(axis.text.x = element_text(angle = 15, hjust = 1))
      ggplotly(p, tooltip = "text") |> layout(showlegend = FALSE)
    })

    output$table <- renderDT({
      res() |>
        rename(
          `Faixa Clínica` = faixa, N = n, `Óbitos` = obitos,
          `Mortalidade (%)` = taxa_mortalidade_pct,
          `Idade Média` = idade_media, `Acomp. Mediano (anos)` = followup_mediano_ano
        ) |>
        render_dt_padrao(page_len = 6)
    })
  })
}
