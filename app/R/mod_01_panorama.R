# ==============================================================================
# mod_01_panorama.R
# Módulo Shiny — Aba 1: Panorama Geral (KPIs, faixa etária e sexo)
# ==============================================================================

mod_01_ui <- function(id) {
  ns <- NS(id)

  layout_sidebar(
    sidebar = sidebar(
      width = 270,
      h6("Filtros — Panorama Geral", class = "fw-bold text-primary"),
      checkboxGroupInput(
        ns("sexo"), "Sexo:",
        choices  = c("Masculino", "Feminino"),
        selected = c("Masculino", "Feminino")
      ),
      selectizeInput(
        ns("raca"), "Raça/Etnia:",
        choices  = racas_disponiveis,
        selected = racas_disponiveis,
        multiple = TRUE
      ),
      selectizeInput(
        ns("ciclos"), "Ciclos NHANES:",
        choices  = ciclos_disponiveis,
        selected = ciclos_disponiveis,
        multiple = TRUE
      )
    ),
    uiOutput(ns("kpis")),
    card(
      card_header("Taxa de Mortalidade (%) por Faixa Etária e Sexo"),
      plotlyOutput(ns("plot"), height = "370px")
    ),
    card(
      card_header("Tabela — Resumo Demográfico por Faixa Etária e Sexo"),
      DTOutput(ns("table"))
    )
  )
}

mod_01_server <- function(id, dados) {
  moduleServer(id, function(input, output, session) {

    dados_filtrados <- reactive({
      validate(
        need(length(input$sexo) > 0, "Selecione ao menos um sexo."),
        need(length(input$raca) > 0, "Selecione ao menos uma categoria de raça/etnia."),
        need(length(input$ciclos) > 0, "Selecione ao menos um ciclo NHANES.")
      )
      dados |>
        filter(
          sexo %in% input$sexo,
          raca_etnia %in% input$raca,
          cycle %in% input$ciclos
        )
    })

    output$kpis <- renderUI({
      g <- resumo_geral_amostra(dados_filtrados())
      layout_columns(
        col_widths = c(3, 3, 3, 3),
        div(class = "kpi-box", div(class = "kpi-title", "Participantes"),     div(class = "kpi-value", fmt_int(g$n_total))),
        div(class = "kpi-box", div(class = "kpi-title", "Óbitos"),            div(class = "kpi-value", fmt_int(g$n_obitos))),
        div(class = "kpi-box", div(class = "kpi-title", "Mortalidade Bruta"), div(class = "kpi-value", paste0(g$taxa_mortalidade_pct, "%"))),
        div(class = "kpi-box", div(class = "kpi-title", "Idade Mediana"),     div(class = "kpi-value", paste0(g$idade_mediana, " anos")))
      )
    })

    resumo <- reactive({
      dados_filtrados() |>
        group_by(faixa_etaria, sexo) |>
        summarise(
          n                    = n(),
          obitos               = sum(died == 1),
          taxa_mortalidade_pct = round(100 * mean(died == 1), 2),
          ct_medio             = round(mean(total_chol, na.rm = TRUE), 1),
          hdl_medio            = round(mean(hdl, na.rm = TRUE), 1),
          .groups              = "drop"
        )
    })

    output$plot <- renderPlotly({
      p <- ggplot(resumo(), aes(
        x    = faixa_etaria,
        y    = taxa_mortalidade_pct,
        fill = sexo,
        text = paste0(
          "Faixa: ", faixa_etaria, "<br>Sexo: ", sexo,
          "<br>Mortalidade: ", taxa_mortalidade_pct, "%<br>N: ", n
        )
      )) +
        geom_col(position = position_dodge(width = 0.75), width = 0.65) +
        scale_fill_manual(values = c("Masculino" = "#1f5a96", "Feminino" = "#c0392b")) +
        labs(x = "Faixa Etária (anos)", y = "Taxa de Mortalidade (%)", fill = "Sexo") +
        tema_app
      ggplotly(p, tooltip = "text") |> layout(legend = list(orientation = "h", y = -0.2))
    })

    output$table <- renderDT({
      resumo() |>
        rename(
          `Faixa Etária` = faixa_etaria, Sexo = sexo, N = n, `Óbitos` = obitos,
          `Mortalidade (%)` = taxa_mortalidade_pct, `CT Médio` = ct_medio, `HDL Médio` = hdl_medio
        ) |>
        render_dt_padrao(page_len = 8)
    })
  })
}
