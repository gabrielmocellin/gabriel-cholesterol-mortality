# ==============================================================================
# mod_10_pesos_regressao.R
# Módulo Shiny — Aba 10: Pesos Amostrais NHANES e Regressão Linear Múltipla
# ==============================================================================

mod_10_ui <- function(id) {
  ns <- NS(id)

  layout_sidebar(
    sidebar = sidebar(
      width = 270,
      h6("Filtros — Pesos Amostrais e Regressão Linear", class = "fw-bold text-primary"),
      selectInput(ns("var"), "Indicador Lipídico:", choices = opcoes_lipidios, selected = "total_chol"),
      selectInput(
        ns("grupo"), "Agrupamento (Pesos NHANES):",
        choices  = c("Geral" = "nenhum", "Sexo" = "sexo", "Raça/Etnia" = "raca_etnia", "Faixa Etária" = "faixa_etaria"),
        selected = "raca_etnia"
      ),
      radioButtons(
        ns("tipo"), "Comparar no gráfico:",
        choices  = c("Taxa de Mortalidade (%)" = "mortalidade", "Média do Lipídio" = "media"),
        selected = "mortalidade"
      )
    ),
    card(
      card_header("Estimativa Bruta vs. Ponderada pelo Desenho Amostral do NHANES"),
      plotlyOutput(ns("plot"), height = "360px")
    ),
    layout_columns(
      col_widths = c(6, 6),
      card(
        card_header("Tabela — Bruto vs. Ponderado (NHANES)"),
        DTOutput(ns("table_pesos"))
      ),
      card(
        card_header(uiOutput(ns("titulo_lm"))),
        DTOutput(ns("table_lm"))
      )
    )
  )
}

mod_10_server <- function(id, dados) {
  moduleServer(id, function(input, output, session) {

    res_pesos <- reactive({
      grp <- if (input$grupo == "nenhum") NULL else input$grupo
      comparar_bruto_vs_ponderado(dados, variavel = input$var, grupo = grp)
    })

    res_lm <- reactive({
      modelo_linear_lipidio(dados, variavel = input$var)
    })

    output$plot <- renderPlotly({
      df_p <- res_pesos()
      if (input$tipo == "mortalidade") {
        df_long <- df_p |>
          select(estrato, `Bruta (sem peso)` = mortalidade_bruta_pct, `Ponderada (NHANES)` = mortalidade_pond_pct) |>
          pivot_longer(-estrato, names_to = "tipo", values_to = "valor")
        y_lab <- "Taxa de Mortalidade (%)"
      } else {
        df_long <- df_p |>
          select(estrato, `Bruta (sem peso)` = media_bruta, `Ponderada (NHANES)` = media_ponderada) |>
          pivot_longer(-estrato, names_to = "tipo", values_to = "valor")
        y_lab <- paste0("Média — ", rotulos_lipidios[[input$var]])
      }

      p <- ggplot(df_long, aes(
        x    = estrato,
        y    = valor,
        fill = tipo,
        text = paste0("Estrato: ", estrato, "<br>", tipo, ": ", valor)
      )) +
        geom_col(position = position_dodge(width = 0.72), width = 0.62) +
        scale_fill_manual(values = c("Bruta (sem peso)" = "#94a3b8", "Ponderada (NHANES)" = "#1f5a96")) +
        labs(x = NULL, y = y_lab, fill = "Estimativa") +
        tema_app +
        theme(axis.text.x = element_text(angle = 15, hjust = 1))
      ggplotly(p, tooltip = "text") |> layout(legend = list(orientation = "h", y = -0.25))
    })

    output$table_pesos <- renderDT({
      res_pesos() |>
        select(estrato, n, media_bruta, media_ponderada, mortalidade_bruta_pct, mortalidade_pond_pct, diff_mort_pp) |>
        rename(
          Estrato = estrato, N = n, `Média Bruta` = media_bruta, `Média Pond.` = media_ponderada,
          `Mort. Bruta (%)` = mortalidade_bruta_pct, `Mort. Pond. (%)` = mortalidade_pond_pct, `Dif. (pp)` = diff_mort_pp
        ) |>
        render_dt_padrao(page_len = 6)
    })

    output$titulo_lm <- renderUI({
      lm_res <- res_lm()
      span(paste0("Regressão Linear (", rotulos_lipidios[[input$var]], " ~ Idade + Sexo + Raça) • R² = ", lm_res$r2))
    })

    output$table_lm <- renderDT({
      res_lm()$tabela_coef |>
        rename(
          Termo = term, `Estimativa (β)` = estimate, `Erro-Padrão` = std.error,
          `Estatística t` = statistic, `Valor-p` = p.value
        ) |>
        render_dt_padrao(page_len = 7)
    })
  })
}
