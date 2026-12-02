# ==============================================================================
# mod_05_correlacoes.R
# Módulo Shiny — Aba 5: Correlações de Pearson entre os Lipídios
# ==============================================================================

mod_05_ui <- function(id) {
  ns <- NS(id)

  layout_sidebar(
    sidebar = sidebar(
      width = 270,
      h6("Filtros — Correlação de Pearson", class = "fw-bold text-primary"),
      selectInput(ns("status"), "Subconjunto de Desfecho:", choices = c("Todos", "Vivo", "Óbito"), selected = "Todos"),
      selectInput(ns("sexo"), "Sexo:", choices = c("Todos", "Masculino", "Feminino"), selected = "Todos"),
      hr(),
      selectInput(ns("var_x"), "Dispersão — Eixo X:", choices = opcoes_lipidios, selected = "ldl"),
      selectInput(ns("var_y"), "Dispersão — Eixo Y:", choices = opcoes_lipidios, selected = "total_chol")
    ),
    layout_columns(
      col_widths = c(6, 6),
      card(
        card_header("Mapa de Calor — Matriz de Correlação de Pearson"),
        plotlyOutput(ns("heatmap"), height = "380px")
      ),
      card(
        card_header("Dispersão entre Dois Lipídios (amostra até 3.000 obs.)"),
        plotlyOutput(ns("scatter"), height = "380px")
      )
    ),
    card(
      card_header("Tabela — Matriz de Correlação de Pearson (7 × 7)"),
      DTOutput(ns("table"))
    )
  )
}

mod_05_server <- function(id, dados) {
  moduleServer(id, function(input, output, session) {

    dados_filtrados <- reactive({
      base <- dados
      if (input$status != "Todos") base <- base |> filter(status_obito == input$status)
      if (input$sexo != "Todos")   base <- base |> filter(sexo == input$sexo)
      base
    })

    cor_df <- reactive({
      matriz_correlacao_lipidios(dados_filtrados(), metodo = "pearson")
    })

    output$heatmap <- renderPlotly({
      rot_curto <- c(
        total_chol = "Col. Total", hdl = "HDL", ldl = "LDL",
        triglycerides = "Triglic.", non_hdl = "Não-HDL",
        tc_hdl_ratio = "CT/HDL", ldl_hdl_ratio = "LDL/HDL"
      )
      df_hm <- cor_df() |>
        mutate(
          x_lbl = factor(var_x, levels = names(rot_curto), labels = rot_curto),
          y_lbl = factor(var_y, levels = rev(names(rot_curto)), labels = rev(rot_curto))
        )

      p <- ggplot(df_hm, aes(
        x    = x_lbl,
        y    = y_lbl,
        fill = correlacao,
        text = paste0(x_lbl, " × ", y_lbl, "<br>Pearson r = ", correlacao)
      )) +
        geom_tile(color = "white") +
        geom_text(aes(label = sprintf("%.2f", correlacao)), size = 3.2) +
        scale_fill_gradient2(low = "#2b6cb0", mid = "#f7fafc", high = "#c53030", midpoint = 0, limits = c(-1, 1)) +
        labs(x = NULL, y = NULL, fill = "r") +
        tema_app +
        theme(axis.text.x = element_text(angle = 30, hjust = 1))
      ggplotly(p, tooltip = "text")
    })

    output$scatter <- renderPlotly({
      vx   <- input$var_x
      vy   <- input$var_y
      base <- dados_filtrados() |> filter(!is.na(.data[[vx]]), !is.na(.data[[vy]]))
      set.seed(42)
      if (nrow(base) > 3000) base <- slice_sample(base, n = 3000)
      r_val <- round(cor(base[[vx]], base[[vy]], method = "pearson"), 3)

      p <- ggplot(base, aes(x = .data[[vx]], y = .data[[vy]])) +
        geom_point(alpha = 0.25, color = "#1f5a96", size = 1.4) +
        geom_smooth(method = "lm", se = FALSE, color = "#c0392b", linewidth = 1) +
        labs(
          title = paste0("Correlação de Pearson (amostra): r = ", r_val),
          x     = rotulos_lipidios[[vx]],
          y     = rotulos_lipidios[[vy]]
        ) +
        tema_app
      ggplotly(p)
    })

    output$table <- renderDT({
      cor_df() |>
        pivot_wider(names_from = var_y, values_from = correlacao) |>
        rename(`Variável` = var_x) |>
        render_dt_padrao(page_len = 7)
    })
  })
}
