# =============================================================================
# Panel 7 — AI Investment Explorer  (R / Shiny replica of panel_7_ai_investment.py)
# Owner: Miller Dussan (Product & Growth Lead), Crimson 1 — MIATE
#
# Inputs : AI Investment ($), Data Quality (0-1), Adoption Rate (0-1)
# Outputs: ROI growth curve, investment efficiency, diminishing-returns knee
#
# Model : V(I) = Vmax * (1 - exp(-k * I_eff)),  I_eff = I * f(dq) * g(adopt)
#         ROI = (V - I)/I ;  knee = efficient frontier.
# Real anchor: Stanford AI Index private-AI-investment CAGR + benchmark chart.
# =============================================================================

# ---- Model ------------------------------------------------------------------
p7_dq_mult      <- function(dq) 0.5 + 1.1 * dq
p7_adopt_mult   <- function(a)  0.6 + 0.9 * a
p7_value_curve  <- function(I, dq, adopt, vmax, k) {
  i_eff <- I * p7_dq_mult(dq) * p7_adopt_mult(adopt)
  vmax * (1 - exp(-k * i_eff))
}
p7_knee <- function(inv_grid, value) {
  dv <- c(diff(value) / diff(inv_grid), NA)
  dv[length(dv)] <- dv[length(dv) - 1]
  slope0 <- dv[1]; if (slope0 <= 0) slope0 <- max(dv[dv > 0], na.rm = TRUE)
  thresh <- 0.25 * slope0
  below <- which(dv < thresh)
  if (length(below) == 0) return(inv_grid[length(inv_grid)])
  inv_grid[below[1]]
}

# ---- UI ---------------------------------------------------------------------
panel7_sidebar_ui <- function(id) {
  ns <- NS(id)
  tagList(
    sidebar_group("PANEL 7 \u00b7 AI INVESTMENT", "AI Investment Explorer"),
    sliderInput(ns("investment"),
                tip_label("AI Investment (Year 1, $)", "MIATE's annual spend on the scoring engine, applicability-confidence model, and RAG research library."),
                min = 100000, max = 10000000, value = AI_SPEND_BASELINE_Y1,
                step = 100000, pre = "$", sep = ","),
    sliderInput(ns("dq"),
                tip_label("Data Quality (labeled research corpus)", "Quality of the labeled research corpus (0\u20131). Higher quality lifts the whole value curve \u2014 the data advantage."),
                min = 0, max = 1, value = DATA_QUALITY_BASELINE, step = 0.01),
    uiOutput(ns("adopt_control")),
    tags$hr(),
    tags$small("Model shape"),
    sliderInput(ns("k"),
                tip_label("Return sensitivity (k)", "How quickly value saturates as you invest. Higher k = returns flatten sooner (steeper early gains)."),
                min = 0.05, max = 1, value = 0.35, step = 0.05),
    sliderInput(ns("vmax"),
                tip_label("Max attainable annual value ($)", "The ceiling on annual AI-driven value \u2014 the most this capability can be worth even with unlimited spend."),
                min = 2000000, max = 40000000, value = 15000000,
                step = 1000000, pre = "$", sep = ",")
  )
}

panel7_body_ui <- function(id) {
  ns <- NS(id)
  tagList(
    htmlOutput(ns("header")),
    fluidRow(
      column(3, htmlOutput(ns("kpi1"))), column(3, htmlOutput(ns("kpi2"))),
      column(3, htmlOutput(ns("kpi3"))), column(3, htmlOutput(ns("kpi4")))
    ),
    br(),
    fluidRow(
      column(6, tags$h4("Value & ROI vs. AI Investment"),
             plotlyOutput(ns("value_chart"), height = "380px")),
      column(6, tags$h4("ROI curve (marginal efficiency)"),
             plotlyOutput(ns("roi_chart"), height = "380px"))
    ),
    htmlOutput(ns("insight")),
    htmlOutput(ns("recommendation")),
    br(),
    fluidRow(
      column(6, tags$details(expander_summary("Methodology & data sources"),
                             htmlOutput(ns("methodology")))),
      column(6, tags$details(expander_summary("Export this scenario"),
                             downloadButton(ns("dl"), "Download Panel 7 results (CSV)"),
                             htmlOutput(ns("export_note"))))
    ),
    br(),
    tags$h4("Real-world benchmark \u2014 Stanford AI Index (private AI investment, USD)"),
    htmlOutput(ns("benchmark_caption")),
    plotlyOutput(ns("benchmark_chart"), height = "340px")
  )
}

# ---- Server -----------------------------------------------------------------
panel7_server <- function(id, global = NULL) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    cagr_val <- tryCatch(world_investment_cagr(), error = function(e) 0.35)
    inv_df   <- tryCatch(load_ai_investment(), error = function(e) NULL)

    # Adoption is a GLOBAL linking variable when merged.
    output$adopt_control <- renderUI({
      if (!is.null(global)) {
        a <- global()$adoption
        tags$div(tags$small(sprintf("\u21b3 Adoption Rate %s (from Global Assumptions \u2014 the data flywheel).",
                                    pct(a))))
      } else {
        sliderInput(ns("adopt"),
                    tip_label("Adoption Rate (data flywheel)", "Share of the market actively using MIATE. More users \u2192 more interaction data \u2192 better model \u2192 more value (the flywheel)."),
                    min = 0, max = 1, value = 0.35, step = 0.01)
      }
    })
    adopt_val <- reactive({
      if (!is.null(global)) global()$adoption else (input$adopt %||% 0.35)
    })

    calc <- reactive({
      k_scaled <- input$k / 5e6
      inv_grid <- seq(100000, 10000000, length.out = 400)
      value_grid <- p7_value_curve(inv_grid, input$dq, adopt_val(), input$vmax, k_scaled)
      roi_grid <- (value_grid - inv_grid) / inv_grid
      value_here <- p7_value_curve(input$investment, input$dq, adopt_val(), input$vmax, k_scaled)
      roi_here <- (value_here - input$investment) / input$investment
      efficiency <- value_here / input$investment
      knee <- p7_knee(inv_grid, value_grid)
      best_idx <- which.max(roi_grid)
      list(inv_grid = inv_grid, value_grid = value_grid, roi_grid = roi_grid,
           value_here = value_here, roi_here = roi_here, efficiency = efficiency,
           knee = knee, best_roi_inv = inv_grid[best_idx],
           k_scaled = k_scaled, best_roi = roi_grid[best_idx])
    })

    output$header <- renderUI(panel_header(
      7, "AI Investment Explorer",
      "How much should MIATE invest in its personalization / applicability-confidence AI \u2014 and where do returns start to flatten?"))

    output$kpi1 <- renderUI({ c <- calc(); kpi_card(
      "Projected AI Value (Yr 1)", money(c$value_here),
      sprintf("from %s invested", money(input$investment)), ACCENT_2,
      "The annual business value MIATE's AI generates at the current settings \u2014 from a saturating value curve amplified by data quality and adoption (the data flywheel).") })
    output$kpi2 <- renderUI({ c <- calc(); kpi_card(
      "ROI", paste0(comma(c$roi_here * 100), "%"), "return on AI spend",
      if (c$roi_here >= 0) ACCENT else DANGER,
      "Return on Investment = (AI value \u2212 AI spend) / AI spend. It peaks then falls as you over-invest.") })
    output$kpi3 <- renderUI({ c <- calc(); kpi_card(
      "Investment Efficiency", sprintf("%.2f\u00d7", c$efficiency),
      "value generated per $1", ACCENT,
      "Value produced per $1 of AI spend (value / investment). Above 1.0\u00d7 means each dollar returns more than a dollar.") })
    output$kpi4 <- renderUI({ c <- calc(); kpi_card(
      "Diminishing-Returns Knee", money(c$knee), "spend beyond this flattens", WARN,
      "The efficient frontier \u2014 where each extra dollar buys almost no additional value. Spending past the knee wastes budget.") })

    output$value_chart <- renderPlotly({
      c <- calc()
      knee_val <- p7_value_curve(c$knee, input$dq, adopt_val(), input$vmax, c$k_scaled)
      p <- plot_ly()
      p <- add_trace(p, x = c$inv_grid, y = c$value_grid, type = "scatter",
                     mode = "lines", name = "Projected AI value", fill = "tozeroy",
                     line = list(color = ACCENT_2, width = 3),
                     fillcolor = "rgba(22,160,133,0.10)",
                     hovertemplate = "Invest $%{x:,.0f}<br>Value $%{y:,.0f}<extra></extra>")
      p <- add_trace(p, x = input$investment, y = c$value_here, type = "scatter",
                     mode = "markers+text", name = "Current setting",
                     marker = list(color = INK, size = 13, symbol = "diamond"),
                     text = "You are here", textposition = "top center")
      p <- add_segments(p, x = c$knee, xend = c$knee, y = 0, yend = knee_val,
                        line = list(color = WARN, dash = "dash", width = 2),
                        showlegend = FALSE)
      p <- add_annotations(p, x = c$knee, y = knee_val, text = "Diminishing returns",
                           showarrow = TRUE, arrowhead = 2, ax = 40, ay = -40,
                           font = list(color = WARN, size = 12))
      c1_layout(p, 380, "AI Investment ($)", "Annual AI-driven value ($)")
    })

    output$roi_chart <- renderPlotly({
      c <- calc()
      p <- plot_ly()
      p <- add_trace(p, x = c$inv_grid, y = c$roi_grid * 100, type = "scatter",
                     mode = "lines", name = "ROI %",
                     line = list(color = ACCENT, width = 3),
                     hovertemplate = "Invest $%{x:,.0f}<br>ROI %{y:.0f}%<extra></extra>")
      p <- add_trace(p, x = c$best_roi_inv, y = c$best_roi * 100, type = "scatter",
                     mode = "markers+text", name = "Peak ROI point",
                     marker = list(color = ACCENT_2, size = 12),
                     text = "Peak ROI", textposition = "top center")
      p <- add_segments(p, x = input$investment, xend = input$investment,
                        y = min(c$roi_grid * 100), yend = max(c$roi_grid * 100),
                        line = list(color = INK, dash = "dot"), showlegend = FALSE)
      c1_layout(p, 380, "AI Investment ($)", "ROI (%)")
    })

    output$insight <- renderUI({
      c <- calc()
      if (input$investment > c$knee * 1.05) {
        insight_box(sprintf("At %s, MIATE is spending <b>past the diminishing-returns knee (%s)</b>. Redirect budget to adoption/data quality (both lift the whole curve) rather than raw AI spend.",
                            money(input$investment), money(c$knee)))
      } else if (c$efficiency < 1.0) {
        insight_box(sprintf("Current efficiency is <b>%.2f\u00d7</b> (value &lt; spend). MIATE is under-scaled: raise Data Quality / Adoption, or move spend toward the peak-ROI point (%s).",
                            c$efficiency, money(c$best_roi_inv)))
      } else {
        insight_box(sprintf("MIATE is in the <b>efficient zone</b>: %.2f\u00d7 value per dollar, ROI %s%%. The data flywheel (adoption %s) and corpus quality (%s) amplify each AI dollar. Headroom up to %s.",
                            c$efficiency, comma(c$roi_here * 100), pct(adopt_val()), pct(input$dq), money(c$knee)))
      }
    })

    output$recommendation <- renderUI({
      c <- calc()
      if (input$investment > c$knee) {
        recommendation_box(sprintf("Cap AI spend near %s and reinvest the %s surplus into data-corpus quality and adoption \u2014 both shift the entire value curve up.",
                                   money(c$knee), money(input$investment - c$knee)))
      } else if (c$best_roi_inv > input$investment) {
        recommendation_box(sprintf("Scale AI spend toward the peak-ROI point (%s); MIATE is currently under-invested relative to its flywheel.",
                                   money(c$best_roi_inv)))
      } else {
        recommendation_box(sprintf("Hold near the current %s; MIATE sits in the efficient zone. Prioritize adoption growth to raise the ceiling before adding AI dollars.",
                                   money(input$investment)))
      }
    })

    output$methodology <- renderUI(HTML(sprintf(
      "<p><b>Model \u2014 saturating (diminishing-returns) value function:</b></p>
       <p style='font-family:monospace'>V(I) = Vmax \u00b7 (1 \u2212 e^(\u2212k\u00b7I_eff))<br>
       I_eff = I \u00d7 f(data quality) \u00d7 g(adoption)</p>
       <ul>
       <li><b>ROI</b> = (V \u2212 I)/I; <b>Efficiency</b> = V/I.</li>
       <li><b>Knee</b> = investment where marginal value per $ drops below 25%% of its initial slope.</li>
       <li><b>Data flywheel:</b> adoption and corpus quality multiply effective investment \u2014 Capital One's AI-returns thesis (Day 11) + Module 3 IT-value framing.</li>
       <li><b>Real anchor:</b> world private-AI-investment CAGR (<b>%s</b>, 2013\u20132025) from the <b>Stanford AI Index</b> (via Our World in Data).</li>
       </ul>", pct(cagr_val))))

    output$export_note <- renderUI({ c <- calc(); HTML(sprintf(
      "<small>Scenario: invest %s, data quality %s, adoption %s \u2192 value %s, ROI %s%%.</small>",
      money(input$investment), pct(input$dq), pct(adopt_val()), money(c$value_here), comma(c$roi_here * 100))) })

    output$dl <- downloadHandler(
      filename = function() "panel7_ai_investment_scenario.csv",
      content = function(file) {
        c <- calc()
        write.csv(data.frame(ai_investment = c$inv_grid,
                             projected_value = c$value_grid,
                             roi_pct = c$roi_grid * 100), file, row.names = FALSE)
      })

    output$benchmark_caption <- renderUI(HTML(sprintf(
      "<small>World private AI investment grew at a <b>%s CAGR</b> (2013\u20132025). MIATE's spend sits at the startup scale below.</small>",
      pct(cagr_val))))

    output$benchmark_chart <- renderPlotly({
      if (is.null(inv_df)) return(plotly_empty())
      p <- plot_ly()
      ents <- list(c("World", INK), c("United States", ACCENT),
                   c("China", DANGER), c("Europe", ACCENT_2))
      for (e in ents) {
        sub <- inv_df[inv_df$entity == e[1], ]; sub <- sub[order(sub$year), ]
        p <- add_trace(p, x = sub$year, y = sub$private_investment, type = "scatter",
                       mode = "lines+markers", name = e[1],
                       line = list(color = e[2], width = 2.5),
                       marker = list(color = e[2]))
      }
      p <- add_segments(p, x = min(inv_df$year), xend = max(inv_df$year),
                        y = input$investment, yend = input$investment,
                        line = list(color = MIATE_COL, dash = "dash"),
                        name = "MIATE AI spend")
      c1_layout(p, 340, "Year", "Private AI investment ($)")
    })
  })
}
