# =============================================================================
# Executive Summary module — for the Final Integrated R/Shiny Dashboard.
# R replica of exec_summary.py. Surfaces the "linking variables" (cost <->
# uptime <-> adoption) in one board-level view, reading the SAME shared
# assumptions every panel uses.
#
# Usage in the integrated app:
#   tabPanel("Exec Summary", value = "exec", br(), exec_summary_body_ui("exec"))
#   exec_summary_server("exec", global = global)
# =============================================================================

exec_summary_body_ui <- function(id) {
  ns <- NS(id)
  tagList(
    htmlOutput(ns("header")),
    fluidRow(
      column(3, htmlOutput(ns("kpi1"))), column(3, htmlOutput(ns("kpi2"))),
      column(3, htmlOutput(ns("kpi3"))), column(3, htmlOutput(ns("kpi4")))
    ),
    br(),
    fluidRow(
      column(6,
             tags$h4("The linking-variables loop"),
             htmlOutput(ns("loop_text")),
             htmlOutput(ns("recommendation"))),
      column(6,
             tags$h4("Revenue vs. cloud cost as MIATE scales"),
             plotlyOutput(ns("scale_chart"), height = "340px"))
    ),
    br(),
    tags$h4("Panel-by-panel takeaways"),
    htmlOutput(ns("takeaways"))
  )
}

exec_summary_server <- function(id, global = NULL) {
  moduleServer(id, function(input, output, session) {
    g <- reactive({
      if (!is.null(global)) global()
      else list(adoption = 0.35, users = unname(USER_MILESTONES["2"]))
    })

    calc <- reactive({
      users <- g()$users
      revenue <- annual_revenue(users)
      cloud_cost <- COST_PER_USER_MONTHLY * users * 12
      list(users = users, revenue = revenue, cloud_cost = cloud_cost,
           gross_profit = revenue * GROSS_MARGIN - cloud_cost)
    })

    output$header <- renderUI(panel_header(
      0, "Executive Summary",
      "MIATE enterprise cloud strategy \u2014 the linking variables at a glance: adoption drives revenue, revenue must beat cloud cost, and demand spikes must be survived at 99.9% uptime."))

    output$kpi1 <- renderUI({ c <- calc(); kpi_card(
      "Active Users", num(c$users), "current scenario base", ACCENT,
      "Shared adoption base (Panel 9) \u2014 the master linking variable.") })
    output$kpi2 <- renderUI({ c <- calc(); kpi_card(
      "Reconciled ARR", money(c$revenue),
      sprintf("%s paid \u00d7 $%.2f/mo", pct(PAID_CONVERSION), ARPU_PAID_MONTHLY), MIATE_COL,
      "Revenue implied by the user base (feeds Budget/ROI).") })
    output$kpi3 <- renderUI({ c <- calc(); kpi_card(
      "Annual Cloud Cost", money(c$cloud_cost),
      sprintf("$%.2f/user/mo", COST_PER_USER_MONTHLY), WARN,
      "Cost implied by the same user base (Panel 10).") })
    output$kpi4 <- renderUI(kpi_card(
      "Target Uptime", sprintf("%.1f%%", TARGET_UPTIME * 100),
      "SLA across the fleet", ACCENT_2,
      sprintf("Resilience commitment (Panel 6) \u2014 must hold through the %d\u00d7 demand spike.", HUBERMAN_SPIKE_MULTIPLIER)))

    output$loop_text <- renderUI(HTML(sprintf(
      "<ul>
       <li><b>Adoption \u2192 Revenue:</b> users convert at %s \u00d7 $%.2f/mo.</li>
       <li><b>Revenue vs. Cost:</b> cloud cost of $%.2f/user/mo must stay below revenue.</li>
       <li><b>Resilience:</b> the %d\u00d7 'Huberman' spike stress-tests the 99.9%% SLA and the cost model.</li>
       <li><b>AI flywheel:</b> adoption feeds data quality, lifting Panel 7 value.</li>
       </ul>", pct(PAID_CONVERSION), ARPU_PAID_MONTHLY, COST_PER_USER_MONTHLY,
      HUBERMAN_SPIKE_MULTIPLIER)))

    output$recommendation <- renderUI({
      c <- calc()
      if (c$gross_profit >= 0) {
        recommendation_box(sprintf("At %s users the scenario is profitable (%s gross). Scale adoption while holding the FinOps cost levers and spike readiness.",
                                   num(c$users), money(c$gross_profit)))
      } else {
        recommendation_box(sprintf("At %s users cloud cost exceeds gross revenue (%s). Optimize cost (Panel 10) before scaling adoption further.",
                                   num(c$users), money(c$gross_profit)))
      }
    })

    output$scale_chart <- renderPlotly({
      c <- calc()
      grid <- seq(10000, 1000000, length.out = 60)
      revs <- sapply(grid, function(u) annual_revenue(u) * GROSS_MARGIN)
      costs <- COST_PER_USER_MONTHLY * grid * 12
      p <- plot_ly()
      p <- add_trace(p, x = grid, y = revs, type = "scatter", mode = "lines",
                     name = "Gross revenue", line = list(color = ACCENT_2, width = 3))
      p <- add_trace(p, x = grid, y = costs, type = "scatter", mode = "lines",
                     name = "Cloud cost", line = list(color = WARN, width = 3))
      p <- add_segments(p, x = c$users, xend = c$users, y = 0, yend = max(revs),
                        line = list(color = MIATE_COL, dash = "dot"), showlegend = FALSE)
      c1_layout(p, 340, "Active users", "Annual $")
    })

    output$takeaways <- renderUI(HTML(
      "<table style='width:100%; border-collapse:collapse;'>
       <tr style='background:#0B1F33; color:white;'>
         <th style='padding:8px; text-align:left;'>Panel</th>
         <th style='padding:8px; text-align:left;'>One-line insight</th></tr>
       <tr><td style='padding:8px; border-bottom:1px solid #E4E9EF;'>1\u20132 \u00b7 Executive Financial &amp; Value Realization</td>
           <td style='padding:8px; border-bottom:1px solid #E4E9EF;'>Optimized cache/async architecture cuts peak-surge compute cost dramatically; break-even accelerates as cache hit rate rises.</td></tr>
       <tr><td style='padding:8px; border-bottom:1px solid #E4E9EF;'>3\u20134 \u00b7 Governance &amp; Decision Rights</td>
           <td style='padding:8px; border-bottom:1px solid #E4E9EF;'>Compliance score, audit cadence, and clear decision rights keep scaling risk at Medium \u2014 governance is the guardrail, not the brake.</td></tr>
       <tr><td style='padding:8px; border-bottom:1px solid #E4E9EF;'>5\u20136 \u00b7 Dev/Ops &amp; Resilience</td>
           <td style='padding:8px; border-bottom:1px solid #E4E9EF;'>Redundancy buys nines: uptime-vs-cost curve identifies the optimal point that survives a Huberman-scale spike within SLA.</td></tr>
       <tr><td style='padding:8px; border-bottom:1px solid #E4E9EF;'>7 \u00b7 AI Investment</td>
           <td style='padding:8px; border-bottom:1px solid #E4E9EF;'>Invest to the diminishing-returns knee; data quality + adoption lift the whole curve.</td></tr>
       <tr><td style='padding:8px; border-bottom:1px solid #E4E9EF;'>8 \u00b7 Org Adoption</td>
           <td style='padding:8px; border-bottom:1px solid #E4E9EF;'>Training + leadership engagement drive the readiness score that scales the internal adoption S-curve.</td></tr>
       <tr><td style='padding:8px; border-bottom:1px solid #E4E9EF;'>9 \u00b7 Product Diffusion</td>
           <td style='padding:8px; border-bottom:1px solid #E4E9EF;'>Network effects (not ad spend) drive the S-curve; LTV:CAC \u2248 5:1.</td></tr>
       <tr><td style='padding:8px;'>10 \u00b7 Cloud Cost (Extra Credit)</td>
           <td style='padding:8px;'>Savings Plans + right-sizing + serverless cut the bill ~40%, keeping unit economics positive.</td></tr>
       </table>"))
  })
}
