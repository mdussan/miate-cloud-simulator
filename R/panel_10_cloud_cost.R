# =============================================================================
# Panel 10 — Cloud Cost Management (Extra Credit)  (R / Shiny replica)
# Owner: Miller Dussan (Product & Growth Lead), Crimson 1 — MIATE
#
# Models AWS pricing levers (On-Demand / Savings Plans / Reserved / Spot),
# right-sizing, and serverless share; reconciles cost with the adoption base.
# Ties to Day 10 (AWS cost optimization) + FinOps (Day 1).
# =============================================================================

P10_PRICING <- c("On-Demand" = 1.00, "Savings Plans (1yr)" = 0.72,
                 "Reserved (3yr)" = 0.60, "Spot" = 0.35)

panel10_sidebar_ui <- function(id) {
  ns <- NS(id)
  tagList(
    sidebar_group("PANEL 10 \u00b7 CLOUD COST", "Cloud Cost Management (Extra Credit)"),
    uiOutput(ns("users_control")),
    sliderInput(ns("base_cost"),
                tip_label("Base cost / user / month ($)", "Un-optimized ('naive') blended cloud cost per active user per month, before any FinOps levers."),
                min = 0.10, max = 1.50, value = COST_PER_USER_MONTHLY, step = 0.01),
    sliderInput(ns("rightsize"),
                tip_label("Right-sizing savings", "Savings from matching instance size to real utilization (eliminating idle/over-provisioned capacity)."),
                min = 0, max = 0.40, value = 0.15, step = 0.01),
    sliderInput(ns("serverless"),
                tip_label("Serverless / auto-scaled share", "Share of workload on serverless / auto-scaled compute \u2014 you pay only for what you use, cutting idle cost."),
                min = 0, max = 1, value = 0.4, step = 0.05),
    selectInput(ns("mix"),
                tip_label("Dominant pricing model", "AWS purchasing model: On-Demand (1.0\u00d7) \u2192 Savings Plans (0.72\u00d7) \u2192 Reserved (0.60\u00d7) \u2192 Spot (0.35\u00d7). Commitment trades flexibility for discount."),
                choices = names(P10_PRICING), selected = "Savings Plans (1yr)")
  )
}

panel10_body_ui <- function(id) {
  ns <- NS(id)
  tagList(
    htmlOutput(ns("header")),
    fluidRow(
      column(3, htmlOutput(ns("kpi1"))), column(3, htmlOutput(ns("kpi2"))),
      column(3, htmlOutput(ns("kpi3"))), column(3, htmlOutput(ns("kpi4")))
    ),
    br(),
    fluidRow(
      column(6, tags$h4("Cost vs. Revenue as MIATE scales"),
             plotlyOutput(ns("scale_chart"), height = "360px")),
      column(6, tags$h4("Where the savings come from"),
             plotlyOutput(ns("waterfall"), height = "360px"))
    ),
    htmlOutput(ns("insight")),
    htmlOutput(ns("recommendation")),
    br(),
    fluidRow(
      column(6, tags$details(expander_summary("Methodology & data sources"),
                             htmlOutput(ns("methodology")))),
      column(6, tags$details(expander_summary("Export this scenario"),
                             downloadButton(ns("dl"), "Download Panel 10 results (CSV)"),
                             htmlOutput(ns("export_note"))))
    )
  )
}

panel10_server <- function(id, global = NULL) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    output$users_control <- renderUI({
      if (!is.null(global)) {
        u <- global()$users
        tags$div(tags$small(sprintf("\u21b3 Active Users %s (from Global Assumptions \u2014 the adoption base).", format(u, big.mark = ","))))
      } else {
        sliderInput(ns("users"),
                    tip_label("Active users", "The adoption base (shared with Panel 9). Cost scales with users; revenue must outrun it."),
                    min = 10000, max = 1000000,
                    value = unname(USER_MILESTONES["2"]), step = 10000, sep = ",")
      }
    })
    users_val <- reactive({
      if (!is.null(global)) global()$users else (input$users %||% unname(USER_MILESTONES["2"]))
    })

    calc <- reactive({
      users <- users_val()
      price_mult <- unname(P10_PRICING[input$mix])
      eff_mult <- price_mult * (1 - input$rightsize) * (1 - 0.15 * input$serverless)
      cost_per_user <- input$base_cost * eff_mult
      annual_cost <- cost_per_user * users * 12
      revenue <- annual_revenue(users)
      gross_profit <- revenue * GROSS_MARGIN - annual_cost
      naive_annual <- input$base_cost * users * 12
      savings <- naive_annual - annual_cost
      list(users = users, price_mult = price_mult, cost_per_user = cost_per_user,
           annual_cost = annual_cost, revenue = revenue, gross_profit = gross_profit,
           naive_annual = naive_annual, savings = savings)
    })

    output$header <- renderUI(panel_header(
      10, "Cloud Cost Management",
      "How MIATE controls unit economics as it scales to 1M users \u2014 pricing model, right-sizing, and serverless share applied to the adoption base."))

    output$kpi1 <- renderUI({ c <- calc(); kpi_card(
      "Cost / user / mo", sprintf("$%.3f", c$cost_per_user),
      sprintf("from $%.2f base", input$base_cost), ACCENT,
      "Effective monthly cloud cost per active user after pricing model, right-sizing, and serverless are applied \u2014 MIATE's key unit-economics number.") })
    output$kpi2 <- renderUI({ c <- calc(); kpi_card(
      "Annual cloud cost", money(c$annual_cost), sprintf("at %s users", num(c$users)), WARN,
      "Total yearly cloud bill = cost per user \u00d7 active users \u00d7 12. Scales with the adoption base from Panel 9.") })
    output$kpi3 <- renderUI({ c <- calc(); kpi_card(
      "Annual savings vs. On-Demand", money(c$savings),
      sprintf("%s reduction", pct(c$savings / c$naive_annual)), ACCENT_2,
      "Savings versus full On-Demand with no optimization \u2014 the FinOps 'Optimize' lever.") })
    output$kpi4 <- renderUI({ c <- calc(); kpi_card(
      "Gross profit", money(c$gross_profit),
      sprintf("rev %s @ %s margin", money(c$revenue), pct(GROSS_MARGIN)),
      if (c$gross_profit > 0) ACCENT_2 else DANGER,
      "Gross revenue (at SaaS margin) minus annual cloud cost. Positive = healthy unit economics as MIATE scales.") })

    output$scale_chart <- renderPlotly({
      c <- calc()
      grid <- seq(10000, 1000000, length.out = 120)
      costs <- c$cost_per_user * grid * 12
      revs <- sapply(grid, function(u) annual_revenue(u) * GROSS_MARGIN)
      p <- plot_ly()
      p <- add_trace(p, x = grid, y = revs, type = "scatter", mode = "lines",
                     name = "Gross revenue", line = list(color = ACCENT_2, width = 3))
      p <- add_trace(p, x = grid, y = costs, type = "scatter", mode = "lines",
                     name = "Cloud cost", line = list(color = WARN, width = 3))
      diffs <- revs - costs
      cross <- which(diff(sign(diffs)) != 0)
      if (length(cross)) {
        bx <- grid[cross[1]]
        p <- add_segments(p, x = bx, xend = bx, y = 0, yend = max(revs),
                          line = list(color = INK, dash = "dash"), showlegend = FALSE)
      }
      p <- add_segments(p, x = c$users, xend = c$users, y = 0, yend = max(revs),
                        line = list(color = MIATE_COL, dash = "dot"), showlegend = FALSE)
      c1_layout(p, 360, "Active users", "Annual $")
    })

    output$waterfall <- renderPlotly({
      c <- calc()
      after_price <- input$base_cost * c$price_mult * c$users * 12
      after_right <- input$base_cost * c$price_mult * (1 - input$rightsize) * c$users * 12
      p <- plot_ly(type = "waterfall", orientation = "v",
                   measure = c("absolute", "relative", "relative", "relative", "total"),
                   x = c("On-Demand", "Pricing model", "Right-sizing", "Serverless", "Optimized"),
                   y = c(c$naive_annual,
                         -(c$naive_annual - after_price),
                         -(after_price - after_right),
                         -(after_right - c$annual_cost),
                         c$annual_cost),
                   decreasing = list(marker = list(color = ACCENT_2)),
                   increasing = list(marker = list(color = WARN)),
                   totals = list(marker = list(color = INK)),
                   connector = list(line = list(color = MUTED)))
      c1_layout(p, 360, "", "Annual cloud cost ($)", legend_h = FALSE)
    })

    output$insight <- renderUI({
      c <- calc()
      insight_box(sprintf("Combining <b>%s</b>, %s right-sizing, and %s serverless cuts MIATE's cloud bill by <b>%s</b> (%s/yr) at %s users \u2014 the FinOps 'Optimize' lever that keeps unit economics positive while the adoption S-curve (Panel 9) scales demand.",
                          input$mix, pct(input$rightsize), pct(input$serverless),
                          pct(c$savings / c$naive_annual), money(c$savings), num(c$users)))
    })

    output$recommendation <- renderUI({
      c <- calc()
      if (c$gross_profit < 0) {
        recommendation_box("Unit economics are negative at this scale \u2014 prioritize right-sizing and a committed pricing model (Savings Plans) before scaling adoption further, or the growth curve amplifies losses.")
      } else if (input$serverless < 0.4) {
        recommendation_box("Raise the serverless / auto-scaled share: it removes idle cost during the trough between demand spikes (e.g., before the Huberman event) \u2014 the cheapest margin gain available.")
      } else {
        recommendation_box(sprintf("Lock in the current mix \u2014 it protects a %s gross profit at %s users. Reserve savings headroom (Spot for batch jobs) to absorb the %d\u00d7 spike without over-provisioning.",
                                   money(c$gross_profit), num(c$users), HUBERMAN_SPIKE_MULTIPLIER))
      }
    })

    output$methodology <- renderUI(HTML(
      "<p><b>Model \u2014 layered FinOps optimization:</b></p>
       <p style='font-family:monospace'>C_user = C_base \u00d7 m_pricing \u00d7 (1\u2212r_right) \u00d7 (1\u22120.15\u00b7s_serverless)</p>
       <ul>
       <li>Pricing multipliers (vs On-Demand): Savings Plans \u2248 0.72, Reserved-3yr \u2248 0.60, Spot \u2248 0.35.</li>
       <li><b>Right-sizing</b> trims over-provisioned capacity; <b>serverless</b> removes idle cost (Day 10 AWS optimization).</li>
       <li><b>FinOps</b> Inform \u2192 Optimize \u2192 Operate framing (Day 1).</li>
       <li><b>Linking variable:</b> active users from Panel 9; revenue/margin from the ratified MIATE assumptions \u2014 profit reconciles with Budget/ROI.</li>
       </ul>"))

    output$export_note <- renderUI({ c <- calc(); HTML(sprintf(
      "<small>Scenario: %s users, %s, right-sizing %s, serverless %s \u2192 %s savings.</small>",
      num(c$users), input$mix, pct(input$rightsize), pct(input$serverless),
      pct(c$savings / c$naive_annual))) })

    output$dl <- downloadHandler(
      filename = function() "panel10_cloud_cost_scenario.csv",
      content = function(file) {
        c <- calc()
        grid <- seq(10000, 1000000, length.out = 60)
        write.csv(data.frame(active_users = grid,
                             annual_cloud_cost = c$cost_per_user * grid * 12,
                             gross_revenue = sapply(grid, function(u) annual_revenue(u) * GROSS_MARGIN)),
                  file, row.names = FALSE)
      })
  })
}
