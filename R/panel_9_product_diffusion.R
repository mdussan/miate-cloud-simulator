# =============================================================================
# Panel 9 — Product Diffusion & Market Expansion (R / Shiny replica)
# Owner: Miller Dussan (Product & Growth Lead), Crimson 1 — MIATE
#
# Inputs : Marketing Spend, Network-Effect Strength, Market Type
# Outputs: Adoption S-curve, customer growth forecast
# Model  : Bass Diffusion  new(t) = (p + q*N/M)(M - N)
#          Marketing -> p (innovation); Network effects -> q (imitation).
#          "Huberman Effect" = temporary Gaussian surge in p.
# =============================================================================

P9_MARKET_TYPES <- list(
  "Niche B2C (MIATE launch)" = list(tam = MARKET_TAM_USERS, q_scale = 1.25, p_scale = 0.9),
  "Mass-market B2C"          = list(tam = 45000000,        q_scale = 1.0,  p_scale = 1.1),
  "Global (network effects)" = list(tam = 180000000,       q_scale = 1.5,  p_scale = 1.0)
)

p9_bass <- function(p, q, M, periods, spike = NULL) {
  N <- numeric(periods + 1); new <- numeric(periods + 1)
  for (tt in 2:(periods + 1)) {
    frac <- if (M > 0) N[tt - 1] / M else 0
    p_eff <- p
    if (!is.null(spike)) {
      bump <- spike$mult * exp(-0.5 * ((tt - 1 - spike$month) / spike$width)^2)
      p_eff <- p * (1 + bump)
    }
    rate <- p_eff + q * frac
    adopters <- rate * (M - N[tt - 1])
    adopters <- max(0, min(adopters, M - N[tt - 1]))
    new[tt] <- adopters; N[tt] <- N[tt - 1] + adopters
  }
  list(N = N, new = new)
}

# ---- UI ---------------------------------------------------------------------
panel9_sidebar_ui <- function(id) {
  ns <- NS(id)
  tagList(
    sidebar_group("PANEL 9 \u00b7 PRODUCT DIFFUSION", "Market Expansion"),
    selectInput(ns("mkt"),
                tip_label("Market Type", "The addressable market and its diffusion character. Global markets have stronger network effects (higher imitation q)."),
                choices = names(P9_MARKET_TYPES)),
    sliderInput(ns("mspend"),
                tip_label("Marketing Spend (annual, $)", "Drives the Bass 'p' (coefficient of innovation) \u2014 how fast the first adopters come in from paid reach, independent of word of mouth."),
                min = 0, max = 5000000, value = 750000, step = 50000,
                pre = "$", sep = ","),
    sliderInput(ns("network"),
                tip_label("Network-Effect Strength", "Drives the Bass 'q' (coefficient of imitation) \u2014 word-of-mouth / virality. This is what bends the S-curve upward, not ad spend."),
                min = 0, max = 1, value = 0.5, step = 0.05),
    sliderInput(ns("horizon"),
                tip_label("Forecast horizon (months)", "How many months to project adoption forward."),
                min = 12, max = 60, value = 36, step = 6),
    tags$div(checkboxInput(ns("huberman"), "Apply 'Huberman Effect' viral spike", TRUE),
             title = "Models a one-time viral surge (e.g., a podcast feature): a 12x temporary spike in new-user inflow, with ~28% retained."),
    conditionalPanel(sprintf("input['%s'] == true", ns("huberman")),
                     sliderInput(ns("spike_month"),
                                 tip_label("Spike month", "Which month the viral spike lands in the forecast."),
                                 min = 3, max = 57, value = 9, step = 1))
  )
}

panel9_body_ui <- function(id) {
  ns <- NS(id)
  tagList(
    htmlOutput(ns("header")),
    fluidRow(
      column(3, htmlOutput(ns("kpi1"))), column(3, htmlOutput(ns("kpi2"))),
      column(3, htmlOutput(ns("kpi3"))), column(3, htmlOutput(ns("kpi4")))
    ),
    br(),
    fluidRow(
      column(7, tags$h4("Adoption S-curve (cumulative users)"),
             plotlyOutput(ns("scurve"), height = "380px")),
      column(5, tags$h4("New users per month (growth velocity)"),
             plotlyOutput(ns("velocity"), height = "380px"))
    ),
    htmlOutput(ns("insight")),
    br(),
    tags$h4("Unit economics \u2014 CAC vs. LTV"),
    fluidRow(
      column(4, htmlOutput(ns("u1"))), column(4, htmlOutput(ns("u2"))),
      column(4, htmlOutput(ns("u3")))
    ),
    htmlOutput(ns("recommendation")),
    br(),
    fluidRow(
      column(6, tags$details(expander_summary("Methodology & data sources"),
                             htmlOutput(ns("methodology")))),
      column(6, tags$details(expander_summary("Export this scenario"),
                             downloadButton(ns("dl"), "Download Panel 9 results (CSV)"),
                             htmlOutput(ns("export_note"))))
    ),
    br(),
    tags$h4("Real-world benchmark \u2014 AI market momentum (Stanford AI Index: newly funded AI companies)"),
    htmlOutput(ns("benchmark_caption")),
    plotlyOutput(ns("benchmark_chart"), height = "320px")
  )
}

# ---- Server -----------------------------------------------------------------
panel9_server <- function(id, global = NULL) {
  moduleServer(id, function(input, output, session) {
    comp_df <- tryCatch(load_new_ai_companies(), error = function(e) NULL)

    calc <- reactive({
      cfg <- P9_MARKET_TYPES[[input$mkt]]
      M <- cfg$tam
      p <- (0.002 + 0.010 * (input$mspend / 5000000)) * cfg$p_scale
      q <- (0.06 + 0.34 * input$network) * cfg$q_scale
      spike <- NULL
      if (isTRUE(input$huberman)) {
        spike <- list(month = input$spike_month,
                      mult = (HUBERMAN_SPIKE_MULTIPLIER - 1) * 0.15, width = 1.4)
      }
      res <- p9_bass(p, q, M, input$horizon, spike)
      months <- 0:input$horizon
      peak_month <- which.max(res$new) - 1
      users_end <- res$N[length(res$N)]
      # CAC / LTV
      paid_life <- 24
      ltv <- ARPU_PAID_MONTHLY * GROSS_MARGIN * paid_life * PAID_CONVERSION
      net_new <- max(users_end - unname(USER_MILESTONES["0"]), 1)
      cac <- max(input$mspend / net_new * 12 * (input$horizon / 12), 0.5)
      list(M = M, N = res$N, new = res$new, months = months,
           peak_month = peak_month, users_end = users_end,
           penetration = users_end / M, rev_end = annual_revenue(users_end),
           yr1 = res$N[min(12, input$horizon) + 1], yr1_target = unname(USER_MILESTONES["1"]),
           ltv = ltv, cac = cac, ltv_cac = ltv / cac)
    })

    output$header <- renderUI(panel_header(
      9, "Product Diffusion & Market Expansion",
      "How fast will MIATE grow from 10K to 1M+ users \u2014 and what do marketing spend, network effects, and market choice do to the adoption S-curve?"))

    output$kpi1 <- renderUI({ c <- calc(); kpi_card(
      sprintf("Users at month %d", input$horizon), num(c$users_end),
      sprintf("%s of TAM (%s)", pct(c$penetration, 1), num(c$M)), ACCENT,
      "Total cumulative users by the end of the forecast horizon, and share of the total addressable market (TAM).") })
    output$kpi2 <- renderUI({ c <- calc(); kpi_card(
      "Peak-growth month", sprintf("Month %d", c$peak_month),
      sprintf("%s new users that month", num(c$new[c$peak_month + 1])), ACCENT_2,
      "The single month with the MOST new users \u2014 the steepest point of the S-curve. 'Month 17' = 17 months after launch; the demand peak uptime & cost panels must survive.") })
    output$kpi3 <- renderUI({ c <- calc(); kpi_card(
      "Reconciled ARR", money(c$rev_end),
      sprintf("@ %s paid \u00d7 $%.2f/mo", pct(PAID_CONVERSION), ARPU_PAID_MONTHLY), MIATE_COL,
      "Annual Recurring Revenue implied by the user base \u2014 links adoption to the Budget/ROI panel.") })
    output$kpi4 <- renderUI({ c <- calc(); kpi_card(
      "Yr-1 vs. plan", sprintf("%s / %s", num(c$yr1), num(c$yr1_target)),
      "actual vs. milestone", if (c$yr1 >= c$yr1_target) ACCENT_2 else WARN,
      "Simulated users at month 12 vs MIATE's ratified Year-1 milestone. Green = on/ahead of plan.") })

    output$scurve <- renderPlotly({
      c <- calc()
      p <- plot_ly()
      p <- add_trace(p, x = c$months, y = c$N, type = "scatter", mode = "lines",
                     name = "Cumulative adopters", fill = "tozeroy",
                     line = list(color = ACCENT, width = 3),
                     fillcolor = "rgba(46,134,222,0.10)",
                     hovertemplate = "Month %{x}<br>%{y:,.0f} users<extra></extra>")
      for (yr in 1:3) {
        mo <- yr * 12
        if (mo <= input$horizon) {
          p <- add_trace(p, x = mo, y = unname(USER_MILESTONES[as.character(yr)]),
                         type = "scatter", mode = "markers+text",
                         marker = list(color = INK, size = 10, symbol = "star"),
                         text = paste0("Plan Y", yr), textposition = "top center",
                         showlegend = FALSE)
        }
      }
      if (isTRUE(input$huberman)) {
        p <- add_segments(p, x = input$spike_month, xend = input$spike_month,
                          y = 0, yend = max(c$N),
                          line = list(color = MIATE_COL, dash = "dash"),
                          showlegend = FALSE)
      }
      c1_layout(p, 380, "Month", "Cumulative users")
    })

    output$velocity <- renderPlotly({
      c <- calc()
      p <- plot_ly(x = c$months, y = c$new, type = "bar",
                   marker = list(color = ACCENT_2),
                   hovertemplate = "Month %{x}<br>%{y:,.0f} new<extra></extra>")
      p <- layout(p, shapes = list(list(
        type = "line", x0 = c$peak_month, x1 = c$peak_month,
        y0 = 0, y1 = max(c$new), line = list(color = WARN, dash = "dot"))))
      c1_layout(p, 380, "Month", "New users / month", legend_h = FALSE)
    })

    output$insight <- renderUI({
      c <- calc()
      if (isTRUE(input$huberman)) {
        insight_box(sprintf("The <b>Huberman spike (month %d)</b> pulls adoption forward and pushes peak growth to <b>Month %d</b> (%s new users that month) \u2014 the demand event the uptime & cost panels must survive (99.9%% SLA, %d\u00d7 DAU stress case).",
                            input$spike_month, c$peak_month, num(c$new[c$peak_month + 1]), HUBERMAN_SPIKE_MULTIPLIER))
      } else if (input$network >= 0.6) {
        insight_box(sprintf("Strong network effects create a steep S-curve: MIATE reaches %s of a %s-user market by month %d. Word-of-mouth, not marketing spend, is the dominant lever.",
                            pct(c$penetration), num(c$M), input$horizon))
      } else {
        insight_box(sprintf("With weak virality, growth is <b>marketing-limited</b>. To hit the Year-1 milestone (%s), MIATE must raise marketing spend or strengthen network effects (referrals, shared applicability reports).",
                            num(c$yr1_target)))
      }
    })

    output$u1 <- renderUI({ c <- calc(); kpi_card(
      "Blended CAC", paste0("$", comma(c$cac)), "cost to acquire one user", WARN,
      "Customer Acquisition Cost = marketing spend / net-new users. Word-of-mouth lowers CAC.") })
    output$u2 <- renderUI({ c <- calc(); kpi_card(
      "LTV (per user)", paste0("$", comma(c$ltv)),
      sprintf("%s paid \u00d7 $%.2f \u00d7 24mo", pct(PAID_CONVERSION), ARPU_PAID_MONTHLY), ACCENT,
      "Lifetime Value: expected gross-margin revenue from an average acquired user over their paid lifetime.") })
    output$u3 <- renderUI({ c <- calc(); kpi_card(
      "LTV : CAC", sprintf("%.1f:1", c$ltv_cac), "healthy \u2265 3:1",
      if (c$ltv_cac >= 3) ACCENT_2 else DANGER,
      "The venture benchmark for efficient growth is 3:1 or better.") })

    output$recommendation <- renderUI({
      c <- calc()
      if (c$ltv_cac < 3) {
        recommendation_box(sprintf("LTV:CAC is only %.1f:1 \u2014 growth is being bought, not earned. Shift budget from paid marketing to referral / network-effect mechanics to raise q and lower CAC.", c$ltv_cac))
      } else if (input$network < 0.5) {
        recommendation_box("Fund referral loops and shareable 'applicability reports' to raise network-effect strength \u2014 the cheapest, most durable growth lever for a niche B2C launch.")
      } else {
        recommendation_box(sprintf("Growth is efficient (LTV:CAC %.1f:1) and virality is strong. Protect the %d\u00d7 spike readiness with the resilience/cost panels, then expand market type once the niche saturates.",
                                   c$ltv_cac, HUBERMAN_SPIKE_MULTIPLIER))
      }
    })

    output$methodology <- renderUI(HTML(
      "<p><b>Model \u2014 Bass Diffusion (Frank Bass, 1969):</b></p>
       <p style='font-family:monospace'>new(t) = (p + q\u00b7N(t)/M) \u00b7 (M \u2212 N(t))</p>
       <ul>
       <li><b>p</b> = innovation coefficient (marketing / external pull).</li>
       <li><b>q</b> = imitation coefficient (word-of-mouth / <b>network effects</b>) \u2014 the S-curve engine.</li>
       <li><b>M</b> = market potential (TAM), set by market type.</li>
       <li><b>Huberman spike:</b> temporary Gaussian surge in p (viral podcast mention) \u2014 the ISE-proposal stress scenario.</li>
       <li>Ties to <b>Module 2</b> (Diffusion of Innovation / S-curve) + MIATE's ratified 10K\u21921M milestones (stars).</li>
       <li><b>Real anchor:</b> Stanford AI Index newly-funded-company counts show macro market momentum.</li>
       </ul>"))

    output$export_note <- renderUI({ c <- calc(); HTML(sprintf(
      "<small>Scenario: %s, marketing %s, network %s, Huberman=%s \u2192 %s users by month %d.</small>",
      input$mkt, money(input$mspend), pct(input$network),
      if (isTRUE(input$huberman)) "on" else "off", num(c$users_end), input$horizon)) })

    output$dl <- downloadHandler(
      filename = function() "panel9_diffusion_scenario.csv",
      content = function(file) {
        c <- calc()
        write.csv(data.frame(month = c$months, cumulative_users = c$N,
                             new_users = c$new), file, row.names = FALSE)
      })

    output$benchmark_caption <- renderUI(HTML(
      "<small>A rising tide of new AI companies signals expanding market demand \u2014 the macro context for MIATE's diffusion curve.</small>"))

    output$benchmark_chart <- renderPlotly({
      if (is.null(comp_df)) return(plotly_empty())
      p <- plot_ly()
      ents <- list(c("World", INK), c("United States", ACCENT),
                   c("China", DANGER), c("Europe", ACCENT_2))
      for (e in ents) {
        sub <- comp_df[comp_df$entity == e[1], ]; sub <- sub[order(sub$year), ]
        p <- add_trace(p, x = sub$year, y = sub$companies, type = "scatter",
                       mode = "lines+markers", name = e[1],
                       line = list(color = e[2], width = 2.5),
                       marker = list(color = e[2]))
      }
      c1_layout(p, 320, "Year", "New AI companies funded")
    })
  })
}
