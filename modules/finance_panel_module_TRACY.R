# ============================================================
# Finance Panel Module — MIATE Cloud Capstone
# Owner: Tracy
#
# Panel 1 — Executive Financial Dashboard (CapEx -> OpEx migration case)
# Panel 2 — Value Realization Dashboard (tangible + intangible benefits)
#
# MIATE is a pre-launch startup: there is no historical financial actuals to
# calibrate against. Every dollar figure below is a planning ASSUMPTION, not
# an observed result. Assumptions are tagged the same way the shared
# R/miate_assumptions.R contract tags them:
#   [FIRM] = taken directly from the ISE proposal or Worksheet.
#   [EST]  = reasonable estimate/benchmark the team should confirm or override.
# This module is a SHINY MODULE (UI + server pair), sourced by app.R and
# dropped into one tab of the combined dashboard. Standalone runner at the
# bottom lets you test this panel by itself.
# ============================================================

library(shiny)
library(shinythemes)
library(plotly)

if (!exists("kpi_card"))       source("R/shared_theme.R", local = FALSE)
if (!exists("annual_revenue")) source("R/miate_assumptions.R", local = FALSE)

# ---- Value-realization baseline pools ---------------------------------------
# [EST] MIATE has no headcount/incident/compliance/CSAT history yet (pre-launch).
# These pools size the *maximum* annual dollar exposure each lever acts on, so
# the sliders below (0-100%) translate into a defensible dollar range instead
# of an arbitrary one. Team should confirm/replace once real data exists.
FIN_LABOR_COST_POOL       <- 2000000  # [EST] fully-loaded cost of roles touched by AI/automation productivity gains
FIN_DOWNTIME_RISK_POOL    <- 500000   # [EST] annual revenue-at-risk exposed to downtime (no incidents observed yet)
FIN_COMPLIANCE_COST_POOL  <- 250000   # [EST] annual HIPAA/GDPR audit + manual compliance labor cost
FIN_VALUE_PER_CSAT_POINT  <- 40000    # [EST] $ retention value per +1 CSAT/NPS point (SaaS churn-reduction proxy)

# ============================================================
# MODULE UI
# ============================================================
financePanelUI <- function(id) {
  ns <- NS(id)

  fluidPage(
    theme = shinytheme("cosmo"),

    sidebarLayout(
      sidebarPanel(
        width = 3,
        sidebar_group("PANEL 1 · EXECUTIVE FINANCIAL", "CapEx → OpEx migration case"),
        sliderInput(ns("capex"),
                    tip_label("Initial CapEx (migration investment, $)", "One-time cost to migrate off on-prem infrastructure: re-architecture, dual-run overlap, and setup labor."),
                    min = 50000, max = 2000000, value = 320000, step = 10000, pre = "$", sep = ","),
        sliderInput(ns("opex"),
                    tip_label("Initial OpEx (Year-1 cloud, $/yr)", "Year-1 recurring AWS bill after migration savings are applied."),
                    min = 50000, max = 1000000, value = 216000, step = 6000, pre = "$", sep = ","),
        sliderInput(ns("growth"),
                    tip_label("Annual Growth %", "Workload/user growth compounding cost each year (ties to Panel 9's adoption curve)."),
                    min = 0, max = 100, value = 40, step = 5, post = "%"),
        sliderInput(ns("discount"),
                    tip_label("Discount Rate (WACC), %", "Cost of capital used to discount future cash flows for NPV."),
                    min = 0, max = 20, value = 10, step = 0.5, post = "%"),
        sliderInput(ns("savings_pct"),
                    tip_label("Cloud Migration Savings %", "Cost reduction vs. the on-prem baseline the cloud OpEx replaces (right-sizing, reserved capacity, elasticity)."),
                    min = 0, max = 80, value = 30, step = 5, post = "%"),
        tags$hr(),
        sidebar_group("PANEL 2 · VALUE REALIZATION", "Tangible + intangible benefits"),
        sliderInput(ns("productivity"),
                    tip_label("Productivity gains", "Engineering/research time saved by automation, as a share of the affected labor cost pool."),
                    min = 0, max = 30, value = 12, step = 1, post = "%"),
        sliderInput(ns("downtime"),
                    tip_label("Downtime reduction", "Reduction in downtime-driven revenue-at-risk from better resilience (ties to Panel 6)."),
                    min = 0, max = 90, value = 50, step = 5, post = "%"),
        sliderInput(ns("compliance"),
                    tip_label("Compliance savings", "Audit and manual-compliance labor cost avoided by automated evidence collection (ties to Panel 3)."),
                    min = 0, max = 100, value = 40, step = 5, post = "%"),
        sliderInput(ns("csat"),
                    tip_label("Customer satisfaction gain (points)", "Expected CSAT/NPS point lift, monetized via an industry retention-value proxy."),
                    min = 0, max = 20, value = 8, step = 1)
      ),

      mainPanel(
        width = 9,
        tabsetPanel(
          id = ns("fin_tabs"),

          # -------------------- PANEL 1 --------------------
          tabPanel("Panel 1: Executive Financial",
            br(),
            htmlOutput(ns("p1_header")),
            fluidRow(
              column(2, htmlOutput(ns("p1_kpi1"))), column(2, htmlOutput(ns("p1_kpi2"))),
              column(2, htmlOutput(ns("p1_kpi3"))), column(2, htmlOutput(ns("p1_kpi4"))),
              column(2, htmlOutput(ns("p1_kpi5"))), column(2, htmlOutput(ns("p1_kpi6")))
            ),
            br(),
            fluidRow(
              column(6, tags$h4("CapEx → OpEx composition by year"),
                     plotlyOutput(ns("p1_stacked"), height = "340px")),
              column(6, tags$h4("Cumulative ROI curve"),
                     plotlyOutput(ns("p1_roi_curve"), height = "340px"))
            ),
            htmlOutput(ns("p1_insight")),
            br(),
            tags$h4("5-year cash flow"),
            tableOutput(ns("p1_table")),
            br(),
            tags$details(expander_summary("Methodology & assumption sources"),
                         htmlOutput(ns("p1_methodology")))
          ),

          # -------------------- PANEL 2 --------------------
          tabPanel("Panel 2: Value Realization",
            br(),
            htmlOutput(ns("p2_header")),
            fluidRow(
              column(3, htmlOutput(ns("p2_kpi1"))), column(3, htmlOutput(ns("p2_kpi2"))),
              column(3, htmlOutput(ns("p2_kpi3"))), column(3, htmlOutput(ns("p2_kpi4")))
            ),
            br(),
            fluidRow(
              column(6, tags$h4("ROI trend (cumulative value / investment)"),
                     plotlyOutput(ns("p2_roi_trend"), height = "340px")),
              column(6, tags$h4("Where the value comes from (Year 1)"),
                     plotlyOutput(ns("p2_waterfall"), height = "340px"))
            ),
            tags$h4("Benefit breakdown"),
            tableOutput(ns("p2_table")),
            htmlOutput(ns("p2_narrative")),
            htmlOutput(ns("p2_recommendation")),
            br(),
            tags$details(expander_summary("Methodology & assumption sources"),
                         htmlOutput(ns("p2_methodology")))
          )
        )
      )
    )
  )
}

# ============================================================
# MODULE SERVER
# ============================================================
financePanelServer <- function(id) {
  moduleServer(id, function(input, output, session) {

    # ---- Panel 1 model --------------------------------------------------
    calc1 <- reactive({
      capex    <- input$capex
      opex1    <- input$opex
      g        <- input$growth / 100
      disc     <- input$discount / 100
      save_pct <- input$savings_pct / 100

      years <- 1:5
      # Implied on-prem baseline in Year 1, back-solved from the OpEx the
      # migration savings % says it replaced.
      baseline_y1     <- opex1 / (1 - save_pct)
      onprem_baseline <- baseline_y1 * (1 + g) ^ (years - 1)
      cloud_opex      <- onprem_baseline * (1 - save_pct)
      savings         <- onprem_baseline - cloud_opex
      cum_cf          <- cumsum(savings) - capex

      npv     <- -capex + sum(savings / (1 + disc) ^ years)
      roi_5yr <- (sum(savings) - capex) / capex * 100
      tco_5yr <- capex + sum(cloud_opex)

      cum_savings <- cumsum(savings)
      idx <- which(cum_savings >= capex)[1]
      payback <- if (is.na(idx)) {
        Inf
      } else if (idx == 1) {
        capex / savings[1]
      } else {
        prev <- cum_savings[idx - 1]
        (idx - 1) + (capex - prev) / savings[idx]
      }

      list(capex = capex, opex_y1 = cloud_opex[1], onprem_baseline = onprem_baseline,
           cloud_opex = cloud_opex, savings = savings, cum_cf = cum_cf, npv = npv,
           roi_5yr = roi_5yr, tco_5yr = tco_5yr, payback = payback, years = years)
    })

    output$p1_header <- renderUI(panel_header(
      1, "Executive Financial Dashboard",
      "MIATE's CapEx-to-OpEx migration case — investment, 5-year TCO, NPV, ROI, and payback."))

    output$p1_kpi1 <- renderUI({ c <- calc1(); kpi_card(
      "Year-1 CapEx", money(c$capex), "one-time migration investment", ACCENT) })
    output$p1_kpi2 <- renderUI({ c <- calc1(); kpi_card(
      "Year-1 OpEx", money(c$opex_y1), "recurring cloud cost after savings", ACCENT) })
    output$p1_kpi3 <- renderUI({ c <- calc1(); kpi_card(
      "5-Year TCO", money(c$tco_5yr), "CapEx + 5yr cloud OpEx", MUTED) })
    output$p1_kpi4 <- renderUI({ c <- calc1(); kpi_card(
      "NPV", money(c$npv), sprintf("at %s%% discount rate", input$discount),
      if (c$npv >= 0) ACCENT_2 else DANGER) })
    output$p1_kpi5 <- renderUI({ c <- calc1(); kpi_card(
      "ROI (5yr)", sprintf("%.0f%%", c$roi_5yr), "vs. migration investment",
      if (c$roi_5yr >= 0) ACCENT_2 else DANGER) })
    output$p1_kpi6 <- renderUI({ c <- calc1(); kpi_card(
      "Payback Period", if (is.infinite(c$payback)) "Never" else sprintf("%.1f yrs", c$payback),
      "time to recover CapEx", WARN) })

    output$p1_stacked <- renderPlotly({
      c <- calc1()
      capex_by_year <- c(c$capex, rep(0, 4))
      p <- plot_ly()
      p <- add_trace(p, x = c$years, y = capex_by_year, type = "bar", name = "CapEx",
                     marker = list(color = INK))
      p <- add_trace(p, x = c$years, y = c$cloud_opex, type = "bar", name = "Cloud OpEx",
                     marker = list(color = ACCENT))
      p <- layout(p, barmode = "stack")
      c1_layout(p, 340, "Year", "Annual $")
    })

    output$p1_roi_curve <- renderPlotly({
      c <- calc1()
      x <- c(0, c$years)
      roi_pct <- c(-100, c$cum_cf / c$capex * 100)
      p <- plot_ly()
      p <- add_trace(p, x = x, y = roi_pct, type = "scatter", mode = "lines+markers",
                     name = "Cumulative ROI %", line = list(color = ACCENT_2, width = 3),
                     hovertemplate = "Year %{x}<br>ROI %{y:.0f}%<extra></extra>")
      p <- add_segments(p, x = 0, xend = max(x), y = 0, yend = 0,
                        line = list(color = MUTED, dash = "dot"), showlegend = FALSE)
      c1_layout(p, 340, "Year", "Cumulative ROI (%)")
    })

    output$p1_insight <- renderUI({
      c <- calc1()
      if (c$npv >= 0 && is.finite(c$payback)) {
        insight_box(sprintf("Positive NPV of <b>%s</b> and payback in <b>%.1f years</b>: the migration investment (%s) is recovered well within the 5-year horizon, then compounds into %.0f%% ROI.",
                            money(c$npv), c$payback, money(c$capex), c$roi_5yr))
      } else if (is.infinite(c$payback)) {
        insight_box("At current settings the migration never fully pays back within 5 years — raise Cloud Migration Savings % or lower Initial CapEx.")
      } else {
        insight_box(sprintf("NPV is negative (%s) even though payback occurs at year %.1f — the discount rate is eating the later-year savings. Consider a smaller upfront CapEx or higher migration savings %%.",
                            money(c$npv), c$payback))
      }
    })

    output$p1_table <- renderTable({
      c <- calc1()
      tibble::tibble(
        Year = c(0, c$years),
        `On-Prem Baseline ($)`  = c(NA, round(c$onprem_baseline)),
        `Cloud OpEx ($)`        = c(-c$capex, round(c$cloud_opex)),
        `Annual Savings ($)`    = c(NA, round(c$savings)),
        `Cumulative Cash Flow ($)` = c(-c$capex, round(c$cum_cf))
      )
    }, digits = 0, na = "—")

    output$p1_methodology <- renderUI(HTML(
      "<p><b>Model — CapEx-to-OpEx migration business case:</b></p>
       <ul>
       <li>On-prem baseline is back-solved from Year-1 OpEx and the Migration Savings % (baseline = OpEx / (1 − savings%)), then grown at Annual Growth % thereafter.</li>
       <li><b>NPV</b> discounts each year's savings at the Discount Rate, net of the upfront CapEx.</li>
       <li><b>ROI (5yr)</b> = (cumulative savings − CapEx) / CapEx.</li>
       <li><b>Payback</b> = first year cumulative savings recover the CapEx (linearly interpolated within the year).</li>
       <li><b>Note:</b> MIATE is pre-launch — CapEx, OpEx, and savings % are planning assumptions from the ISE proposal / worksheet, not observed financials.</li>
       </ul>"))

    # ---- Panel 2 model ----------------------------------------------------
    calc2 <- reactive({
      g         <- input$growth / 100
      investment <- calc1()$tco_5yr   # shared investment base: full 5-yr TCO, not just CapEx
      years     <- 1:5

      productivity_y1 <- FIN_LABOR_COST_POOL      * (input$productivity / 100)
      downtime_y1     <- FIN_DOWNTIME_RISK_POOL    * (input$downtime / 100)
      compliance_y1   <- FIN_COMPLIANCE_COST_POOL  * (input$compliance / 100)
      csat_y1         <- FIN_VALUE_PER_CSAT_POINT  * input$csat
      total_y1        <- productivity_y1 + downtime_y1 + compliance_y1 + csat_y1

      productivity <- productivity_y1 * (1 + g) ^ (years - 1)
      downtime     <- downtime_y1     * (1 + g) ^ (years - 1)
      compliance   <- compliance_y1   * (1 + g) ^ (years - 1)
      csat         <- csat_y1         * (1 + g) ^ (years - 1)
      total        <- productivity + downtime + compliance + csat
      cum_value    <- cumsum(total)
      roi_curve    <- cum_value / investment * 100

      total_5yr <- sum(total)
      multiple  <- total_5yr / investment
      zone <- if (multiple < 1) "Underperforming" else if (multiple <= 3) "Expected" else "High-Return"
      zone_color <- if (zone == "Underperforming") DANGER else if (zone == "Expected") WARN else ACCENT_2

      list(years = years, productivity = productivity, downtime = downtime,
           compliance = compliance, csat = csat, total = total, cum_value = cum_value,
           roi_curve = roi_curve, total_5yr = total_5yr, multiple = multiple,
           zone = zone, zone_color = zone_color,
           productivity_y1 = productivity_y1, downtime_y1 = downtime_y1,
           compliance_y1 = compliance_y1, csat_y1 = csat_y1, total_y1 = total_y1)
    })

    output$p2_header <- renderUI(panel_header(
      2, "Value Realization Dashboard",
      "Tangible + intangible benefits of MIATE's cloud platform, monetized against pre-launch planning assumptions."))

    output$p2_kpi1 <- renderUI({ c <- calc2(); kpi_card(
      "Year-1 Total Value", money(c$total_y1), "productivity + downtime + compliance + CSAT", MIATE_COL) })
    output$p2_kpi2 <- renderUI({ c <- calc2(); kpi_card(
      "5-Year Cumulative Value", money(c$total_5yr), "sum across all four levers", ACCENT) })
    output$p2_kpi3 <- renderUI({ c <- calc2(); kpi_card(
      "Value Multiple", sprintf("%.1f×", c$multiple), "5-yr value / 5-yr TCO (Panel 1)",
      c$zone_color) })
    output$p2_kpi4 <- renderUI({ c <- calc2(); kpi_card(
      "Value Realization Zone", c$zone, "underperforming < 1× ≤ expected ≤ 3× < high-return",
      c$zone_color) })

    output$p2_roi_trend <- renderPlotly({
      c <- calc2()
      x <- c(0, c$years)
      roi_pct <- c(0, c$roi_curve)
      p <- plot_ly()
      p <- add_trace(p, x = x, y = roi_pct, type = "scatter", mode = "lines+markers",
                     name = "Cumulative value / investment", fill = "tozeroy",
                     line = list(color = MIATE_COL, width = 3),
                     fillcolor = "rgba(124,58,237,0.10)",
                     hovertemplate = "Year %{x}<br>%{y:.0f}%<extra></extra>")
      p <- add_segments(p, x = 0, xend = max(x), y = 100, yend = 100,
                        line = list(color = MUTED, dash = "dot"), showlegend = FALSE)
      c1_layout(p, 340, "Year", "Cumulative value (% of investment)")
    })

    output$p2_waterfall <- renderPlotly({
      c <- calc2()
      p <- plot_ly(type = "waterfall", orientation = "v",
                   measure = c("relative", "relative", "relative", "relative", "total"),
                   x = c("Productivity", "Downtime Reduction", "Compliance", "Customer Satisfaction", "Total Year-1 Value"),
                   y = c(c$productivity_y1, c$downtime_y1, c$compliance_y1, c$csat_y1, c$total_y1),
                   increasing = list(marker = list(color = ACCENT_2)),
                   totals = list(marker = list(color = INK)),
                   connector = list(line = list(color = MUTED)))
      c1_layout(p, 340, "", "Annual value ($)", legend_h = FALSE)
    })

    output$p2_table <- renderTable({
      c <- calc2()
      tibble::tibble(
        Source = c("Productivity gains", "Downtime reduction", "Compliance savings", "Customer satisfaction", "Total"),
        `Year-1 Value ($)` = round(c(c$productivity_y1, c$downtime_y1, c$compliance_y1, c$csat_y1, c$total_y1)),
        `5-Year Cumulative ($)` = round(c(sum(c$productivity), sum(c$downtime), sum(c$compliance), sum(c$csat), c$total_5yr)),
        `% of Total` = sprintf("%.0f%%", 100 * c(sum(c$productivity), sum(c$downtime), sum(c$compliance), sum(c$csat), c$total_5yr) / c$total_5yr)
      )
    }, digits = 0)

    output$p2_narrative <- renderUI({
      c <- calc2()
      drivers <- c(Productivity = sum(c$productivity), `Downtime reduction` = sum(c$downtime),
                   Compliance = sum(c$compliance), `Customer satisfaction` = sum(c$csat))
      top <- names(drivers)[which.max(drivers)]
      insight_box(sprintf("<b>%s</b> is the largest value driver over 5 years (%s of %s total). Because MIATE is pre-launch, these figures are planning assumptions sized against benchmark cost/risk pools — not observed results — and should be replaced with actuals once the platform has real usage data.",
                          top, money(max(drivers)), money(c$total_5yr)))
    })

    output$p2_recommendation <- renderUI({
      c <- calc2()
      if (c$zone == "Underperforming") {
        recommendation_box("Value realization is below the migration investment over 5 years. Prioritize the downtime-reduction and compliance-savings levers — they compound fastest once automation (Panels 3–6) is in place.")
      } else if (c$zone == "Expected") {
        recommendation_box(sprintf("Value realization is on track (%.1f× investment). Hold current assumptions and revisit once MIATE has 6–12 months of real usage data to replace the [EST] pools above.", c$multiple))
      } else {
        recommendation_box(sprintf("Value realization is strong (%.1f× investment). Validate the top driver against real data as soon as it exists, since a [EST]-only case this large should not be the sole basis for a scaling decision.", c$multiple))
      }
    })

    output$p2_methodology <- renderUI(HTML(sprintf(
      "<p><b>Model — benefit pools × lever sliders:</b></p>
       <ul>
       <li>Each lever (productivity, downtime, compliance, CSAT) is a %% applied to a fixed annual dollar pool, then grown at the same Annual Growth %% used in Panel 1.</li>
       <li><b>Pools (all [EST], pre-launch — no MIATE historicals exist yet):</b> labor cost %s/yr, downtime risk %s/yr, compliance cost %s/yr, %s per CSAT/NPS point.</li>
       <li><b>Value Realization Zone:</b> Underperforming &lt; 1×, Expected 1–3×, High-Return &gt; 3× (5-yr cumulative value / Panel 1's 5-yr TCO).</li>
       <li>Ties to Module 3 IT-value framing; investment base is shared with Panel 1's 5-Year TCO so the two panels reconcile.</li>
       </ul>", money(FIN_LABOR_COST_POOL), money(FIN_DOWNTIME_RISK_POOL),
      money(FIN_COMPLIANCE_COST_POOL), money(FIN_VALUE_PER_CSAT_POINT))))
  })
}

# ============================================================
# STANDALONE RUNNER — Test this panel by itself
# ============================================================
if (sys.nframe() == 0) {
  ui <- fluidPage(
    titlePanel("Finance Panel — Testing (Standalone)"),
    financePanelUI("finance")
  )
  server <- function(input, output, session) {
    financePanelServer("finance")
  }
  shinyApp(ui, server)
}
