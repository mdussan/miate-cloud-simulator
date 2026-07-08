# ============================================================
# Dev/Ops & Resilience PANEL MODULE — Cloud Capstone Project
# Owner: Jessica
#
# Panel 5 — DevOps & Implementation Simulator (DORA metrics)
# Panel 6 — Resilience & Availability Dashboard (redundancy vs. cost)
#
# Data provenance (say this out loud in the video — MIATE is pre-launch and
# has no operating history of its own):
#   - dataset.json            = REAL historical hosting uptime/response data
#                                (234 providers, 2018). Anchors the "no
#                                redundancy investment yet" starting point.
#   - cloud_outages_dataset.csv = SYNTHETIC/simulated incident data (the file
#                                itself labels every row "Simulated ... for
#                                ML"). Its per-severity incident RATE is not
#                                real (it implies ~200 AWS Critical outages a
#                                month, which is not plausible). Worse: an
#                                ANOVA check found its severity label does NOT
#                                correlate with either revenue loss (p=0.14)
#                                or duration (p=0.80) -- Critical and Low
#                                incidents cost/last about the same in this
#                                file. So it is NOT used to size the
#                                per-severity risk gradient below; that would
#                                be citing noise as signal. It's kept loaded
#                                only as a labeled illustrative artifact.
#   - Incident frequency AND per-severity dollar impact, the DevOps ramp
#     curve, and redundancy/cost multipliers below are [EST] MIATE planning
#     assumptions, benchmarked against public DORA "State of DevOps" tiers
#     where noted [FIRM-EXTERNAL].
#
# This file is a SHINY MODULE (UI + server pair), sourced by app.R and
# dropped into one tab of the combined dashboard. Standalone runner at the
# bottom lets you test this panel by itself.
# ============================================================

library(shiny)
library(tidyverse)
library(jsonlite)
library(scales)
library(plotly)

if (!exists("kpi_card"))      source("R/shared_theme.R", local = FALSE)
if (!exists("TARGET_UPTIME")) source("R/miate_assumptions.R", local = FALSE)

# ------------------------------------------------------------
# DATA LOADING — unchanged contract: data_dir has dataset.json +
# cloud_outages_dataset.csv
# ------------------------------------------------------------
load_devops_data <- function(data_dir = ".") {
  raw_json <- fromJSON(file.path(data_dir, "dataset.json"))
  flatten_provider <- function(provider_name, days_list) {
    tibble(
      provider = provider_name,
      date = names(days_list),
      uptime = map_dbl(days_list, ~ suppressWarnings(as.numeric(.x$uptime))),
      response_ms = map_dbl(days_list, ~ suppressWarnings(as.numeric(.x$response)))
    )
  }
  baseline_raw <- map2_dfr(names(raw_json), raw_json, flatten_provider) %>%
    filter(!is.na(uptime), !is.na(response_ms))

  # cloud_outages_dataset.csv is intentionally NOT loaded here: its severity
  # label doesn't correlate with loss or duration (see file header), so it
  # can't inform the risk model below without smuggling noise in as signal.
  list(
    baseline_raw = baseline_raw,
    baseline_uptime = mean(baseline_raw$uptime),
    baseline_response = mean(baseline_raw$response_ms)
  )
}

# ------------------------------------------------------------
# PANEL 5 — DORA benchmark tiers [FIRM-EXTERNAL: DORA State of DevOps]
# ------------------------------------------------------------
DORA_DEPLOY_ELITE_PER_MONTH  <- 30    # >= ~1/day
DORA_DEPLOY_HIGH_PER_MONTH   <- 4.33  # >= ~1/week
DORA_DEPLOY_MEDIUM_PER_MONTH <- 1     # >= 1/month
DORA_CFR_ELITE_MAX      <- 15  # %
DORA_CFR_MEDIUM_MAX     <- 30  # %
DORA_LEADTIME_ELITE_HOURS  <- 24
DORA_LEADTIME_HIGH_HOURS   <- 168
DORA_LEADTIME_MEDIUM_HOURS <- 720

dora_tier <- function(value, thresholds, higher_is_better) {
  # thresholds = c(elite_cut, high_cut, medium_cut) already ordered by direction
  if (higher_is_better) {
    if (value >= thresholds[1]) "Elite"
    else if (value >= thresholds[2]) "High"
    else if (value >= thresholds[3]) "Medium"
    else "Low"
  } else {
    if (value <= thresholds[1]) "Elite"
    else if (value <= thresholds[2]) "High"
    else if (value <= thresholds[3]) "Medium"
    else "Low"
  }
}
tier_color <- function(tier) switch(tier, Elite = ACCENT_2, High = ACCENT, Medium = WARN, Low = DANGER)
tier_rank  <- function(tier) match(tier, c("Low", "Medium", "High", "Elite"))

# ------------------------------------------------------------
# PANEL 6 — redundancy ladder [EST, informed by common AWS well-architected
# resilience patterns; MIATE has not yet operated at any of these tiers]
# ------------------------------------------------------------
P6_LEVELS <- c("1: Single instance", "2: Multi-AZ", "3: Multi-Region (warm standby)",
               "4: Multi-Region (active-active)", "5: Multi-Cloud (active-active)")
P6_COST_MULT   <- c(1.00, 1.40, 2.20, 3.30, 5.00)
P6_MIN_RTO_MIN <- c(240, 60, 30, 10, 5)
P6_MIN_RPO_MIN <- c(60, 15, 10, 2, 1)
P6_RISK_REDUCTION <- c(1.00, 0.55, 0.30, 0.12, 0.05)
DEVOPS_BASE_INFRA_COST_MONTHLY <- 25000  # [EST] pre-launch baseline compute+storage run-rate

# [EST] MIATE pre-launch incident-frequency AND per-severity dollar-impact
# assumptions (no observed incidents yet). The synthetic outages dataset's
# own severity labels don't differentiate cost or duration (see note above),
# so this ladder is a standard illustrative severity gradient instead.
P6_INCIDENT_RATE_MONTHLY <- c(Critical = 1/12, High = 1/4, Medium = 1, Low = 2)
P6_SEVERITY_LOSS_EST <- c(Critical = 800000, High = 350000, Medium = 120000, Low = 30000)

# ============================================================
# MODULE UI
# ============================================================
devopsPanelUI <- function(id) {
  ns <- NS(id)

  fluidPage(
    tabsetPanel(
      id = ns("ops_tabs"),

      # -------------------- PANEL 5 --------------------
      tabPanel("Panel 5: DevOps & Implementation Simulator",
        br(),
        fluidRow(
          column(4,
            wellPanel(
              sidebar_group("PANEL 5 · DEVOPS SIMULATOR", "DORA metrics"),
              sliderInput(ns("automation"),
                          tip_label("Automation %", "Share of build/test/deploy pipeline that is automated (CI/CD, automated testing, canary/rollback)."),
                          min = 0, max = 100, value = 40, step = 5, post = "%"),
              sliderInput(ns("team_size"),
                          tip_label("Team Size", "Number of engineers contributing to releases. More reviewers/owners raises coverage but adds coordination overhead past a point."),
                          min = 1, max = 30, value = 8, step = 1),
              sliderInput(ns("release_freq"),
                          tip_label("Release Frequency (target deploys/week)", "Target cadence the team is aiming for once automation & practices mature."),
                          min = 0.25, max = 21, value = 3, step = 0.25),
              hr(),
              p(em("Deployment ramp, change failure rate, and lead time are [EST] planning assumptions — MIATE has not deployed to production yet. DORA tier thresholds are the real, published DORA State of DevOps benchmarks."))
            )
          ),
          column(8,
            fluidRow(
              column(3, htmlOutput(ns("p5_kpi1"))), column(3, htmlOutput(ns("p5_kpi2"))),
              column(3, htmlOutput(ns("p5_kpi3"))), column(3, htmlOutput(ns("p5_kpi4")))
            ),
            tags$h4("Deployment frequency trend (12-month ramp)"),
            plotlyOutput(ns("p5_deploy_trend"), height = "320px"),
            tags$h4("DORA scorecard — how close to Elite"),
            plotlyOutput(ns("p5_scorecard"), height = "220px"),
            htmlOutput(ns("p5_recommendation"))
          )
        )
      ),

      # -------------------- PANEL 6 --------------------
      tabPanel("Panel 6: Resilience & Availability Dashboard",
        br(),
        fluidRow(
          column(4,
            wellPanel(
              sidebar_group("PANEL 6 · RESILIENCE", "Redundancy vs. cost"),
              selectInput(ns("redundancy"),
                          tip_label("Redundancy Level", "Architecture tier, from a single instance up to active-active multi-cloud."),
                          choices = P6_LEVELS, selected = P6_LEVELS[2]),
              selectInput(ns("region_strategy"),
                          tip_label("Region Strategy", "Single-region keeps cost low; multi-region/multi-cloud raise uptime and cost together."),
                          choices = c("Single-Region", "Multi-Region", "Multi-Cloud"), selected = "Single-Region"),
              sliderInput(ns("rto"),
                          tip_label("Recovery Time Objective (min)", "Maximum acceptable time to restore service after an incident."),
                          min = 1, max = 240, value = 60, step = 1),
              sliderInput(ns("rpo"),
                          tip_label("Recovery Point Objective (min)", "Maximum acceptable data loss window, measured in minutes since last durable write."),
                          min = 1, max = 60, value = 15, step = 1),
              hr(),
              textOutput(ns("p6_baseline_text")),
              p(em("Baseline uptime = real historical hosting data (234 providers, 2018). Per-severity incident dollar magnitudes are illustrative (from a synthetic ML dataset); incident frequency is a pre-launch [EST], since MIATE has no incident history yet."))
            )
          ),
          column(8,
            fluidRow(
              column(3, htmlOutput(ns("p6_kpi1"))), column(3, htmlOutput(ns("p6_kpi2"))),
              column(3, htmlOutput(ns("p6_kpi3"))), column(3, htmlOutput(ns("p6_kpi4")))
            ),
            tags$h4("Uptime vs. monthly cost across redundancy levels"),
            plotlyOutput(ns("p6_uptime_cost"), height = "340px"),
            tags$h4("Expected monthly risk ($) — severity × redundancy level"),
            plotlyOutput(ns("p6_heatmap"), height = "300px"),
            htmlOutput(ns("p6_insight")),
            htmlOutput(ns("p6_recommendation"))
          )
        )
      )
    )
  )
}

# ============================================================
# MODULE SERVER
# id: must match the id passed to devopsPanelUI()
# data_dir: folder containing dataset.json + cloud_outages_dataset.csv
# ============================================================
devopsPanelServer <- function(id, data_dir = ".") {
  moduleServer(id, function(input, output, session) {

    d <- load_devops_data(data_dir)

    # ================= PANEL 5 =================
    calc5 <- reactive({
      automation <- input$automation
      team       <- input$team_size
      target_wk  <- input$release_freq
      target_mo  <- target_wk * 4.345

      months <- 0:12
      # Automation speeds up how fast the team ramps to its target cadence.
      k <- 0.10 + 0.020 * automation
      deploys_month <- target_mo * (1 - exp(-k * months))

      cfr <- min(max(35 - 0.20 * automation - 0.35 * team, 3), 40)
      lead_time_hours <- min(max(220 - 1.8 * automation - 2.0 * team, 2), 220)

      deploy_tier <- dora_tier(deploys_month[length(deploys_month)],
                               c(DORA_DEPLOY_ELITE_PER_MONTH, DORA_DEPLOY_HIGH_PER_MONTH, DORA_DEPLOY_MEDIUM_PER_MONTH),
                               higher_is_better = TRUE)
      cfr_tier   <- dora_tier(cfr, c(DORA_CFR_ELITE_MAX, DORA_CFR_MEDIUM_MAX, DORA_CFR_MEDIUM_MAX), higher_is_better = FALSE)
      lead_tier  <- dora_tier(lead_time_hours,
                               c(DORA_LEADTIME_ELITE_HOURS, DORA_LEADTIME_HIGH_HOURS, DORA_LEADTIME_MEDIUM_HOURS),
                               higher_is_better = FALSE)
      overall_tier <- c("Low", "Medium", "High", "Elite")[min(tier_rank(deploy_tier), tier_rank(cfr_tier), tier_rank(lead_tier))]

      list(months = months, deploys_month = deploys_month, target_mo = target_mo,
           cfr = cfr, lead_time_hours = lead_time_hours,
           deploy_tier = deploy_tier, cfr_tier = cfr_tier, lead_tier = lead_tier,
           overall_tier = overall_tier)
    })

    output$p5_kpi1 <- renderUI({ c <- calc5(); kpi_card(
      "Deployment Frequency", sprintf("%.0f/mo", c$deploys_month[length(c$deploys_month)]),
      sprintf("DORA tier: %s", c$deploy_tier), tier_color(c$deploy_tier)) })
    output$p5_kpi2 <- renderUI({ c <- calc5(); kpi_card(
      "Change Failure Rate", sprintf("%.0f%%", c$cfr),
      sprintf("DORA tier: %s", c$cfr_tier), tier_color(c$cfr_tier)) })
    output$p5_kpi3 <- renderUI({ c <- calc5(); kpi_card(
      "Lead Time for Change", sprintf("%.0f hrs", c$lead_time_hours),
      sprintf("DORA tier: %s", c$lead_tier), tier_color(c$lead_tier)) })
    output$p5_kpi4 <- renderUI({ c <- calc5(); kpi_card(
      "Overall DORA Tier", c$overall_tier, "weakest of the three metrics", tier_color(c$overall_tier)) })

    output$p5_deploy_trend <- renderPlotly({
      c <- calc5()
      p <- plot_ly()
      p <- add_trace(p, x = c$months, y = c$deploys_month, type = "scatter", mode = "lines",
                     name = "Deploys / month", fill = "tozeroy",
                     line = list(color = ACCENT, width = 3),
                     fillcolor = "rgba(46,134,222,0.10)",
                     hovertemplate = "Month %{x}<br>%{y:.0f} deploys<extra></extra>")
      for (ref in list(list(y = DORA_DEPLOY_ELITE_PER_MONTH, label = "Elite (~1/day)"),
                       list(y = DORA_DEPLOY_HIGH_PER_MONTH, label = "High (~1/wk)"),
                       list(y = DORA_DEPLOY_MEDIUM_PER_MONTH, label = "Medium (~1/mo)"))) {
        p <- add_segments(p, x = 0, xend = max(c$months), y = ref$y, yend = ref$y,
                          line = list(color = MUTED, dash = "dot", width = 1), showlegend = FALSE)
      }
      c1_layout(p, 320, "Month", "Deploys / month")
    })

    output$p5_scorecard <- renderPlotly({
      c <- calc5()
      # Normalize each metric to 0-100 "closeness to Elite" for a shared axis.
      deploy_score <- min(100, 100 * c$deploys_month[length(c$deploys_month)] / DORA_DEPLOY_ELITE_PER_MONTH)
      cfr_score    <- min(100, 100 * (1 - c$cfr / 40))
      lead_score   <- min(100, 100 * (1 - c$lead_time_hours / 220))
      df <- tibble(metric = c("Deployment Frequency", "Change Failure Rate", "Lead Time for Change"),
                   score = c(deploy_score, cfr_score, lead_score),
                   tier = c(c$deploy_tier, c$cfr_tier, c$lead_tier))
      p <- plot_ly(df, x = ~score, y = ~metric, type = "bar", orientation = "h",
                  marker = list(color = sapply(df$tier, tier_color)),
                  text = ~tier, textposition = "outside",
                  hovertemplate = "%{y}: %{x:.0f}/100 (%{text})<extra></extra>")
      p <- layout(p, xaxis = list(range = c(0, 115), title = "Closeness to Elite (0-100)"))
      c1_layout(p, 220, "Closeness to Elite (0-100)", "", legend_h = FALSE)
    })

    output$p5_recommendation <- renderUI({
      c <- calc5()
      weakest <- c("Deployment Frequency", "Change Failure Rate", "Lead Time for Change")[
        which.min(c(tier_rank(c$deploy_tier), tier_rank(c$cfr_tier), tier_rank(c$lead_tier)))]
      recommendation_box(sprintf("Overall DORA tier is <b>%s</b>, capped by <b>%s</b>. Raising Automation %% has the largest simultaneous effect on all three metrics; Team Size mainly helps failure rate and lead time.",
                                 c$overall_tier, weakest))
    })

    # ================= PANEL 6 =================
    output$p6_baseline_text <- renderText({
      sprintf("Real baseline uptime (no redundancy investment): %.2f%% (234 hosting providers, 2018)",
              d$baseline_uptime)
    })

    calc6 <- reactive({
      level_idx <- match(input$redundancy, P6_LEVELS)
      region_cost_mult <- switch(input$region_strategy, "Single-Region" = 1.00, "Multi-Region" = 1.15, "Multi-Cloud" = 1.35)
      region_uptime_bump <- switch(input$region_strategy, "Single-Region" = 0, "Multi-Region" = 0.02, "Multi-Cloud" = 0.03)
      rto_rpo_mult <- 1 + max(0, (60 - input$rto) / 60) * 0.30 + max(0, (15 - input$rpo) / 15) * 0.30

      uptime_by_level <- c(d$baseline_uptime, 99.90, 99.95, 99.99, 99.995)
      uptime_by_level <- pmin(uptime_by_level + region_uptime_bump, 99.999)
      cost_by_level <- DEVOPS_BASE_INFRA_COST_MONTHLY * P6_COST_MULT * region_cost_mult * rto_rpo_mult

      severities <- names(P6_SEVERITY_LOSS_EST)
      risk_matrix <- outer(P6_SEVERITY_LOSS_EST[severities] * P6_INCIDENT_RATE_MONTHLY[severities],
                           P6_RISK_REDUCTION)
      rownames(risk_matrix) <- severities
      colnames(risk_matrix) <- P6_LEVELS
      expected_risk_by_level <- colSums(risk_matrix)

      total_cost_by_level <- cost_by_level + expected_risk_by_level
      optimal_idx <- which.min(total_cost_by_level)

      rto_ok <- P6_MIN_RTO_MIN[level_idx] <= input$rto
      rpo_ok <- P6_MIN_RPO_MIN[level_idx] <= input$rpo

      list(level_idx = level_idx, uptime_by_level = uptime_by_level, cost_by_level = cost_by_level,
           risk_matrix = risk_matrix, expected_risk_by_level = expected_risk_by_level,
           total_cost_by_level = total_cost_by_level, optimal_idx = optimal_idx,
           rto_ok = rto_ok, rpo_ok = rpo_ok,
           uptime_sel = uptime_by_level[level_idx], cost_sel = cost_by_level[level_idx],
           risk_sel = expected_risk_by_level[level_idx])
    })

    output$p6_kpi1 <- renderUI({ c <- calc6(); kpi_card(
      "Uptime at selected level", sprintf("%.3f%%", c$uptime_sel),
      sprintf("SLA target %.1f%%", TARGET_UPTIME * 100),
      if (c$uptime_sel >= TARGET_UPTIME * 100) ACCENT_2 else DANGER) })
    output$p6_kpi2 <- renderUI({ c <- calc6(); kpi_card(
      "Expected Monthly Risk", money(c$risk_sel), "revenue-at-risk across severities", WARN) })
    output$p6_kpi3 <- renderUI({ c <- calc6(); kpi_card(
      "Monthly Infra Cost", money(c$cost_sel), "redundancy + region + RTO/RPO", ACCENT) })
    output$p6_kpi4 <- renderUI({ c <- calc6(); kpi_card(
      "RTO/RPO Compliance", if (c$rto_ok && c$rpo_ok) "Compliant" else "Not Met",
      sprintf("min achievable: %d min RTO / %d min RPO", P6_MIN_RTO_MIN[c$level_idx], P6_MIN_RPO_MIN[c$level_idx]),
      if (c$rto_ok && c$rpo_ok) ACCENT_2 else DANGER) })

    output$p6_uptime_cost <- renderPlotly({
      c <- calc6()
      p <- plot_ly()
      p <- add_trace(p, x = P6_LEVELS, y = c$uptime_by_level, type = "scatter", mode = "lines+markers",
                     name = "Uptime (%)", yaxis = "y1", line = list(color = ACCENT_2, width = 3))
      p <- add_trace(p, x = P6_LEVELS, y = c$cost_by_level, type = "scatter", mode = "lines+markers",
                     name = "Monthly cost ($)", yaxis = "y2", line = list(color = WARN, width = 3))
      p <- add_segments(p, x = P6_LEVELS[c$level_idx], xend = P6_LEVELS[c$level_idx],
                        y = 0, yend = 100, yaxis = "y1",
                        line = list(color = MIATE_COL, dash = "dot"), showlegend = FALSE)
      p <- layout(p,
        yaxis = list(title = "Uptime (%)", range = c(min(c$uptime_by_level) - 0.05, 100)),
        yaxis2 = list(title = "Monthly cost ($)", overlaying = "y", side = "right"),
        xaxis = list(title = ""))
      c1_layout(p, 340)
    })

    output$p6_heatmap <- renderPlotly({
      c <- calc6()
      p <- plot_ly(x = colnames(c$risk_matrix), y = rownames(c$risk_matrix), z = c$risk_matrix,
                  type = "heatmap", colorscale = list(c(0, "#F5F8FB"), c(1, "#C0392B")),
                  hovertemplate = "%{y} severity, %{x}<br>$%{z:,.0f}/mo expected risk<extra></extra>")
      c1_layout(p, 300, "Redundancy level", "Severity", legend_h = FALSE)
    })

    output$p6_insight <- renderUI({
      c <- calc6()
      insight_box(sprintf("Total monthly cost of ownership (infra + expected risk) is minimized at <b>%s</b> (%s/mo). The selected level (<b>%s</b>) runs %s/mo.",
                          P6_LEVELS[c$optimal_idx], money(c$total_cost_by_level[c$optimal_idx]),
                          P6_LEVELS[c$level_idx], money(c$total_cost_by_level[c$level_idx])))
    })

    output$p6_recommendation <- renderUI({
      c <- calc6()
      if (!c$rto_ok || !c$rpo_ok) {
        recommendation_box(sprintf("The selected architecture cannot meet the requested RTO/RPO (needs %d min / %d min, architecture delivers %d min / %d min). Move to a higher redundancy level or relax the objective.",
                                   input$rto, input$rpo, P6_MIN_RTO_MIN[c$level_idx], P6_MIN_RPO_MIN[c$level_idx]))
      } else if (c$level_idx == c$optimal_idx) {
        recommendation_box(sprintf("This is the cost-optimal tier for the current RTO/RPO and region strategy — %.3f%% uptime at %s/mo total cost of ownership.", c$uptime_sel, money(c$total_cost_by_level[c$level_idx])))
      } else if (c$level_idx < c$optimal_idx) {
        recommendation_box(sprintf("Under-invested: moving to %s lowers total cost of ownership by %s/mo (less realized risk more than offsets the extra infra spend).",
                                   P6_LEVELS[c$optimal_idx], money(c$total_cost_by_level[c$level_idx] - c$total_cost_by_level[c$optimal_idx])))
      } else {
        recommendation_box(sprintf("Over-invested for this risk profile: %s would deliver the same RTO/RPO compliance at %s/mo less.",
                                   P6_LEVELS[c$optimal_idx], money(c$total_cost_by_level[c$level_idx] - c$total_cost_by_level[c$optimal_idx])))
      }
    })
  })
}

# ============================================================
# STANDALONE RUNNER — only executes if you source() + run THIS
# file directly (for testing your panel on its own).
# ============================================================
if (sys.nframe() == 0) {
  ui <- fluidPage(
    titlePanel("Dev/Ops & Resilience Simulator — MIATE Cloud Platform"),
    devopsPanelUI("devops")
  )
  server <- function(input, output, session) {
    devopsPanelServer("devops", data_dir = "data")
  }
  shinyApp(ui, server)
}
