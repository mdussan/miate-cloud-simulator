# ============================================================
# Governance & Compliance PANEL MODULE — Cloud Capstone Project
# Owner: Janai
#
# MIATE Cloud Governance + Decision Rights module
# Functions required by integration owner:
#   governancePanelUI(id)
#   governancePanelServer(id, data_dir)
# ============================================================

library(shiny)
library(tidyverse)
library(scales)

# ------------------------------------------------------------
# 1. DATA LOADING
# ------------------------------------------------------------
load_governance_data <- function(data_dir = ".") {

  # Optional: if Anastasia provides a shared data folder, this will use it.
  # If no file exists, the module uses defensible MIATE baseline assumptions.
  baseline_file <- file.path(data_dir, "governance_baseline.csv")

  if (file.exists(baseline_file)) {
    baseline <- read_csv(baseline_file, show_col_types = FALSE)

    # Expected columns if a CSV is used:
    # metric, value
    # baseline_compliance_score, 82
    # baseline_audit_cadence_days, 90
    # baseline_policy_exceptions, 4
    # baseline_audit_findings, 3
    # baseline_security_incidents, 1
    # baseline_training_completion, 92

    get_metric <- function(metric_name, default_value) {
      value <- baseline %>% filter(metric == metric_name) %>% pull(value)
      if (length(value) == 0 || is.na(value[1])) return(default_value)
      as.numeric(value[1])
    }

    return(list(
      baseline_compliance_score = get_metric("baseline_compliance_score", 82),
      baseline_audit_cadence_days = get_metric("baseline_audit_cadence_days", 90),
      baseline_policy_exceptions = get_metric("baseline_policy_exceptions", 4),
      baseline_audit_findings = get_metric("baseline_audit_findings", 3),
      baseline_security_incidents = get_metric("baseline_security_incidents", 1),
      baseline_training_completion = get_metric("baseline_training_completion", 92)
    ))
  }

  # Baseline assumptions for MIATE governance simulation.
  # These represent a Level 3 "Defined" governance model before automation,
  # more frequent audits, and expanded AI ethics review are applied.
  list(
    baseline_compliance_score = 82,
    baseline_audit_cadence_days = 90,
    baseline_policy_exceptions = 4,
    baseline_audit_findings = 3,
    baseline_security_incidents = 1,
    baseline_training_completion = 92
  )
}

# ------------------------------------------------------------
# 2. SIMULATION LOGIC
# ------------------------------------------------------------
simulate_governance <- function(d,
                                audit_frequency_pct,
                                review_board_size,
                                automation_pct,
                                privacy_review_pct) {

  # Design logic:
  # - Increasing audit frequency improves visibility and control correction.
  # - Larger AI Ethics Review Board improves review capacity, but benefit is capped.
  # - Automation improves policy enforcement and evidence collection.
  # - Privacy review coverage improves HIPAA/GDPR readiness.
  # - Policy exceptions decrease as audit frequency and automation improve.
  # - Audit findings may initially be found through stronger review, but open findings
  #   decrease as automation and governance maturity improve.

  audit_factor <- 1 + (audit_frequency_pct / 100) * 0.10
  board_factor <- 1 + min(review_board_size, 10) / 10 * 0.05
  automation_factor <- 1 + (automation_pct / 100) * 0.12
  privacy_factor <- 1 + (privacy_review_pct / 100) * 0.08

  simulated_compliance_score <- d$baseline_compliance_score *
    audit_factor * board_factor * automation_factor * privacy_factor

  simulated_compliance_score <- min(simulated_compliance_score, 100)

  simulated_exceptions <- d$baseline_policy_exceptions /
    (audit_factor * automation_factor)

  simulated_audit_findings <- d$baseline_audit_findings /
    (automation_factor * privacy_factor)

  simulated_risk_score <- 100 - simulated_compliance_score +
    (simulated_exceptions * 2) +
    (simulated_audit_findings * 3) +
    (d$baseline_security_incidents * 5)

  risk_level <- case_when(
    simulated_risk_score < 15 ~ "Low",
    simulated_risk_score < 30 ~ "Moderate",
    simulated_risk_score < 45 ~ "High",
    TRUE ~ "Critical"
  )

  maturity_level <- case_when(
    simulated_compliance_score >= 95 & automation_pct >= 70 ~ "Level 5 - Optimized",
    simulated_compliance_score >= 88 & automation_pct >= 40 ~ "Level 4 - Managed",
    simulated_compliance_score >= 75 ~ "Level 3 - Defined",
    simulated_compliance_score >= 60 ~ "Level 2 - Developing",
    TRUE ~ "Level 1 - Initial"
  )

  readiness <- case_when(
    simulated_compliance_score >= 90 & risk_level %in% c("Low", "Moderate") ~ "Ready to Scale",
    simulated_compliance_score >= 80 ~ "Scale with Controls",
    TRUE ~ "Remediation Needed"
  )

  list(
    simulated_compliance_score = simulated_compliance_score,
    simulated_exceptions = max(simulated_exceptions, 0),
    simulated_audit_findings = max(simulated_audit_findings, 0),
    simulated_risk_score = simulated_risk_score,
    risk_level = risk_level,
    maturity_level = maturity_level,
    readiness = readiness
  )
}

# ============================================================
# MODULE UI
# ============================================================
governancePanelUI <- function(id) {
  ns <- NS(id)

  fluidPage(
    tags$head(
      tags$style(HTML("\n        .gov-card {background: #FFFFFF; border: 1px solid #E5E7EB; border-radius: 14px; padding: 16px; margin-bottom: 14px; box-shadow: 0 2px 8px rgba(15, 23, 42, .06);}\n        .gov-kpi {background: #FFFFFF; border-left: 6px solid #1E2761; border-radius: 12px; padding: 14px; min-height: 98px; margin-bottom: 12px; box-shadow: 0 2px 8px rgba(15, 23, 42, .06);}\n        .gov-kpi h3 {margin-top: 0; margin-bottom: 4px; color: #111827; font-weight: 800;}\n        .gov-kpi p {margin-bottom: 0; color: #64748B;}\n        .gov-section-title {font-size: 18px; font-weight: 700; color: #111827; margin-bottom: 8px;}\n        .gov-node {background: #F8FAFC; border: 1px solid #CBD5E1; border-radius: 12px; padding: 12px; min-height: 105px; margin-bottom: 10px;}\n        .gov-node-title {font-weight: 800; color: #1E2761;}\n        .gov-node-body {font-size: 12px; color: #475569; margin-top: 5px;}\n        .gov-insight {background: #F8F5FF; border-left: 5px solid #7B2CBF; border-radius: 10px; padding: 14px; color: #111827;}\n      "))
    ),

    h2("Governance & Compliance Simulator — MIATE Cloud Platform"),
    p("This module converts MIATE governance into measurable executive indicators: compliance readiness, policy exceptions, audit findings, risk level, maturity, and decision rights."),

    tabsetPanel(
      tabPanel("Panel 3: Cloud Governance Dashboard",
        fluidRow(
          column(4,
            wellPanel(
              h4("Simulation Inputs"),
              sliderInput(ns("audit_frequency"), "Increase audit frequency (%):",
                          min = 0, max = 100, value = 30, step = 10),
              sliderInput(ns("board_size"), "AI Ethics Review Board size:",
                          min = 1, max = 10, value = 5, step = 1),
              sliderInput(ns("automation_pct"), "Policy automation / evidence collection (%):",
                          min = 0, max = 100, value = 40, step = 10),
              sliderInput(ns("privacy_review_pct"), "Privacy review coverage (%):",
                          min = 0, max = 100, value = 75, step = 5),
              hr(),
              p(strong("Baseline governance state:")),
              textOutput(ns("baseline_text"))
            )
          ),
          column(8,
            fluidRow(
              column(3, div(class = "gov-kpi", h3(textOutput(ns("out_score"))), p("Compliance Score"))),
              column(3, div(class = "gov-kpi", h3(textOutput(ns("out_risk"))), p("Risk Level"))),
              column(3, div(class = "gov-kpi", h3(textOutput(ns("out_maturity"))), p("Governance Maturity"))),
              column(3, div(class = "gov-kpi", h3(textOutput(ns("out_readiness"))), p("Executive Readiness")))
            ),
            plotOutput(ns("compliance_plot"), height = "320px")
          )
        ),
        fluidRow(
          column(6,
            div(class = "gov-card",
              div(class = "gov-section-title", "Governance Structure Rationale"),
              uiOutput(ns("org_structure"))
            )
          ),
          column(6,
            div(class = "gov-card",
              div(class = "gov-section-title", "Executive Recommendations"),
              uiOutput(ns("recommendations"))
            )
          )
        )
      ),

      tabPanel("Panel 4: Decision Rights & Operating Model",
        fluidRow(
          column(4,
            wellPanel(
              h4("Decision Type"),
              selectInput(ns("decision_type"), "Select decision type:",
                          choices = c("Strategic Decisions", "Budget Decisions", "Security Decisions", "Operational Decisions", "AI Ethics Decisions", "Privacy & Compliance Decisions"),
                          selected = "Security Decisions"),
              hr(),
              uiOutput(ns("decision_purpose"))
            )
          ),
          column(8,
            div(class = "gov-card",
              div(class = "gov-section-title", "Approval Workflow"),
              uiOutput(ns("workflow"))
            )
          )
        ),
        fluidRow(
          column(12,
            div(class = "gov-card",
              div(class = "gov-section-title", "RACI / Operating Model"),
              tableOutput(ns("raci_table"))
            )
          )
        ),
        fluidRow(
          column(3, sliderInput(ns("uptime_sla"), "Uptime SLA", min = 99.0, max = 99.99, value = 99.95, step = 0.01, post = "%")),
          column(3, sliderInput(ns("response_target"), "Incident response target", min = 5, max = 60, value = 15, step = 5, post = " min")),
          column(3, sliderInput(ns("escalation_target"), "Escalation target", min = 10, max = 120, value = 30, step = 5, post = " min")),
          column(3, sliderInput(ns("compliance_adherence"), "Compliance adherence", min = 80, max = 100, value = 98, step = 1, post = "%"))
        ),
        fluidRow(
          column(12,
            div(class = "gov-card",
              div(class = "gov-section-title", "Operating Model Insight"),
              uiOutput(ns("operating_insight"))
            )
          )
        )
      )
    )
  )
}

# ============================================================
# MODULE SERVER
# ============================================================
governancePanelServer <- function(id, data_dir = ".") {
  moduleServer(id, function(input, output, session) {

    d <- load_governance_data(data_dir)

    output$baseline_text <- renderText({
      paste0("Compliance score: ", d$baseline_compliance_score,
             " | Audit cadence: every ", d$baseline_audit_cadence_days, " days",
             " | Exceptions: ", d$baseline_policy_exceptions,
             " | Findings: ", d$baseline_audit_findings)
    })

    sim_result <- reactive({
      simulate_governance(
        d,
        input$audit_frequency,
        input$board_size,
        input$automation_pct,
        input$privacy_review_pct
      )
    })

    output$out_score <- renderText(paste0(round(sim_result()$simulated_compliance_score, 1), "%"))
    output$out_risk <- renderText(sim_result()$risk_level)
    output$out_maturity <- renderText(sim_result()$maturity_level)
    output$out_readiness <- renderText(sim_result()$readiness)

    output$compliance_plot <- renderPlot({
      df <- tibble(
        scenario = c("Baseline", "Simulated"),
        compliance_score = c(d$baseline_compliance_score, sim_result()$simulated_compliance_score),
        policy_exceptions = c(d$baseline_policy_exceptions, sim_result()$simulated_exceptions),
        audit_findings = c(d$baseline_audit_findings, sim_result()$simulated_audit_findings)
      ) %>%
        pivot_longer(cols = c(compliance_score, policy_exceptions, audit_findings),
                     names_to = "metric", values_to = "value")

      ggplot(df, aes(x = scenario, y = value, fill = scenario)) +
        geom_col(width = 0.55) +
        facet_wrap(~ metric, scales = "free_y") +
        scale_fill_manual(values = c("Baseline" = "#94A3B8", "Simulated" = "#1E2761")) +
        labs(title = "Governance Metrics: Baseline vs. Simulated", y = NULL, x = NULL) +
        theme_minimal(base_size = 13) +
        theme(legend.position = "none")
    })

    output$org_structure <- renderUI({
      tagList(
        div(class = "gov-node", div(class = "gov-node-title", "Executive Board"), div(class = "gov-node-body", "Owns strategic direction, funding approval, and risk appetite.")),
        div(class = "gov-node", div(class = "gov-node-title", "Cloud Steering Committee"), div(class = "gov-node-body", "Central governance body balancing cloud cost, security, compliance, operations, AI ethics, and business objectives.")),
        fluidRow(
          column(6, div(class = "gov-node", div(class = "gov-node-title", "Security Office"), div(class = "gov-node-body", "IAM, encryption, vulnerability management, security monitoring, and incident response."))),
          column(6, div(class = "gov-node", div(class = "gov-node-title", "Privacy & Compliance Team"), div(class = "gov-node-body", "HIPAA/GDPR readiness, privacy impact assessment, audit evidence, and data deletion controls.")))
        ),
        fluidRow(
          column(6, div(class = "gov-node", div(class = "gov-node-title", "AI Ethics Review Board"), div(class = "gov-node-body", "Bias audits, demographic fairness, model transparency, and confidence-score review."))),
          column(6, div(class = "gov-node", div(class = "gov-node-title", "Operations Team"), div(class = "gov-node-body", "Monitoring, uptime, backup/recovery, performance management, and daily operations.")))
        )
      )
    })

    output$recommendations <- renderUI({
      recs <- c()
      if (sim_result()$simulated_compliance_score < 90) recs <- c(recs, "Increase automated evidence collection and control monitoring before large-scale launch.")
      if (sim_result()$simulated_exceptions > 5) recs <- c(recs, "Review recurring policy exceptions and determine whether standards need adjustment or stronger enforcement.")
      if (sim_result()$simulated_audit_findings > 5) recs <- c(recs, "Create a weekly remediation cadence for open audit findings with clear owners and due dates.")
      if (sim_result()$risk_level %in% c("High", "Critical")) recs <- c(recs, "Escalate current risk level to the Cloud Steering Committee for mitigation funding and prioritization.")
      if (input$board_size < 3) recs <- c(recs, "Increase AI Ethics Review Board coverage because MIATE relies on demographic tagging and confidence scoring.")
      if (length(recs) == 0) recs <- c("Governance is operating within target thresholds. Continue quarterly steering committee reviews and move toward automated Level 4 managed governance.")
      div(class = "gov-insight", tags$ul(lapply(recs, tags$li)))
    })

    decision_map <- reactive({
      list(
        "Strategic Decisions" = list(
          purpose = "Used for market expansion, product scope, cloud region strategy, and major architecture direction.",
          workflow = c("Product / Business Owner", "Cloud Steering Committee", "Executive Board")
        ),
        "Budget Decisions" = list(
          purpose = "Used for cloud spend thresholds, scaling investments, FinOps policy changes, and vendor/tooling decisions.",
          workflow = c("Panel Owner / Product Lead", "Finance Lead", "Cloud Steering Committee", "Executive Board if material")
        ),
        "Security Decisions" = list(
          purpose = "Used for IAM standards, encryption requirements, vulnerability risk acceptance, and security exceptions.",
          workflow = c("Security Office", "Privacy & Compliance Team", "Cloud Steering Committee")
        ),
        "Operational Decisions" = list(
          purpose = "Used for backup schedules, monitoring thresholds, availability targets, response procedures, and routine release decisions.",
          workflow = c("Operations Team", "IT / Cloud Lead", "Cloud Steering Committee for major SLA changes")
        ),
        "AI Ethics Decisions" = list(
          purpose = "Used for demographic-tagging model updates, bias thresholds, explainability requirements, and confidence-score validation.",
          workflow = c("Model Owner", "AI Ethics Review Board", "Cloud Steering Committee")
        ),
        "Privacy & Compliance Decisions" = list(
          purpose = "Used for HIPAA/GDPR analysis, retention rules, data deletion controls, consent changes, and audit evidence requirements.",
          workflow = c("Privacy & Compliance Team", "Security Office", "Cloud Steering Committee", "Executive Board for material regulatory risk")
        )
      )
    })

    output$decision_purpose <- renderUI({
      div(class = "gov-insight", decision_map()[[input$decision_type]]$purpose)
    })

    output$workflow <- renderUI({
      steps <- decision_map()[[input$decision_type]]$workflow
      fluidRow(lapply(seq_along(steps), function(i) {
        column(width = max(2, floor(12 / length(steps))),
               div(class = "gov-node",
                   div(class = "gov-node-title", paste("Step", i)),
                   div(class = "gov-node-body", steps[[i]])))
      }))
    })

    output$raci_table <- renderTable({
      tibble(
        `Decision / Control Area` = c("Cloud strategy and architecture", "HIPAA/GDPR and privacy impact assessment", "AI bias audits and confidence scoring", "IAM, encryption, and security monitoring", "Backup, restore, and uptime management", "Policy exceptions"),
        Accountable = c("Executive Board", "Privacy & Compliance", "AI Ethics Review Board", "Security Office", "Operations Team", "Cloud Steering Committee"),
        Responsible = c("Cloud Steering Committee", "Privacy & Compliance", "AI Ethics Review Board", "Security Office", "Operations Team", "Requesting Function"),
        Consulted = c("Security, Ops, Compliance", "Security, AI Ethics", "Product, Compliance", "Operations, Compliance", "Security", "Security / Compliance as needed"),
        Informed = c("All panel owners", "Cloud Steering Committee", "Executive Board", "Cloud Steering Committee", "Cloud Steering Committee", "Executive Board for high risk")
      )
    }, striped = TRUE, bordered = TRUE, spacing = "s")

    output$operating_insight <- renderUI({
      sla_ready <- input$uptime_sla >= 99.9 && input$response_target <= 15 && input$compliance_adherence >= 95
      insight <- if (sla_ready) {
        "The operating model is aligned to launch readiness targets. Strategic and high-risk decisions escalate through governance, while day-to-day service ownership remains with accountable functional teams."
      } else {
        "The operating model needs tighter SLA or compliance controls before aggressive scaling. Leadership should review response targets, escalation thresholds, and compliance adherence."
      }
      div(class = "gov-insight", insight)
    })
  })
}

# ------------------------------------------------------------
# STANDALONE RUNNER — test your panel on its own
# ------------------------------------------------------------
if (sys.nframe() == 0) {
  ui <- fluidPage(
    titlePanel("Governance & Compliance Simulator — MIATE Cloud Platform"),
    governancePanelUI("governance")
  )
  server <- function(input, output, session) {
    governancePanelServer("governance", data_dir = ".")
  }
  shinyApp(ui, server)
}
