# =============================================================================
# CRIMSON ONE — MIATE INTEGRATED EXECUTIVE DASHBOARD  (shinyapps.io deploy)
# Extra Credit 2 wrapper: adds a SIGN UP / LOG IN gate in front of the full
# integrated dashboard, then deploys to shinyapps.io for a public URL.
#
# This file mirrors RStudio_Final/app.R but:
#   (1) sources R/auth.R and gates the whole app behind login, and
#   (2) is self-contained (panels + data are copied in by sync_app_files.R).
#
# Deploy:  see DEPLOY_STEP_BY_STEP.md   (rsconnect::deployApp())
# Local :  open in RStudio, click "Run App"
# =============================================================================

library(shiny)
library(shinythemes)
library(tidyverse)
library(jsonlite)
library(scales)
library(ggplot2)
library(plotly)
library(htmltools)
library(digest)

# ---- Auth + Miller's shared infrastructure (order matters) ------------------
source("R/auth.R",                       local = FALSE)
source("R/miate_assumptions.R",          local = FALSE)
source("R/shared_theme.R",               local = FALSE)
source("R/data_loader.R",                local = FALSE)
source("R/panel_7_ai_investment.R",      local = FALSE)
source("R/panel_9_product_diffusion.R",  local = FALSE)
source("R/panel_10_cloud_cost.R",        local = FALSE)
source("R/exec_summary.R",               local = FALSE)

# ---- Team panel modules -----------------------------------------------------
source("modules/finance_panel_module_TRACY.R",       local = FALSE)
source("modules/governance_panel_module_FINAL.R",    local = FALSE)
source("modules/devops_panel_module.R",              local = FALSE)
source("modules/adoption_panel_module_ANASTASIA.R",  local = FALSE)

DATA_DIR <- "data"

# ---- The authenticated dashboard UI (identical to RStudio_Final/app.R) ------
dashboard_ui <- function() {
  tagList(
    wellPanel(
      fluidRow(
        column(3, tags$b("GLOBAL LINKING VARIABLES"),
                  tags$br(), tags$small("These sliders affect multiple panels simultaneously")),
        column(4, sliderInput("g_adoption", "Adoption Rate (data flywheel)",
                              min = 0, max = 1, value = 0.35, step = 0.01)),
        column(5, sliderInput("g_users", "Active Users (baseline)",
                              min = 10000, max = 1000000,
                              value = unname(USER_MILESTONES["2"]),
                              step = 10000, sep = ","))
      )
    ),
    tabsetPanel(
      id = "maintab",
      tabPanel("Exec Summary", value = "exec",
               br(), exec_summary_body_ui("exec")),
      tabPanel("Panels 1\u20132 \u00b7 Finance", value = "fin",
               br(), financePanelUI("finance")),
      tabPanel("Panels 3\u20134 \u00b7 Governance", value = "gov",
               br(), governancePanelUI("governance")),
      tabPanel("Panels 5\u20136 \u00b7 Dev/Ops & Resilience", value = "ops",
               br(), devopsPanelUI("devops")),
      tabPanel("Panel 7 \u00b7 AI Investment", value = "p7",
               br(),
               sidebarLayout(
                 sidebarPanel(width = 3, panel7_sidebar_ui("p7")),
                 mainPanel(width = 9, panel7_body_ui("p7"))
               )),
      tabPanel("Panel 8 \u00b7 Org Adoption", value = "p8",
               br(), adoptionPanelUI("adoption")),
      tabPanel("Panel 9 \u00b7 Product Diffusion", value = "p9",
               br(),
               sidebarLayout(
                 sidebarPanel(width = 3, panel9_sidebar_ui("p9")),
                 mainPanel(width = 9, panel9_body_ui("p9"))
               )),
      tabPanel("Panel 10 \u00b7 Cloud Cost (Extra Credit)", value = "p10",
               br(),
               sidebarLayout(
                 sidebarPanel(width = 3, panel10_sidebar_ui("p10")),
                 mainPanel(width = 9, panel10_body_ui("p10"))
               ))
    )
  )
}

# =============================================================================
# UI  — a thin shell; the body swaps between the auth screen and the dashboard
# =============================================================================
ui <- fluidPage(
  theme = shinytheme("cosmo"),
  c1_css(),
  titlePanel(tags$div(
    tags$h2("\u2601\ufe0f Crimson One \u00b7 MIATE Integrated Executive Dashboard"),
    tags$small("CSCI S-176 Capstone \u00b7 All 9 panels + extra credit \u00b7 One application")
  )),
  uiOutput("gate"),          # shows login OR dashboard
  uiOutput("signout_bar")    # shows "signed in as..." once logged in
)

# =============================================================================
# SERVER
# =============================================================================
server <- function(input, output, session) {

  auth_state <- reactiveValues(user = NULL)

  # ---- Gate: render login screen until authenticated, then the dashboard ---
  output$gate <- renderUI({
    if (is.null(auth_state$user)) auth_ui() else dashboard_ui()
  })

  output$signout_bar <- renderUI({
    if (is.null(auth_state$user)) return(NULL)
    div(style = "text-align:right; margin-top:-52px; margin-bottom:8px;",
        tags$small(paste0("Signed in as ", auth_state$user$name, "  ")),
        actionLink("signout", "Sign out"))
  })

  observeEvent(input$signout, { auth_state$user <- NULL })

  # ---- Login ---------------------------------------------------------------
  observeEvent(input$login_btn, {
    res <- authenticate(input$login_email, input$login_pw)
    if (isTRUE(res$ok)) {
      auth_state$user <- list(email = tolower(trimws(input$login_email)),
                              name = res$name)
    } else {
      output$login_msg <- renderUI(
        div(style = "color:#C0392B;", "Invalid email or password."))
    }
  })

  # ---- Sign up -------------------------------------------------------------
  observeEvent(input$signup_btn, {
    if (!identical(input$su_pw, input$su_pw2)) {
      output$signup_msg <- renderUI(
        div(style = "color:#C0392B;", "Passwords do not match."))
      return()
    }
    res <- register_user(input$su_email, input$su_pw, input$su_name)
    col <- if (isTRUE(res$ok)) "#16A085" else "#C0392B"
    output$signup_msg <- renderUI(div(style = paste0("color:", col, ";"), res$msg))
  })

  # ---- Global linking reactive (only meaningful after login) ---------------
  global <- reactive({
    list(adoption = input$g_adoption %||% 0.35,
         users    = input$g_users %||% unname(USER_MILESTONES["2"]))
  })

  # ---- Panel servers (safe to register once; UI appears after login) -------
  financePanelServer("finance")
  governancePanelServer("governance", data_dir = DATA_DIR)
  devopsPanelServer("devops",         data_dir = DATA_DIR)
  adoptionPanelServer("adoption")
  panel7_server("p7",   global = global)
  panel9_server("p9",   global = global)
  panel10_server("p10", global = global)
  exec_summary_server("exec", global = global)
}

shinyApp(ui, server)
