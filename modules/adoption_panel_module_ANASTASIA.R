# ============================================================
# Org Adoption PANEL MODULE (Panel 8) — Cloud Capstone Project
# Owner: Anastasia
#
# Merged from New_R_simulation_adoption_Anastasia.R (colleague's update):
#   - Adoption curve midpoint shifts with readiness (not just amplitude),
#     so slider changes visibly reshape the curve, not just its height.
#   - "Current Month" marker on the curve, via interpolation.
#   - Color-coded readiness zones under the curve (<60 / 60-80 / >80) --
#     valid because the curve's plateau approaches ~readiness% as month->12,
#     so the same cut points describe both the score and the curve.
#   - Restyled tiered insight card (colored left border + tier label).
#
# Two things from that standalone version are NOT carried over:
#   - bslib (bs_theme + value_box): bslib loads Bootstrap 5, but the
#     integrated app already sets a Bootstrap 3 theme once in app.R
#     (shinytheme("cosmo")). A second Bootstrap version nested in one tab
#     doesn't stay scoped to that tab -- it conflicts with the whole page's
#     CSS. KPIs use the shared kpi_card() helper instead (same one every
#     other panel uses), so Panel 8 matches the rest of the dashboard.
#   - install.packages() calls: don't belong in a sourced module file (see
#     app.R's own header comment -- installed once, never in-file).
#
# Converted to SHINY MODULE structure so the integration owner can source()
# this file and drop adoptionPanelUI("adoption") into ONE TAB of the
# combined dashboard. Standalone runner at the bottom for solo testing.
# ============================================================

library(shiny)
library(ggplot2)
library(scales)

if (!exists("kpi_card")) source("R/shared_theme.R", local = FALSE)

# ============================================================
# MODULE UI
# ============================================================
adoptionPanelUI <- function(id) {
  ns <- NS(id)

  fluidPage(

    titlePanel("Panel 8 – Organizational Adoption Dashboard"),

    sidebarLayout(

      sidebarPanel(
        sliderInput(ns("training"), "Training Hours", min = 0, max = 100, value = 50),
        sliderInput(ns("leadership"), "Leadership Engagement", min = 0, max = 10, value = 5),
        sliderInput(ns("communication"), "Communication Effectiveness", min = 0, max = 10, value = 5),
        sliderInput(ns("current_month"), "Current Month (You Are Here)", min = 1, max = 12, value = 6)
      ),

      mainPanel(

        h3("Key Metrics"),

        fluidRow(
          column(3, htmlOutput(ns("kpi_readiness"))),
          column(3, htmlOutput(ns("kpi_resistance"))),
          column(3, htmlOutput(ns("kpi_productivity"))),
          column(3, htmlOutput(ns("kpi_current")))
        ),

        h3("Adoption S-Curve"),
        plotOutput(ns("adoptionPlot"), height = "400px"),

        h3("Narrative Insights"),
        uiOutput(ns("insight"))
      )
    )
  )
}

# ============================================================
# MODULE SERVER
# ============================================================
adoptionPanelServer <- function(id) {
  moduleServer(id, function(input, output, session) {

    readiness <- reactive({
      ((input$training / 100) * 40) +
        ((input$leadership / 10) * 30) +
        ((input$communication / 10) * 30)
    })

    resistance   <- reactive({ 100 - readiness() })
    productivity <- reactive({ readiness() * 0.30 })

    # Readiness shifts both the curve's amplitude and its timing (midpoint),
    # so moving the sliders visibly reshapes the curve, not just its height.
    adoption_curve <- reactive({
      months <- 1:12
      midpoint <- 9 - (readiness() / 100) * 6   # higher readiness -> earlier ramp
      adoption <- 100 / (1 + exp(-0.8 * (months - midpoint)))
      adoption <- adoption * (readiness() / 100)
      data.frame(Month = months, Adoption = adoption)
    })

    # Value of the curve at the selected "current month" marker, via interpolation
    current_point <- reactive({
      df <- adoption_curve()
      approx(df$Month, df$Adoption, xout = input$current_month)$y
    })

    output$kpi_readiness <- renderUI({ kpi_card(
      "Readiness Score", sprintf("%.1f%%", readiness()), "training + leadership + communication", ACCENT) })
    output$kpi_resistance <- renderUI({ kpi_card(
      "Resistance Index", sprintf("%.1f%%", resistance()), "100% − readiness", DANGER) })
    output$kpi_productivity <- renderUI({ kpi_card(
      "Productivity Improvement", sprintf("%.1f%% increase", productivity()), "readiness × 0.30", ACCENT_2) })
    output$kpi_current <- renderUI({ kpi_card(
      sprintf("Adoption @ Month %d", input$current_month), sprintf("%.1f%%", current_point()),
      "you are here", MIATE_COL) })

    output$adoptionPlot <- renderPlot({
      df <- adoption_curve()
      r  <- round(readiness(), 1)

      ggplot(df, aes(Month, Adoption)) +
        annotate("rect", xmin = -Inf, xmax = Inf, ymin = 0,  ymax = 60,  alpha = 0.08, fill = DANGER) +
        annotate("rect", xmin = -Inf, xmax = Inf, ymin = 60, ymax = 80,  alpha = 0.08, fill = WARN) +
        annotate("rect", xmin = -Inf, xmax = Inf, ymin = 80, ymax = 100, alpha = 0.08, fill = ACCENT_2) +
        geom_line(linewidth = 1.5, color = INK) +
        geom_point(size = 3, color = INK) +
        geom_point(data = data.frame(Month = input$current_month, Adoption = current_point()),
                   color = DANGER, size = 5) +
        scale_y_continuous(labels = scales::percent_format(scale = 1), limits = c(0, 100)) +
        labs(title = "Adoption S-Curve", subtitle = paste0("Readiness Score: ", r, "%"),
             x = "Month", y = "Adoption") +
        theme_minimal(base_size = 14) +
        theme(plot.title = element_text(face = "bold"), panel.grid.minor = element_blank())
    }, res = 120)

    output$insight <- renderUI({
      r <- readiness()

      if (r >= 80) {
        tier <- "High Readiness"; accent <- ACCENT_2
        message <- paste("The organization demonstrates high readiness for change.",
                         "Rapid adoption and low resistance are expected.",
                         "Productivity improvements should be realized quickly.")
      } else if (r >= 60) {
        tier <- "Moderate Readiness"; accent <- WARN
        message <- paste("The organization shows moderate readiness.",
                         "Additional communication and training efforts are recommended",
                         "to accelerate adoption and reduce resistance.")
      } else {
        tier <- "Low Readiness"; accent <- DANGER
        message <- paste("The organization is not fully prepared for implementation.",
                         "High resistance and slow adoption are likely.",
                         "Management should focus on leadership engagement,",
                         "training, and communication before proceeding.")
      }

      div(
        style = paste0("border-left: 6px solid ", accent, "; background-color: ", CARD_BG, "; ",
                       "padding: 16px 20px; border-radius: 6px; margin-top: 8px;"),
        tags$div(style = paste0("font-weight: 700; color: ", accent, "; font-size: 13px; ",
                                "letter-spacing: 0.6px; text-transform: uppercase; margin-bottom: 6px;"), tier),
        tags$p(style = paste0("font-size: 16px; line-height: 1.5; margin: 0; color: ", INK, ";"), message)
      )
    })

    # Expose readiness so the integration dashboard can LINK
    # adoption to cost/uptime if desired (linking variables).
    return(readiness)
  })
}

# ============================================================
# STANDALONE RUNNER — test this panel by itself
# ============================================================
if (sys.nframe() == 0) {
  source("R/shared_theme.R")
  ui <- fluidPage(adoptionPanelUI("adoption"))
  server <- function(input, output, session) {
    adoptionPanelServer("adoption")
  }
  shinyApp(ui, server)
}
