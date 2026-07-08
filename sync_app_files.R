# =============================================================================
# Copies the team's R/Shiny app (panels + modules + data) from ../RStudio_Final
# into THIS shinyapps_deploy folder, so the bundle uploaded to shinyapps.io is
# fully self-contained.
#
# Run once (and again whenever a teammate updates a panel):
#     setwd("<this shinyapps_deploy folder>")
#     source("sync_app_files.R")
#
# It NEVER overwrites app.R, R/auth.R, R/credentials.R, or the deploy docs —
# only the panels/modules/data are refreshed.
# =============================================================================

SRC <- normalizePath(file.path("..", "RStudio_Final"), mustWork = TRUE)

copy_into <- function(rel_files, subdir) {
  dir.create(subdir, showWarnings = FALSE, recursive = TRUE)
  for (f in rel_files) {
    src <- file.path(SRC, subdir, f)
    if (!file.exists(src)) { cat("  ! missing:", src, "\n"); next }
    file.copy(src, file.path(subdir, f), overwrite = TRUE)
    cat("  +", subdir, "/", f, "\n")
  }
}

# R/ panels (NOT auth.R / credentials.R — those are ours)
copy_into(c("miate_assumptions.R", "shared_theme.R", "data_loader.R",
            "exec_summary.R", "panel_7_ai_investment.R",
            "panel_9_product_diffusion.R", "panel_10_cloud_cost.R"), "R")

# team modules
copy_into(c("finance_panel_module_TRACY.R", "governance_panel_module_FINAL.R",
            "devops_panel_module.R", "adoption_panel_module_ANASTASIA.R"), "modules")

# data
copy_into(c("dataset.json", "global_ai_investment_ourworldindata.csv",
            "cloud_outages_dataset.csv", "governance_baseline.csv",
            "number_new_ai_companies.csv"), "data")

cat("\nSync complete. Folder is self-contained for rsconnect::deployApp().\n")
