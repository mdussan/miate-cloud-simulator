# =============================================================================
# Canonical MIATE ("Make It Apply To Me") assumptions — the linking-variables
# contract for Crimson 1 (R / Shiny replica of miate_assumptions.py).
#
# Every panel pulls shared numbers from here so the integrated dashboard
# reconciles (cost <-> uptime <-> adoption).
#
# RATIFICATION STATUS (see TEAM_RATIFICATION_MIATE_Assumptions):
#   [FIRM] = taken directly from the ISE proposal or Worksheet.
#   [EST]  = reasonable estimate/benchmark — team should confirm or override.
# =============================================================================

# --- Company / scenario ------------------------------------------------------
COMPANY  <- "MIATE \u2014 Make It Apply To Me"
TAGLINE  <- "AI that personalizes scientific findings to who you actually are."
HORIZON_YEARS <- 3

# --- Adoption milestones (from ISE proposal 3-year scaling) ------------------
# Users at end of each year (index 1 == year 0). Anchors Panel 9 + revenue.
USER_MILESTONES <- c(`0` = 10000, `1` = 75000, `2` = 350000, `3` = 1000000)
MARKET_TAM_USERS <- 8000000      # [EST] serviceable niche B2C health/science

# --- Monetization (B2C freemium) --------------------------------------------
PAID_CONVERSION   <- 0.06        # [EST] 6% free -> paid (freemium norm 5-8%)
ARPU_PAID_MONTHLY <- 9.99        # [EST] premium tier $/mo
GROSS_MARGIN      <- 0.78        # [EST] SaaS gross margin (benchmark 70-85%)

# --- Unit cost / cloud -------------------------------------------------------
COST_PER_USER_MONTHLY <- 0.42    # [EST] blended cloud cost per active user / mo
TARGET_UPTIME         <- 0.999   # [FIRM] 99.9% SLA (Worksheet capstone target)
P95_API_MS_TARGET     <- 500     # [FIRM] perf requirement at 1M concurrent

# --- "Huberman Effect" viral spike scenario ---------------------------------
HUBERMAN_SPIKE_MULTIPLIER <- 12  # [FIRM] peak DAU multiple (ISE proposal)
HUBERMAN_RETENTION        <- 0.28 # [EST] share of spike users retained 30d

# --- AI investment (Panel 7) baseline ---------------------------------------
AI_SPEND_BASELINE_Y1  <- 1200000 # [EST] $ in year 1
DATA_QUALITY_BASELINE <- 0.65    # [EST] 0..1 index (research corpus quality)

# --- Helpers -----------------------------------------------------------------
annual_revenue <- function(users) {
  paid <- users * PAID_CONVERSION
  paid * ARPU_PAID_MONTHLY * 12
}

users_at_year <- function(t) {
  lo <- floor(t)
  if (lo >= HORIZON_YEARS) return(unname(USER_MILESTONES[as.character(HORIZON_YEARS)]))
  hi <- lo + 1
  frac <- t - lo
  a <- unname(USER_MILESTONES[as.character(lo)])
  b <- unname(USER_MILESTONES[as.character(hi)])
  a + frac * (b - a)
}
