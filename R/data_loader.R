# =============================================================================
# Loads the real Stanford AI Index datasets (via Our World in Data) that anchor
# Panel 7 and provide a benchmark for Panel 9. R replica of data_loader.py.
#
# CSVs live in ../data (one level up from the rstudio folder). Falls back to a
# local data/ copy if present.
#
# Source (pulled 2026-07-07, real published figures, not MIATE's own data --
# MIATE is pre-launch and has no operating history of its own):
#   https://ourworldindata.org/grapher/private-investment-in-artificial-intelligence
#   https://ourworldindata.org/grapher/newly-funded-artificial-intelligence-companies
# =============================================================================

.find_data <- function(fname) {
  candidates <- c(
    file.path("..", "data", fname),   # rstudio/ -> ../data
    file.path("data", fname),         # local copy
    file.path("..", "..", "data", fname)
  )
  hit <- candidates[file.exists(candidates)]
  if (length(hit) == 0) {
    stop(sprintf("Could not find %s in: %s", fname,
                 paste(normalizePath(candidates, mustWork = FALSE), collapse = " | ")))
  }
  hit[1]
}

load_ai_investment <- function() {
  read.csv(.find_data("global_ai_investment_ourworldindata.csv"),
           stringsAsFactors = FALSE)
}

load_new_ai_companies <- function() {
  read.csv(.find_data("number_new_ai_companies.csv"), stringsAsFactors = FALSE)
}

load_corporate_investment_by_type <- function() {
  read.csv(.find_data("ai_corporate_investment_by_type.csv"),
           stringsAsFactors = FALSE)
}

# World private-AI-investment CAGR (2013->2025) from real data — anchors Panel 7.
world_investment_cagr <- function() {
  df <- load_ai_investment()
  w <- df[df$entity == "World", ]
  w <- w[order(w$year), ]
  first <- w$private_investment[1]
  last  <- w$private_investment[nrow(w)]
  n <- w$year[nrow(w)] - w$year[1]
  (last / first)^(1 / n) - 1
}
