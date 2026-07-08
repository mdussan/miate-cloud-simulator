# MIATE Cloud Strategy Simulator ☁️ (R/Shiny)

Interactive **enterprise cloud strategy simulator** for the CSCI S-176 capstone
(Team **Crimson 1**). Users **sign up / log in**, then explore the full
integrated executive dashboard — all 9 panels plus the extra-credit Cloud Cost
panel — backed by real data (Stanford AI Index via Our World in Data).

Built with **R / Shiny + Plotly**. Deployed to **shinyapps.io** (managed cloud).

**Live demo:** `https://<your-account>.shinyapps.io/miate-cloud-simulator/`
**Grader login:** `grader@harvard.edu` / `cloud2026`

---

## Panels

| Tab | Panel | Owner |
|---|---|---|
| Exec Summary | Board-level KPIs + linking-variables loop | Miller |
| Panels 1–2 | Finance | Tracy |
| Panels 3–4 | Governance | Janai |
| Panels 5–6 | Dev/Ops & Resilience | Jessica |
| Panel 7 | AI Investment Explorer (uses global linking vars) | Miller |
| Panel 8 | Org Adoption | Anastasia |
| Panel 9 | Product Diffusion & Market Expansion | Miller |
| Panel 10 | Cloud Cost Management (extra credit) | Miller |

**Global linking variables** (Adoption Rate, Active Users) flow across Panels 7,
10, and the Exec Summary so the model reconciles live.

---

## Run locally (RStudio)

```r
install.packages(c("shiny","shinythemes","tidyverse","jsonlite","scales",
                   "ggplot2","plotly","htmltools","digest","rsconnect"))
source("sync_app_files.R")   # copy panels + data into this folder
shiny::runApp(".")
```

## Deploy to shinyapps.io

See **`DEPLOY_STEP_BY_STEP.md`**. Short version:

```r
source("sync_app_files.R")
# one-time: rsconnect::setAccountInfo(name=..., token=..., secret=...)
source("deploy.R")
```

---

## Structure

```
shinyapps_deploy/
├── app.R                     # entry point: auth gate + integrated dashboard
├── deploy.R                  # rsconnect::deployApp() to shinyapps.io
├── sync_app_files.R          # copies panels/modules/data from ../RStudio_Final
├── make_credentials.R        # (optional) regenerate hashed seed accounts
├── R/
│   ├── auth.R                # sign up / log in (salted SHA-256), auth_ui()
│   ├── credentials.R         # seeded demo accounts (hashes)
│   └── (synced) shared_theme.R, miate_assumptions.R, data_loader.R,
│       exec_summary.R, panel_7/9/10 …
├── modules/  (synced team panels)
├── data/     (synced CSV/JSON)
├── EXTRA_CREDIT_2_NOTES.md   # AWS-equivalent services, cost, security, shutdown
├── DEPLOY_STEP_BY_STEP.md    # full walkthrough
└── .gitignore
```

---

## Team
**Crimson 1** — Jessica Carter, Janai Clabon, Anastasia Jankarashvili,
Tracy Tang, Miller Dussan. CSCI S-176 (Prof. Jeremy Wei; TA Elizabeth Bostick).
