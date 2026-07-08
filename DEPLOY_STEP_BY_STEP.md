# Extra Credit 2 — Step-by-Step Deployment (MIATE R/Shiny → shinyapps.io)

This takes you from zero to a **live public HTTPS URL** with a **login gate**,
plus the GitHub link. Everything runs from **RStudio** (R console) and Git — no
credit card, no AWS. If anything errors, paste me the message and I'll fix it.

> Deliverables: **(1)** the shinyapps.io URL, **(2)** the GitHub repo link.
> Grader demo login: `grader@harvard.edu` / `cloud2026`.

---

## STEP 0 — Open the project in RStudio

In RStudio: **File → Open Project… / Open Files**, or set the working directory
to this folder in the R console:

```r
setwd("C:/Users/miller.dussan/OneDrive - Equinox Gold/Documents 20240831/Personal/Harvard/Advanced Cloud Technology Management Strategies for Enterprise Deployment (CSCI S-176)/Readings/Final Project/shinyapps_deploy")
```

---

## STEP 1 — Install the required R packages (once)

```r
install.packages(c(
  "shiny", "shinythemes", "tidyverse", "jsonlite", "scales",
  "ggplot2", "plotly", "htmltools", "digest", "rsconnect"
))
```

---

## STEP 2 — Make the folder self-contained

This copies the team's panels, modules, and data from `../RStudio_Final` into
this folder (so the upload has everything):

```r
source("sync_app_files.R")
```
You should see a list of files copied into `R/`, `modules/`, and `data/`.

---

## STEP 3 — Test locally (login + all panels)

```r
shiny::runApp(".")
```
- A browser opens. You'll see the **Sign in / Create account** screen.
- Log in with `grader@harvard.edu` / `cloud2026` (or click **Create account**).
- Confirm all tabs load: Exec Summary, Finance, Governance, Dev/Ops, Panel 7,
  Adoption, Panel 9, Panel 10.
- Move the **GLOBAL LINKING VARIABLES** sliders and confirm Panels 7/10/Exec react.
- Close the browser tab / press **Stop** in RStudio when done.

> If a teammate's module errors, paste me the console message — it's usually a
> missing package or a data path, both quick fixes.

---

## STEP 4 — Create a shinyapps.io account & connect it (once)

1. Go to **https://www.shinyapps.io/** → **Sign up** (free; you can use GitHub or
   Google — no credit card).
2. Pick an **account name** (this becomes part of your URL, e.g. `millerd`).
3. In the shinyapps.io dashboard: top-right **avatar → Tokens → Show → Copy to
   clipboard**. It gives you a line like:
   ```r
   rsconnect::setAccountInfo(name="millerd", token="XXXX", secret="YYYY")
   ```
4. Paste that line into the **RStudio console** and run it. (One-time setup.)

---

## STEP 5 — Deploy 🚀

```r
source("deploy.R")
```
This bundles `app.R`, `R/`, `modules/`, `data/` and pushes to shinyapps.io.
First deploy takes a few minutes (it installs the R packages on their servers).
When it finishes, your browser opens to:

```
https://<your-account>.shinyapps.io/miate-cloud-simulator/
```

✅ That URL is **Deliverable #1**. Test the login there once.

> If deploy fails on a package, paste me the log line — usually one package needs
> adding to the install list in Step 1.

---

## STEP 6 — Push to GitHub (Deliverable #2)

1. Create an empty repo at **https://github.com/new** named
   `miate-cloud-simulator` (no README/gitignore — we have them).
2. In a terminal (RStudio **Terminal** tab or PowerShell), from this folder:

```bash
git init
git add .
git commit -m "MIATE R/Shiny simulator - Extra Credit 2 (auth + shinyapps.io deploy)"
git branch -M main
git remote add origin https://github.com/<YOUR-USERNAME>/miate-cloud-simulator.git
git push -u origin main
```
✅ That repo URL is **Deliverable #2**.

---

## STEP 7 — Capture evidence & finalize notes

Screenshots for submission:
- The **login screen** (public URL visible in the address bar).
- One **panel after login** (e.g., Panel 7 with the global sliders).
- The **shinyapps.io dashboard** showing the app "Running".

Then open `EXTRA_CREDIT_2_NOTES.md` and paste your real **URL** + **GitHub link**
into the table at the top.

---

## STEP 8 — (Optional) stop serving to save your free active-hours

Free tier auto-sleeps when idle, so you don't need to do anything. To fully stop:

```r
rsconnect::terminateApp("miate-cloud-simulator")   # stop serving
# rsconnect::purgeApp("miate-cloud-simulator")     # remove entirely
```
Or in the shinyapps.io dashboard: the app → **Archive** or **Delete**.

---

## Submit
- **URL to demonstrate the service:** the shinyapps.io link (with the demo login).
- **GitHub project link:** `https://github.com/<YOUR-USERNAME>/miate-cloud-simulator`
- **Notes:** `EXTRA_CREDIT_2_NOTES.md` (I can also export it to PDF/DOCX).

---

## Troubleshooting

| Symptom | Fix |
|---|---|
| `could not find function "%||%"` | It's defined in `R/shared_theme.R`; make sure Step 2 (sync) ran |
| A panel tab is blank / errors | Paste me the RStudio console error — usually a missing package or data path |
| Deploy: "application failed to start" | Open the shinyapps.io **Logs** for the app; paste me the last ~20 lines |
| Deploy asks for account | Re-run the `setAccountInfo(...)` line from Step 4 |
| Login always "invalid" | Use `grader@harvard.edu` / `cloud2026`, or create a new account (min 8-char password) |
| Want to redeploy after edits | `source("sync_app_files.R")` then `source("deploy.R")` |
