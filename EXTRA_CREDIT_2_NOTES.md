# Extra Credit 2 — End-to-End Cloud Product Deployment (MIATE · R/Shiny)

**Student:** Miller Dussan · **Team:** Crimson 1 · **Course:** CSCI S-176
**App:** MIATE Integrated Executive Dashboard (all 9 panels + extra credit, R/Shiny)
**Hosting:** shinyapps.io (managed cloud, free tier) · **Deliverables:** (1) live URL, (2) GitHub link

---

## Deliverable links (fill in after deploy)

| Item | Link |
|---|---|
| Live service URL | https://miate.shinyapps.io/miate-cloud-simulator/ |
| GitHub repository | https://github.com/mdussan/miate-cloud-simulator |
| TA demo login | `grader@harvard.edu` / `cloud2026` |

---

## Why shinyapps.io instead of literally AWS

The prompt names AWS (Elastic Beanstalk / ECS / EC2). Those platforms are
**native to Python**; our team built the simulator in **R/Shiny**, which AWS does
**not** run natively — it would require **containerizing the app in Docker** and
running it on Beanstalk/EC2 (more setup, more failure points, and a small cost
risk). **shinyapps.io** is Posit's **managed cloud** for Shiny — the same
learning objective (a public, managed, scalable HTTPS endpoint), purpose-built
for the R stack, on a **free tier with no credit card**. We therefore document
this as **AWS-equivalent managed hosting**, and include the AWS reference design
below so the cost/security reasoning is fully covered.

---

## 1. Services used

**As-deployed (shinyapps.io managed platform):**

| Component | Role |
|---|---|
| **shinyapps.io (Posit)** | Managed PaaS that builds, hosts, load-balances, and TLS-terminates the Shiny app. Provides the **public HTTPS URL** and auto-sleeps idle apps. |
| **Managed TLS/HTTPS** | Provided automatically by shinyapps.io (`https://…shinyapps.io`). |
| **Container isolation** | Each app runs in an isolated managed container (handled by the platform). |
| **rsconnect (R package)** | The deploy client that bundles and pushes the app from RStudio. |

**Equivalent AWS reference architecture (documented, not deployed):**

| AWS service | Role it would play |
|---|---|
| **Elastic Beanstalk (Docker platform)** | Run the Shiny app from a custom `rocker/shiny` Docker image |
| **Amazon ECR** | Store that Docker image |
| **Application Load Balancer + ACM** | Public HTTPS endpoint + TLS certificate |
| **Amazon EC2 (t3.small)** | Underlying compute |
| **Amazon RDS (PostgreSQL)** | Durable user store (replaces the demo credential store) |
| **CloudWatch** | Metrics, logs, alarms |

---

## 2. Estimated monthly cost

**As-deployed (shinyapps.io Free tier): $0 / month.**
- Free tier: up to **5 applications** and **25 active hours/month**, 1 concurrent
  worker. Sufficient for a class demo + grading. No credit card.

**Equivalent AWS design (if we had containerized it):**

| Service | Config | Est. $/mo |
|---|---|---|
| Elastic Beanstalk (EC2 t3.small) | 1 instance | ~$15–30 |
| Application Load Balancer | 1 ALB (needed for HTTPS) | ~$16–18 |
| RDS PostgreSQL (db.t3.micro) | user store | ~$15–20 |
| ECR + CloudWatch + transfer | light | ~$5–10 |
| **Total** | | **~$50–80/mo** (≈ $0 for 12 mo under Free Tier at low usage) |

The shinyapps.io free tier is materially cheaper and simpler for this workload.

---

## 3. Security assumptions

1. **Authentication required** — the app renders a **sign in / create account**
   screen first; the dashboard UI is only served after successful login
   (`R/auth.R` gate in `app.R`).
2. **No plaintext passwords** — passwords are hashed with **salted SHA-256**
   (`digest` package) and compared by hash; the seed file ships hashes, and
   sign-ups store only the hash in memory.
3. **HTTPS by default** — shinyapps.io serves the app over TLS automatically.
4. **No secrets in the repo** — the app salt can be overridden via the
   `MIATE_AUTH_SALT` environment variable on the platform; `.gitignore` excludes
   local artifacts.
5. **Minimal data** — only a demo email + password hash and public MIATE
   datasets (Stanford AI Index via Our World in Data) are processed; no real PII.
6. **Known simplifications (documented):** the free tier uses an in-memory /
   seeded credential store rather than a managed database, because shinyapps.io
   has an **ephemeral filesystem**. Production would move accounts to RDS/Posit
   Connect with a persistent DB. This is an intentional, disclosed trade-off.

---

## 4. Shutdown / budget-limiting mechanisms

**As-deployed (shinyapps.io):**
- **Free tier = no charges possible** (no card on file); nothing to bill.
- **Active-hours cap (25 h/mo)** — the platform **auto-sleeps** the app when idle,
  which is itself a built-in usage limit.
- **Manual archive/delete:** in the shinyapps.io dashboard → the app →
  **Archive** (stops serving) or **Delete** (removes entirely).
- Or from R:
  ```r
  rsconnect::terminateApp("miate-cloud-simulator")   # stop serving
  # or
  rsconnect::purgeApp("miate-cloud-simulator")        # remove
  ```

**AWS-equivalent (if containerized):** a **$1 AWS Budgets alarm** (already
configured on account 891612541599), single-instance sizing, and
`eb terminate` teardown after grading.

---

## Deployment evidence (screenshots)

**1. Login screen (public URL live).** The app requires sign in / sign up before
the dashboard is served — satisfying the "user-facing web app" requirement. The
address bar shows the public `miate.shinyapps.io` URL.

![Login screen](screenshots/1_login.png)

**2. Panel 7 after login, with the global linking variables.** Once
authenticated, the full integrated dashboard is available; the shared Adoption /
Active-Users sliders drive Panels 7, 10, and the Executive Summary.

![Panel 7 after login](screenshots/2_panel7.png)

**3. shinyapps.io dashboard — application "Running".** Confirms the app is hosted
on Posit's managed cloud (AWS-equivalent managed hosting) with a live, public,
HTTPS endpoint.

![shinyapps.io running](screenshots/3_shinyapps_running.png)

**4. GitHub repository.** Source, README, requirements, and deployment config are
version-controlled and public — satisfying the "GitHub sync" requirement.

![GitHub repository](screenshots/4_github.png)

---

## Notes for the TA
- **Deliverable #1 (URL):** https://miate.shinyapps.io/miate-cloud-simulator/
  with a demo login provided above.
- **Deliverable #2 (GitHub):** repo with `app.R`, `R/`, `modules/`, `data/`,
  README, and this notes file.
- **Auth requirement:** satisfied by the login/sign-up gate.
- **Managed-service requirement:** satisfied by shinyapps.io (Posit managed
  cloud), documented as AWS-equivalent because the team's R/Shiny stack is not
  natively supported by the AWS PaaS services named in the prompt.
- **Cost:** $0 (free tier, no card).
