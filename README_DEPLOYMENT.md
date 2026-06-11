# U.S. Real-Time Macroeconomic Dashboard — Deployment & Setup Guide

This dashboard compares **first-release ("real-time") economic data** with the
**later-revised values**, so a viewer can see how much, and where, official
statistics get rewritten after the fact. It also includes an isolated
**AI & Jobs** tab built on real BLS Employment Projections.

The design uses a clean split:

- A **local precompute pipeline** (`data_pipeline_local.R`) pulls the raw data
  once and writes small cache files into `data/`.
- The **deployed app** (`app.R`) only *reads* those caches. It never calls FRED
  at runtime, so the live site loads fast and cannot break because of an upstream
  data outage.

Optional live features (the Gemini AI explainer and the live BLS unemployment
series) **degrade gracefully**: if a key or package is missing, that one feature
shows a friendly note and the rest of the app keeps working.

---

## 1. Files to deploy

Put these together in one project folder and deploy the whole folder:

```
your-app/
├── app.R                     # the Shiny app (required)
├── ai_jobs_module.R          # the isolated "AI & Jobs" tab (required)
└── data/                     # prebuilt caches (required)
    ├── latest_series_cache.rds
    ├── revision_panel_cache.rds
    ├── revision_observation_cache.rds
    ├── revision_annual_cache.rds
    ├── pipeline_diagnostics.rds
    └── ai_exposure_index.csv  # OPTIONAL — see Section 6
```

Do **not** deploy:

- `.Renviron` / any file containing API keys (keys go in shinyapps.io settings).
- `data_pipeline_local.R`, `check_cache_quality.R`, or the raw RTDSM Excel files
  (these are local build tools, not needed on the server).

---

## 2. R packages

**Required** (the app will not start without these):

```r
install.packages(c("shiny", "dplyr", "ggplot2", "lubridate", "DT", "tibble"))
```

**Optional** (enable the live extras; the app runs fine without them):

```r
# Gemini AI explainer:
install.packages("ellmer")
# Live BLS API v2 (POST). Without httr, the app falls back to the keyless v1 GET:
install.packages(c("httr", "jsonlite"))
```

The optional packages are called with `::` (e.g. `ellmer::chat_google_gemini()`),
never attached with `library()`. That is deliberate: a missing optional package
cannot crash app startup — it only disables its own feature.

---

## 3. Build the data caches (run locally, once)

The pipeline needs a free **FRED API key** (from the St. Louis Fed). It is read
from the environment, never hard-coded:

```r
Sys.getenv("FRED_API_KEY")   # the pipeline reads this
```

Steps:

1. Add your FRED key to your local environment (see Section 4).
2. Run the pipeline:

   ```r
   source("data_pipeline_local.R")
   ```

   This writes the five `.rds` files listed in Section 1 into `data/`.
3. (Recommended) sanity-check the caches:

   ```r
   source("check_cache_quality.R")
   ```

Re-run the pipeline whenever you want to refresh the data, then redeploy.

---

## 4. API keys

There are up to three keys. Only the first two matter for the deployed site;
the FRED key is only needed locally at build time.

| Key              | Used by                         | Needed where        |
|------------------|---------------------------------|---------------------|
| `FRED_API_KEY`   | the local pipeline              | **local only**      |
| `GOOGLE_API_KEY` | Gemini AI explainer (`ellmer`)  | local + shinyapps.io|
| `BLS_API_KEY`    | live unemployment series (v2)   | optional, either    |

`GOOGLE_API_KEY` is a free Google AI Studio key. `BLS_API_KEY` is a free BLS
registration key; **without it the app still pulls the unemployment series**
using the keyless BLS v1 endpoint.

### Locally

```r
usethis::edit_r_environ()   # opens ~/.Renviron
```

Add (no quotes, no spaces around `=`), then restart R:

```
FRED_API_KEY=your_fred_key
GOOGLE_API_KEY=your_google_key
BLS_API_KEY=your_bls_key
```

`.Renviron` is per-user and must never be committed to git.

### On shinyapps.io

Open your app's dashboard → **Settings** → and add the environment variables
`GOOGLE_API_KEY` and (optionally) `BLS_API_KEY`. The site reads them at runtime,
so the keys never live in your code or your repo.

---

## 5. Deploy to shinyapps.io

```r
install.packages("rsconnect")
rsconnect::setAccountInfo(name = "...", token = "...", secret = "...")  # from your account page

rsconnect::deployApp(
  appDir = "path/to/your-app",
  appFiles = c(
    "app.R",
    "ai_jobs_module.R",
    list.files("data", full.names = TRUE)  # includes the .rds caches (+ optional csv)
  )
)
```

After deploy, set the environment variables (Section 4) in the app settings, then
restart the app once so it picks them up.

### What happens if something is missing

| Situation                                   | Behavior                                                        |
|---------------------------------------------|-----------------------------------------------------------------|
| A `.rds` cache file is missing              | A banner explains it; the app does not crash.                   |
| `GOOGLE_API_KEY` or `ellmer` missing        | The "Explain this in plain English" button shows a setup note.  |
| `BLS_API_KEY` / `httr` missing              | Falls back to the keyless BLS v1 GET.                           |
| Live BLS API unreachable                    | Falls back to the app's own cached unemployment series.         |
| `ai_jobs_module.R` fails to load            | The AI & Jobs tab is hidden; all other tabs work normally.      |

---

## 6. The "AI & Jobs" tab — what it claims, and what it does **not**

This tab is built to be **economically honest**. Please keep this framing if you
present it:

- BLS publishes **employment projections** (2023 → 2033 employment levels and
  percent change) by occupation. It does **not** publish a "projected
  unemployment rate by occupation."
- BLS's 10-year projections assume the economy is at **full employment**
  (unemployment equal to its non-inflationary "natural" rate) at the horizon.
  So the tab does **not** invent an AI-driven occupational unemployment rate.

Instead the tab shows:

1. **Projected 2023–33 employment change** for the AI-exposed occupations
   discussed in the BLS Monthly Labor Review article *"Incorporating AI impacts
   in BLS employment projections."* Bars are colored by the **dominant AI
   mechanism** the article describes (substitution-leaning / mixed /
   augmentation-leaning). All figures are real, public-domain BLS data and are
   embedded in `ai_jobs_module.R`.
2. The **actual aggregate U.S. unemployment rate** over time (live from the BLS
   API), as the realized counterpart of the full-employment assumption.

**Key concept the tab teaches:** *AI exposure is direction-neutral.* A job can be
highly exposed to AI and still **grow**, if AI mostly **augments** workers
(raising productivity and demand) rather than **substituting** for them. That is
why software developers (very exposed) are projected to grow while customer
service representatives (also exposed) are projected to shrink.

### Optional: turn on the quantitative "exposure vs. direction" map

By default the tab uses the article's qualitative mechanism labels. If you supply
a published **exposure index**, the tab also renders a four-quadrant scatter:
horizontal = how exposed the job is, vertical = its projected employment change.
Top-right = exposed **and** growing (augmentation dominates); bottom-right =
exposed **and** shrinking (substitution dominates).

To enable it, add a file `data/ai_exposure_index.csv` with exactly these columns:

```
soc,exposure
15-1252,4.31
43-4051,3.90
...
```

- `soc` = the SOC occupation code (matches the codes already in the tab).
- `exposure` = a numeric exposure score from a published source. Good choices:
  - **AIOE — AI Occupational Exposure** (Felten, Raj & Seamans), including their
    generative-AI version. This is the measure the BLS article itself cites.
  - **"GPTs are GPTs"** (Eloundou, Manning, Mishkin & Rock) — the share of an
    occupation's tasks exposed to LLMs.

These indices key on O\*NET-SOC codes, so you may need a small **crosswalk** to
the 2018 SOC codes used here; matching will not be 100% complete, and unmatched
occupations simply drop out of the scatter. The numbers are **not** invented in
the code on purpose — drop in a real, citable index to activate the chart.

---

## 7. Honest caveats

- This code was written without access to your actual `.rds` caches, so it has
  **not been run end-to-end**. Test it locally against your real data before the
  demo, and watch for any column-name mismatch against your pipeline output (the
  expected schema is documented in the cache-loading section of `app.R`).
- The Gemini and live-BLS features depend on third-party services that can change
  or rate-limit (BLS v2 is ~500 requests/day). The graceful fallbacks exist for
  exactly this reason.
- The dashboard describes data **revisions** and **projections**; it is not
  investment, policy, or forecasting advice.

---

## 8. Quick checklist

- [ ] Required packages installed.
- [ ] FRED key set locally; pipeline run; five `.rds` files present in `data/`.
- [ ] (Optional) `ellmer` installed and `GOOGLE_API_KEY` set for the AI explainer.
- [ ] (Optional) `data/ai_exposure_index.csv` added to enable the quadrant map.
- [ ] App folder deployed to shinyapps.io with `app.R`, `ai_jobs_module.R`, `data/`.
- [ ] Environment variables set in the shinyapps.io app settings; app restarted.
- [ ] App tested locally against the real caches before presenting.
