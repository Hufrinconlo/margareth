# Margaret dashboard

Research dashboard for UNAL La Paz (Cesar). Scrapes 8 GrupLAC groups
weekly via GitHub Actions, publishes an artifact to the `data` branch,
Shiny app reads it. Repo: Hufrinconlo/margareth (public).

## Critical: margaret is unmaintained (CRAN 0.1.4, 2022)
Two runtime patches in etl/patch_margaret.R, applied via patch_all().
WITHOUT THEM THE PIPELINE SILENTLY RETURNS GARBAGE:
1. dplyr::add_rownames() is defunct -> threw on every researcher, all 131
   mislabelled "CvLAC oculto".
2. CvLACs with no "Formación Académica" section hit rename(1,2) on an empty
   frame and error -> now labelled "Sin información" (~25% of researchers,
   this is real data, not a bug).

## Version pinning
rocker/r-ver:4.5.3 pins R AND the CRAN snapshot (p3m.dev .../2026-04-23).
Do NOT change to :latest. Version drift is what broke margaret, not
Minciencias — GrupLAC's HTML has been stable since 2022.

## Layout
etl/run_etl.R          scrape + httr::GET retry shim + health gate
etl/patch_margaret.R   the two patches
Dockerfile             ETL image (margaret, tidyverse)
Dockerfile.deploy      app + rsconnect image; run the app locally, and deploy
app/app.R              shinydashboard + plotly
app/load_data.R        reads raw.githubusercontent .../data/
diagnostics/           regression tests — run these first when it breaks
.github/workflows/etl.yml   weekly cron, container ghcr.io/hufrinconlo/margaret-etl

## Data shape
margaret.rds: [[1]] groups (8), [[2]] researchers (131), [3:n] ~38 product sheets.
Researchers have semicolon-delimited grupo paired positionally with
semicolon-delimited counts ("A; B" <-> "9; 0").
21 of the 48 product sheets carry `ano`, including articulos (which also has
SJR_Q) and capitulos — so the year slider does apply to more than articulos.
The rest (libros, proyectos, trabajos_dirigidos, ...) cannot be year-filtered
and the value boxes label themselves "todos los años" when they are not.
Top categories: articulos 364, eventos_cientificos 252, capitulos 207,
proyectos 143, trabajos_dirigidos 126. A softwares sheet exists but is empty,
so it renders "n/d", not 0.

`cursos` carries email addresses in its cell values, which dropping columns
cannot reach. run_etl.R redacts EMAIL_RE across every sheet before the gate
for exactly this reason — without it a good scrape aborts instead of
publishing.

## Gates
Two, both abort publishing:
- HIDDEN_THRESHOLD, if the hidden-CvLAC rate spikes. Currently 0% hidden.
  This one caught the add_rownames bug — keep it.
- PII, if an `email` column survives into either artifact. It reads the xlsx
  back off DISK rather than checking `res`: getting_data() writes its own copy
  into getwd(), so the in-memory strip can be correct while the published file
  is not. That is exactly what happened on 2026-09-08.

## Personal data — decisions, not defaults
The `data` branch is public, so everything in the artifact is published, and
the Datos tab now renders every column of every sheet. Each call below was
made deliberately; revisit them as decisions rather than re-deriving them.

- **Researcher emails — STRIPPED.** Decided 2026-09-08, after they were
  published by accident. The PII gate enforces it on every run.
- **Researcher CvLAC urls — PUBLISHED.** Decided 2026-09-11: useful, and
  already public on GrupLAC.
- **Third-party names — PUBLISHED.** Decided 2026-11-30. Covers
  `trabajos_dirigidos$estudiante` (106 student names, beside
  `programa_academico` and `institucion`) and `jurado$Nombre_del_Orientado`.
  Rationale: supervision and thesis authorship are academic record and are
  normally attributed.
  What this commits to, so a future reader does not have to work it out:
  these people did not choose to appear — they are here as a byproduct of a
  supervisor's record — and the gate matches emails only, so nothing enforces
  this either way. If someone exercises their Ley 1581 right to removal, a
  later commit does NOT erase them: add the column to PII_COLS, then delete
  and recreate the branch, as on 2026-09-08.

## Deployment
Live at https://hugorl.shinyapps.io/margaret/ (hugorl, appId 17878520).
Credentials are stored outside the repo in ~/.config/R/rsconnect/.
Deploy from a container on the pinned snapshot, never a bare machine —
rsconnect records whatever package versions the deploying host happens to
have, which is the drift the base-image pin exists to prevent:

    docker run --rm -v "$PWD":/work \
      -v ~/.config/R/rsconnect:/root/.config/R/rsconnect \
      margaret-deploy:latest \
      Rscript -e 'rsconnect::deployApp("/work/app", appName="margaret",
                  account="hugorl", forceUpdate=TRUE)'

shinyapps.io serves a frozen bundle: pushing to GitHub changes nothing there,
only a redeploy does. Data is different — the running app reads the `data`
branch at runtime, so a new ETL artifact appears with no redeploy.

## Topic tags — MANUAL ONLY, deliberately
etl/tag_topics.R tags each researcher with bilingual topics via the Claude API
and writes output/topics.json, which is published to the `data` branch and read
at runtime like the rest of the artifact. The app falls back to terms extracted
from titles whenever that file is absent, so nothing breaks without it.

**Do NOT add this to .github/workflows/etl.yml.** Decided 2026-12-01: it spends
real money on Hugo's own API account and a weekly cron would drain it quietly
for little gain, since tags only change when someone publishes. It is run by
hand when the tags are worth refreshing. Leave the cron alone.

To re-run (needs a key; keep it out of the repo):

    docker run --rm --env-file ~/.config/anthropic/env -e OUT_DIR=/work/output \
      -v "$PWD":/work -w /work --user 1000:1000 \
      ghcr.io/hufrinconlo/margaret-etl:latest Rscript etl/tag_topics.R

Costs ~$0.01 per researcher on Claude Opus 5.5 — $0.61 for all 55 on
2026-12-01. Re-runs are near free: each researcher's title set is hashed and
unchanged ones are copied forward. TAG_LIMIT and TAG_ONLY bound a run while
testing; TAG_MODEL switches model. Opus 5 is NOT cheaper than Opus 5.5
($5/$25 vs $4/$20) — go to Sonnet or Haiku if cost ever matters.

The tags are model-generated and unreviewed. They describe real people, so a
wrong tag is a wrong claim about someone's work; worth an eyeball after a
re-run.

## Open items
- Parked: OECD `Áreas de actuación` from CvLAC row 16 (cache HTML in the
  GET shim, parse offline); service portfolio taxonomy
