# ---------------------------------------------------------------------------
# etl/tag_topics.R  --  bilingual topic tags per researcher, via the Claude API
#
# WHY THIS EXISTS: the dashboard already extracts topics from title words, but
# literal terms cannot cross languages or generalise. Two researchers both work
# on avocado -- one publishes "avocado", the other "aguacate" -- and a search
# for either finds only one of them. Nothing in the battery group's titles says
# "energy", so searching that finds nobody. This step assigns Spanish AND
# English tags at three levels of generality, so the app's plain matching can
# answer "quien trabaja en energia?" without any model at query time.
#
# Run from the repo root:
#   ANTHROPIC_API_KEY=... Rscript etl/tag_topics.R [path/to/margaret.rds]
# With no argument it reads the published artifact off the data branch.
#
# Writes output/topics.json. Researchers whose title set is unchanged since the
# last run are copied over rather than re-tagged, so a weekly run costs close
# to nothing once the first pass is paid for.
# ---------------------------------------------------------------------------

suppressPackageStartupMessages({
  library(httr); library(jsonlite); library(digest)
})

source("app/works.R")

MODEL     <- Sys.getenv("TAG_MODEL", "claude-opus-5-5")
OUT_DIR   <- Sys.getenv("OUT_DIR", "output")
OUT_FILE  <- file.path(OUT_DIR, "topics.json")
DATA_BASE <- "https://raw.githubusercontent.com/Hufrinconlo/margareth/data/"
MAX_TRIES <- 3L

# Spend controls. This calls a paid API, so a run has to be bounded on purpose:
#   TAG_LIMIT=1            stop after one researcher (measure before committing)
#   TAG_ONLY="VELASCO"     only researchers whose name matches this regex
TAG_LIMIT <- suppressWarnings(as.integer(Sys.getenv("TAG_LIMIT", "")))
if (is.na(TAG_LIMIT)) TAG_LIMIT <- .Machine$integer.max
TAG_ONLY  <- Sys.getenv("TAG_ONLY", "")

# USD per million tokens, for the run's cost report.
PRICES <- list(
  "claude-opus-5-5" = c(in_ = 4,  out = 20),
  "claude-opus-5"   = c(in_ = 5,  out = 25),
  "claude-sonnet-5-5" = c(in_ = 2, out = 10),
  "claude-haiku-4-5"  = c(in_ = 1, out = 5)
)
usage <- c(in_ = 0, out = 0)

key <- Sys.getenv("ANTHROPIC_API_KEY")
if (!nzchar(key)) stop("ANTHROPIC_API_KEY is not set", call. = FALSE)

# --- load the artifact -----------------------------------------------------
args <- commandArgs(trailingOnly = TRUE)
if (length(args)) {
  res <- readRDS(args[1])
  message("artifact: ", args[1])
} else {
  tmp <- tempfile(fileext = ".rds")
  download.file(paste0(DATA_BASE, "margaret.rds"), tmp, mode = "wb", quiet = TRUE)
  res <- readRDS(tmp)
  message("artifact: published data branch")
}

inv   <- res[[2]]
prod  <- res[-c(1, 2)]
index <- build_works_index(prod, inv$integrantes)
by_key <- split(index$titulo, index$key)

message("researchers: ", nrow(inv), " | with works: ", length(by_key),
        " | works indexed: ", nrow(index))

# --- only re-tag what changed ----------------------------------------------
prev <- if (file.exists(OUT_FILE)) {
  tryCatch(fromJSON(OUT_FILE, simplifyVector = FALSE), error = function(e) NULL)
} else NULL

SYSTEM <- paste(
  "You label Colombian academic researchers with research topics, from the",
  "titles of their own publications. The titles are a mix of Spanish and",
  "English.",
  "",
  "Return ONLY a JSON object, no prose and no code fences, shaped exactly:",
  '{"especifico":[],"medio":[],"amplio":[],"resumen":""}',
  "",
  "- especifico: concrete subjects a title actually names -- species, crops,",
  "  materials, compounds, places, methods, instruments. 4-10 entries.",
  "- medio: the sub-field those belong to. 2-5 entries.",
  "- amplio: the broad discipline. 1-3 entries.",
  "- resumen: ONE short Spanish sentence describing their line of work.",
  "",
  "CRITICAL: give every tag in BOTH Spanish and English as separate entries,",
  "because readers search in either language. A researcher publishing on",
  '"Li-ion batteries" must carry "baterias de litio" AND "lithium batteries"',
  'in especifico, "almacenamiento de energia" AND "energy storage" in medio,',
  'and "energia" AND "energy" in amplio. Write Spanish without accents.',
  "",
  "Only tag what the titles support. Never invent a topic to fill a slot;",
  "return fewer entries instead. Lowercase everything.",
  sep = "\n")

ask <- function(titles) {
  body <- list(
    model       = MODEL,
    max_tokens  = 2000L,
    # Explicit: Opus 5.5 defaults to medium, and labelling does not need more.
    output_config = list(effort = "medium"),
    # Recommended default for this model: a safety decline becomes a routed
    # retry rather than an empty result. Should never fire on paper titles.
    fallbacks   = "default",
    system      = SYSTEM,
    messages    = list(list(role = "user", content = paste(
      "Titles by this researcher:\n", paste0("- ", titles, collapse = "\n"))))
  )

  for (attempt in seq_len(MAX_TRIES)) {
    r <- tryCatch(POST(
      "https://api.anthropic.com/v1/messages",
      add_headers("x-api-key" = key,
                  "anthropic-version" = "2023-06-01",
                  "anthropic-beta" = "server-side-fallback-2026-07-01",
                  "content-type" = "application/json"),
      body = toJSON(body, auto_unbox = TRUE), encode = "raw", timeout(300)
    ), error = function(e) e)

    if (inherits(r, "error")) { Sys.sleep(2^attempt); next }
    if (status_code(r) != 200) {
      msg <- substr(rawToChar(r$content), 1, 200)
      if (status_code(r) %in% c(429, 500, 502, 503, 529)) {
        Sys.sleep(2^attempt + 2); next
      }
      stop("HTTP ", status_code(r), ": ", msg, call. = FALSE)
    }

    out <- content(r, as = "parsed", type = "application/json")
    if (!is.null(out$usage)) {
      usage["in_"] <<- usage["in_"] + (out$usage$input_tokens  %||% 0)
      usage["out"] <<- usage["out"] + (out$usage$output_tokens %||% 0)
    }
    if (identical(out$stop_reason, "refusal")) {
      warning("refused: ", out$stop_details$category, call. = FALSE)
      return(NULL)
    }
    txt <- paste(vapply(Filter(function(b) identical(b$type, "text"), out$content),
                        function(b) b$text, character(1)), collapse = "")
    # The model is asked for bare JSON; strip fences defensively anyway.
    txt <- gsub("^\\s*```(json)?|```\\s*$", "", txt)
    parsed <- tryCatch(fromJSON(txt, simplifyVector = TRUE), error = function(e) NULL)

    if (is.list(parsed) && all(c("especifico", "medio", "amplio") %in% names(parsed)))
      return(lapply(parsed, function(v) as.character(unlist(v))))
    message("    unparseable reply, retrying")
  }
  NULL
}

# --- tag ---------------------------------------------------------------------
tags <- list(); reused <- 0L; tagged <- 0L; failed <- character()

candidates <- names(by_key)
if (nzchar(TAG_ONLY)) candidates <- grep(TAG_ONLY, candidates, value = TRUE)

for (k in candidates) {
  titles <- unique(by_key[[k]])
  titles <- titles[!is.na(titles) & nzchar(titles)]
  if (!length(titles)) next
  h <- digest(sort(titles), algo = "xxhash64")

  old <- prev$tags[[k]]
  if (!is.null(old) && identical(old$hash, h)) {
    tags[[k]] <- old; reused <- reused + 1L; next
  }
  if (tagged >= TAG_LIMIT) {
    message("  TAG_LIMIT reached (", TAG_LIMIT, ") - stopping before ", k)
    break
  }

  message(sprintf("  [%d/%d] %s (%d titles)",
                  tagged + reused + 1L, length(by_key), k, length(titles)))
  got <- ask(titles)
  if (is.null(got)) { failed <- c(failed, k); next }

  tags[[k]] <- c(got, list(hash = h))
  tagged <- tagged + 1L
}

dir.create(OUT_DIR, showWarnings = FALSE, recursive = TRUE)
write(toJSON(list(
  generated_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
  model        = MODEL,
  n            = length(tags),
  tags         = tags
), auto_unbox = TRUE, pretty = TRUE), OUT_FILE)

message("\ntagged ", tagged, " | reused ", reused, " | failed ", length(failed))
if (length(failed)) message("failed: ", paste(failed, collapse = "; "))
message("wrote ", OUT_FILE)

# --- what this run cost ------------------------------------------------------
pr <- PRICES[[MODEL]]
if (!is.null(pr) && tagged > 0) {
  cost <- usage[["in_"]] / 1e6 * pr[["in_"]] + usage[["out"]] / 1e6 * pr[["out"]]
  message(sprintf(
    "\n%s | %d call(s) | %d in + %d out tokens | $%.4f (avg $%.4f/researcher)",
    MODEL, tagged, usage[["in_"]], usage[["out"]], cost, cost / tagged))
  message(sprintf("projected for all %d with works: $%.2f",
                  length(by_key), cost / tagged * length(by_key)))
}
