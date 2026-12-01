# ---------------------------------------------------------------------------
# app/works.R
#
# Pure helpers shared by the Shiny app and etl/tag_topics.R: year parsing, DOI
# normalisation, the researcher -> works index, and title-term extraction.
# They live here, and not in app.R, so the tagging script can reuse the exact
# author-matching the dashboard uses instead of keeping a second copy that
# drifts. Sourced by app.R, so it ships inside the deployed bundle.
# ---------------------------------------------------------------------------


YEAR_MIN <- 1950L
YEAR_MAX <- 2100L

# Sheets disagree on how they record a year: `ano`, `Ano`, or only a start date
# ("fecha_inicio"/"desde"), whose values carry a leading space. Candidates are
# tried in order and the first that parses for most rows wins, so a column that
# holds something else entirely -- regulaciones_normas$ano is "Colombia" -- does
# not win and filter every row away. NULL means the sheet has no usable year, so
# callers show everything and say "todos los años" rather than filtering on NAs.
sheet_years <- function(s) {
  nm <- names(s)
  for (cl in c(nm[tolower(nm) == "ano"],
               nm[tolower(nm) %in% c("fecha_inicio", "desde")])) {
    y <- suppressWarnings(as.integer(substr(trimws(as.character(s[[cl]])), 1, 4)))
    ok <- !is.na(y) & y > YEAR_MIN & y < YEAR_MAX
    if (sum(ok) >= nrow(s) * 0.8) return(ifelse(ok, y, NA_integer_))
  }
  NULL
}

# A DOI is stored bare ("10.1000/xyz"), but the column also holds resolver URLs,
# "DOI:" labels and non-values like "No aplica". Anything that is not a DOI after
# cleaning returns NA, so the row simply does not open and the caption's count
# matches what is actually clickable.
doi_url <- function(x) {
  v <- trimws(as.character(x))
  v <- sub("^doi\\s*:\\s*", "", v, perl = TRUE, ignore.case = TRUE)
  v <- trimws(sub("^https?://(dx\\.)?doi\\.org/", "", v, perl = TRUE,
                  ignore.case = TRUE))
  ifelse(grepl("^10\\.\\S+/\\S+", v), paste0("https://doi.org/", v), NA_character_)
}
pretty_names <- function(x) {
  sub("^(.)", "\\U\\1", gsub("_", " ", x), perl = TRUE)
}

# Names that do not match are external co-authors, which is correct.
norm_name <- function(x) {
  x <- toupper(trimws(as.character(x)))
  x <- iconv(x, to = "ASCII//TRANSLIT"); x[is.na(x)] <- ""
  gsub("\\s+", " ", trimws(gsub("[^A-Z ]", " ", x)))
}

# The five sheets that name an individual. proyectos and eventos_cientificos
# record only a group, so they cannot appear in a personal list.
AUTHOR_SHEETS <- list(
  articulos          = c(author = "autores",       title = "titulo"),
  capitulos          = c(author = "autores",       title = "titulo_capitulo"),
  trabajos_dirigidos = c(author = "tutor_coautor", title = "titulo"),
  libros             = c(author = "Autores",       title = "Titulo"),
  jurado             = c(author = "Autores",       title = "Titulo")
)

# One pass over every author mention, built once per session rather than per
# researcher: exploding ~1,150 mentions is far cheaper than scanning five
# sheets 133 times, and the topic column needs all researchers at once anyway.
build_works_index <- function(prod, people) {
  keys <- norm_name(people)
  rows <- lapply(names(AUTHOR_SHEETS), function(n) {
    sp <- AUTHOR_SHEETS[[n]]
    d  <- prod[[n]]
    if (is.null(d) || !is.data.frame(d) || !nrow(d)) return(NULL)
    if (!all(c(sp[["author"]], sp[["title"]]) %in% names(d))) return(NULL)

    y    <- sheet_years(d)
    ano  <- if (is.null(y)) rep(NA_integer_, nrow(d)) else as.integer(y)
    titl <- as.character(d[[sp[["title"]]]])
    url  <- if ("DOI" %in% names(d)) doi_url(d$DOI) else rep(NA_character_, nrow(d))
    auth <- strsplit(as.character(d[[sp[["author"]]]]), ",")

    idx <- rep(seq_along(auth), lengths(auth))
    who <- norm_name(unlist(auth, use.names = FALSE))
    ok  <- who %in% keys
    if (!any(ok)) return(NULL)

    tibble::tibble(key = who[ok], tipo = pretty_names(n), ano = ano[idx][ok],
                   titulo = titl[idx][ok], url = url[idx][ok])
  })
  dplyr::bind_rows(rows)
}

works_of <- function(index, person) {
  out <- index[index$key == norm_name(person), setdiff(names(index), "key"),
               drop = FALSE]
  if (!nrow(out)) return(out)
  dplyr::arrange(out, dplyr::desc(ano), tipo)
}

# --- topics from titles -------------------------------------------------------
# Titles are roughly half Spanish, half English, so both stop lists are needed
# or the "topics" come out as "de la" and "of the".
STOPWORDS <- c(
  "de","la","el","los","las","un","una","unos","unas","y","o","en","con","sin",
  "por","para","del","al","que","se","su","sus","es","son","como","mas","pero",
  "entre","sobre","desde","hasta","este","esta","estos","estas","ese","esa",
  "lo","le","les","ni","the","of","and","for","with","in","on","to","from","by",
  "a","an","at","as","is","are","be","its","their","this","that","these","those",
  "via","using","based","case","study","estudio","analisis","analysis","efecto",
  "effect","nuevo","nueva","new","dos","tres","una","sus","research",
  "investigacion","aplicacion","application","uso","use","entre")

# Accent-stripped, lowercase, numbers and short words dropped. The stripping is
# what lets a search for "bateria" match a title written "batería".
title_terms <- function(titles) {
  v <- tolower(paste(titles, collapse = " "))
  v <- iconv(v, to = "ASCII//TRANSLIT"); if (is.na(v)) return(character())
  w <- strsplit(gsub("[^a-z ]", " ", v), "\\s+")[[1]]
  w[nchar(w) >= 4 & !w %in% STOPWORDS]
}

# Ranked by tf-idf across researchers, not raw count: frequency alone returns
# "social", "colombia", "materials" for everyone, which identifies nobody.
researcher_topics <- function(index, n_top = 8) {
  if (!nrow(index)) return(list())
  per <- split(index$titulo, index$key)
  tf  <- lapply(per, function(t) table(title_terms(t)))
  df  <- table(unlist(lapply(tf, names), use.names = FALSE))
  idf <- log(length(tf) / as.numeric(df)); names(idf) <- names(df)
  lapply(tf, function(cnt) {
    if (!length(cnt)) return(character())
    s <- as.numeric(cnt) * idf[names(cnt)]
    names(cnt)[order(-s)][seq_len(min(n_top, length(cnt)))]
  })
}
