# ---------------------------------------------------------------------------
# Builds the publication cards on the "Things I wrote" pages from publications.bib.
# Used by publications.qmd, nl/publications.qmd and it/publications.qmd.
#
# In a page:   pubs <- read_bib("publications.bib")
#              pub_list("politicultural", lang = "en")
# ---------------------------------------------------------------------------

# --- Labels for the three languages ----------------------------------------
pub_labels <- list(
  en = list(article = "Article", bookpage = "Book page", cover = "Cover of", preprint = "Preprint", shiny = "Shiny app", data = "Data",
            code = "Code", datacode = "Data & code", award = "Award",
            submitted = "Submitted to %s.", submitted0 = "Submitted.",
            underreview = "Under review in %s.", rr = "R&R in %s.", accepted = "Accepted in %s.",
            forthcoming = "Forthcoming.", `in` = "In", ed = "(Ed.)", eds = "(Eds.)",
            tag_book = "Book", tag_incollection = "Book chapter", tag_forthcoming = "Forthcoming",
            tag_submitted = "Submitted", tag_underreview = "Under review", tag_rr = "R&R",
            tag_accepted = "Accepted"),
  nl = list(article = "Artikel", bookpage = "Boekpagina", cover = "Omslag van", preprint = "Preprint", shiny = "Shiny app", data = "Data",
            code = "Code", datacode = "Data & code", award = "Prijs",
            submitted = "Ingediend bij %s.", submitted0 = "Ingediend.",
            underreview = "Under review bij %s.", rr = "R&R bij %s.", accepted = "Geaccepteerd in %s.",
            forthcoming = "Verschijnt binnenkort.", `in` = "In", ed = "(red.)", eds = "(red.)",
            tag_book = "Boek", tag_incollection = "Boekhoofdstuk", tag_forthcoming = "Verschijnt binnenkort",
            tag_submitted = "Ingediend", tag_underreview = "Under review", tag_rr = "R&R",
            tag_accepted = "Geaccepteerd"),
  it = list(article = "Articolo", bookpage = "Pagina del libro", cover = "Copertina di", preprint = "Preprint", shiny = "Shiny app", data = "Dati",
            code = "Codice", datacode = "Dati e codice", award = "Premio",
            submitted = "Inviato a %s.", submitted0 = "Inviato.",
            underreview = "In revisione presso %s.", rr = "R&R presso %s.", accepted = "Accettato su %s.",
            forthcoming = "In corso di pubblicazione.", `in` = "In", ed = "(a cura di)", eds = "(a cura di)",
            tag_book = "Libro", tag_incollection = "Capitolo di libro", tag_forthcoming = "In uscita",
            tag_submitted = "Inviato", tag_underreview = "In revisione", tag_rr = "R&R",
            tag_accepted = "Accettato")
)

pub_icons <- c(article = "journal-text", bookpage = "book", preprint = "file-earmark-text", shiny = "bar-chart",
               data = "database", code = "code-slash", datacode = "code-slash")

# --- A small BibTeX reader (handles nested braces and multi-line fields) ----
read_bib <- function(path) {
  lines <- readLines(path, encoding = "UTF-8", warn = FALSE)
  lines <- lines[!grepl("^\\s*%", lines)]            # drop comment lines
  ch <- strsplit(paste(lines, collapse = "\n"), "")[[1]]
  n <- length(ch); i <- 1; out <- list()

  match_brace <- function(ch, start) {               # index of the closing brace
    depth <- 0
    for (m in start:length(ch)) {
      if (ch[m] == "{") depth <- depth + 1
      if (ch[m] == "}") { depth <- depth - 1; if (depth == 0) return(m) }
    }
    stop("Unbalanced braces in publications.bib")
  }

  while (i <= n) {
    if (ch[i] != "@") { i <- i + 1; next }
    j <- i + 1; while (ch[j] != "{") j <- j + 1
    type <- tolower(trimws(paste(ch[(i + 1):(j - 1)], collapse = "")))
    k <- match_brace(ch, j)
    body <- ch[(j + 1):(k - 1)]
    comma <- match(",", body)
    e <- list(.type = type, .key = trimws(paste(body[1:(comma - 1)], collapse = "")))
    p <- comma + 1; nb <- length(body)
    while (p <= nb) {
      while (p <= nb && grepl("[[:space:],]", body[p])) p <- p + 1
      if (p > nb) break
      q <- p; while (body[q] != "=") q <- q + 1
      name <- tolower(trimws(paste(body[p:(q - 1)], collapse = "")))
      v <- q + 1; while (grepl("[[:space:]]", body[v])) v <- v + 1
      if (body[v] == "{") {
        w <- match_brace(body, v); val <- paste(body[(v + 1):(w - 1)], collapse = ""); p <- w + 1
      } else if (body[v] == '"') {
        w <- v + 1; while (body[w] != '"') w <- w + 1
        val <- paste(body[(v + 1):(w - 1)], collapse = ""); p <- w + 1
      } else {
        w <- v; while (w <= nb && body[w] != ",") w <- w + 1
        val <- paste(body[v:(w - 1)], collapse = ""); p <- w
      }
      e[[name]] <- trimws(val)
    }
    out[[length(out) + 1]] <- e
    i <- k + 1
  }
  attr(out, "root") <- dirname(path)   # used to find cover images from nl/ and it/
  out
}

# --- Formatting helpers ------------------------------------------------------
fmt_authors <- function(a) {
  parts <- trimws(strsplit(gsub("\\s+", " ", a), " and ", fixed = TRUE)[[1]])
  parts <- ifelse(grepl("^Scaduto, G", parts), paste0("**", parts, "**"), parts)  # highlight me
  paste(parts, collapse = ", ")
}

end_dot <- function(x) if (grepl("[.?!]$", x)) x else paste0(x, ".")

has <- function(e, f) !is.null(e[[f]]) && nzchar(e[[f]])

pub_card <- function(e, lang = "en", root = ".") {
  L <- pub_labels[[lang]]
  link <- if (has(e, "doi")) paste0("https://doi.org/", e$doi) else if (has(e, "url")) e$url else NULL
  authors <- fmt_authors(e$author)
  who <- if (has(e, "year")) paste0(authors, " (", e$year, ")") else authors
  if (!is.null(link)) who <- paste0("[", who, "](", link, ")")

  # Where it appeared: journal, publisher (book) or edited volume (chapter)
  src <- NULL
  if (e$.type == "article" && has(e, "journal")) {
    src <- paste0("*", e$journal, "*")
    if (has(e, "volume")) src <- paste0(src, ", ", e$volume, if (has(e, "number")) paste0("(", e$number, ")") else "")
    if (has(e, "pages")) src <- paste0(src, ", ", gsub("--", "–", e$pages))
  } else if (e$.type == "book" && has(e, "publisher")) {
    src <- paste0("*", e$publisher, "*")
  } else if (e$.type == "incollection") {
    eds <- if (has(e, "editor")) {
      n_ed <- length(strsplit(e$editor, " and ", fixed = TRUE)[[1]])
      paste0(fmt_authors(e$editor), " ", if (n_ed > 1) L$eds else L$ed, ", ")
    } else ""
    src <- paste0(L[["in"]], " ", eds, "*", e$booktitle, "*")
    if (has(e, "publisher")) src <- paste0(src, ". ", e$publisher)
  }

  # Status of unpublished / forthcoming work
  st <- NULL
  if (has(e, "status")) {
    st <- if (e$status == "forthcoming") NULL   # shown as a tag instead
          else if (!has(e, "venue")) L$submitted0
          else sprintf(L[[e$status]], paste0("*", e$venue, "*"))
  }
  head <- paste(c(end_dot(who), end_dot(e$title), if (!is.null(src)) end_dot(src), st), collapse = " ")

  # Small grey tags: type of work (book, chapter) and status
  tag <- function(label) sprintf("[%s]{.pub-tag}", label)
  tags <- c(
    if (e$.type %in% c("book", "incollection")) tag(L[[paste0("tag_", e$.type)]]),
    if (has(e, "status")) tag(L[[paste0("tag_", e$status)]])
  )

  btn <- function(kind, url) sprintf('[<i class="bi bi-%s"></i> %s](%s){.btn-pub}', pub_icons[[kind]], L[[kind]], url)
  buttons <- c(
    tags,
    if (!is.null(link)) btn(if (e$.type == "book") "bookpage" else "article", link),
    if (has(e, "preprint")) btn("preprint", e$preprint),
    if (has(e, "shiny")) btn("shiny", e$shiny),
    if (has(e, "data")) btn("data", e$data),
    if (has(e, "code")) btn("code", e$code),
    if (has(e, "datacode")) btn("datacode", e$datacode),
    if (has(e, "award")) sprintf('[<i class="bi bi-trophy"></i> %s]{.pub-award title="%s"}', L$award, e$award)
  )

  note <- e[[paste0("note_", lang)]]
  if (is.null(note)) note <- e$note_en

  body <- paste0(
    "#### ", head, "\n\n",
    if (length(buttons)) paste0("::: pub-links\n", paste(buttons, collapse = " "), "\n:::\n\n") else "",
    if (!is.null(note)) paste0(note, "\n\n") else ""
  )

  # Optional cover image (field `cover`), shown left of the text and linked to the book page
  if (has(e, "cover")) {
    src_img <- if (root %in% c("", ".")) e$cover else file.path(root, e$cover)
    img <- sprintf('![](%s){.pub-cover fig-alt="%s %s"}', src_img, L$cover, gsub('"', "", e$title))
    if (!is.null(link)) img <- sprintf("[%s](%s)", img, link)
    return(paste0(":::: {.pub .has-cover}\n\n", img, "\n\n::: pub-body\n", body, ":::\n\n::::\n\n"))
  }
  paste0(":::: pub\n\n", body, "::::\n\n")
}

# --- What the pages call -----------------------------------------------------
pub_list <- function(topic, lang = "en", bib = pubs) {
  root <- attr(bib, "root"); if (is.null(root)) root <- "."
  for (e in bib) if (identical(e$topic, topic)) cat(pub_card(e, lang, root))
}
