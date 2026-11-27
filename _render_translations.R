# Runs automatically after the English site is rendered (see post-render in _quarto.yml).
# On a full render, Quarto empties docs/, so we re-render the Dutch (nl/) and
# Italian (it/) versions, which publish into docs/nl/ and docs/it/.
# To render only one translation by hand, open a file in nl/ or it/ in RStudio and click Render.

if (Sys.getenv("QUARTO_PROJECT_RENDER_ALL") == "1") {
  share <- Sys.getenv("QUARTO_SHARE_PATH")
  quarto <- file.path(dirname(share), "bin", if (.Platform$OS.type == "windows") "quarto.exe" else "quarto")
  if (!file.exists(quarto)) quarto <- Sys.which("quarto")

  for (lang in c("nl", "it")) {
    if (dir.exists(lang)) {
      message("Rendering translation: ", lang)
      status <- system2(quarto, c("render", lang))
      if (status != 0) stop("Rendering the '", lang, "' version failed.")

      # Link previews: Quarto writes image URLs like ".../nl/../images/x.jpg";
      # turn them into clean absolute URLs (".../images/x.jpg") that every site understands.
      for (f in list.files(file.path("docs", lang), pattern = "\\.html$", full.names = TRUE)) {
        html <- readLines(f, encoding = "UTF-8", warn = FALSE)
        fixed <- gsub(paste0("https://gaetanoscaduto.github.io/", lang, "/../"),
                      "https://gaetanoscaduto.github.io/", html, fixed = TRUE)
        if (!identical(html, fixed)) writeLines(fixed, f, useBytes = TRUE)
      }
    }
  }
}
