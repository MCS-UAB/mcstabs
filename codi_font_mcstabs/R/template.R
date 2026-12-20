#' Fa que les taules s'adaptin a un Word model (plantilla)
#'
#' Llegeix la lletra del text normal del Word model i, a partir d'aquí,
#' totes les taules de la sessió la fan servir. A més, [export_word()] i
#' [export_pdf()] creen el document a partir del Word model (amb els seus
#' marges, capçalera, peu de pàgina i estils).
#'
#' En fer **Knit** d'un Rmd amb `reference_docx: plantilla.docx` no cal
#' cridar aquesta funció: les taules ja agafen soles la lletra del Word
#' model del Rmd.
#'
#' @param file Ruta del Word model (`.docx` o `.dotx`). `NULL` torna a
#'   l'estil del paquet (Arial 10, capçalera blau fosc).
#' @param size Mida de la lletra de les taules, en punts. Per defecte 10.
#' @param color Color de la capçalera i de les línies de les taules, p. ex.
#'   `"#7F1734"` o `"darkgreen"`. Per defecte, el blau fosc del paquet.
#' @return La configuració anterior, de manera invisible.
#' @examples
#' \dontrun{
#' set_mcs_template("plantilla.docx")
#' t1 <- tab_desc(survival::lung, vars = c("age", "sex"))
#' export_word(t1, "taula1.docx")   # document fet a partir de la plantilla
#'
#' set_mcs_template(NULL)            # torna a l'estil del paquet
#' }
#' @export
set_mcs_template <- function(file, size = 10, color = NULL) {
  old <- list(mcstabs.template = getOption("mcstabs.template"),
              mcstabs.table_style = getOption("mcstabs.table_style"))
  if (is.null(file)) {
    options(mcstabs.template = NULL, mcstabs.table_style = NULL)
    cli::cli_inform("Les taules tornen a l'estil del paquet (Arial 10).")
    return(invisible(old))
  }
  file <- .check_template(file)
  if (!is.numeric(size) || length(size) != 1L || is.na(size) || size < 5 || size > 20) {
    cli::cli_abort("{.arg size} ha de ser un nombre entre 5 i 20 (punts).")
  }
  if (!is.null(color)) .check_color(color)
  font <- .template_font(file)
  grid <- if (!is.null(color)) {
    # Línies suaus entre grups: el mateix color, molt més clar
    m <- grDevices::col2rgb(color)[, 1] * 0.3 + 255 * 0.7
    grDevices::rgb(m[1], m[2], m[3], maxColorValue = 255)
  }
  options(mcstabs.template = normalizePath(file),
          mcstabs.table_style = list(font = font, size = size, col_main = color, col_grid = grid))
  cli::cli_inform("Les taules faran servir la lletra {.val {font}} ({size} pt) del Word model.")
  invisible(old)
}

#' Comprova que el Word model existeix i és .docx o .dotx
#' @noRd
.check_template <- function(file, call = rlang::caller_env()) {
  if (!is.character(file) || length(file) != 1L || !grepl("\\.(docx|dotx)$", file, ignore.case = TRUE)) {
    cli::cli_abort("El Word model ha de ser un fitxer {.file .docx} o {.file .dotx}.", call = call)
  }
  if (!file.exists(file)) {
    cli::cli_abort(c("No trobo el Word model {.file {file}}.",
                     "i" = "Comprova la ruta. Si \u00e9s a la mateixa carpeta que el Rmd o el projecte, n'hi ha prou amb el nom del fitxer."),
                   call = call)
  }
  file
}

#' Comprova que un color és vàlid
#' @noRd
.check_color <- function(color, call = rlang::caller_env()) {
  ok <- is.character(color) && length(color) == 1L &&
    !inherits(try(grDevices::col2rgb(color), silent = TRUE), "try-error")
  if (!ok) {
    cli::cli_abort("{.arg color} ha de ser un color, p. ex. {.code \"#7F1734\"} o {.code \"darkgreen\"}.",
                   call = call)
  }
}

#' Lletra del text normal d'un Word (estil "Normal" o, si no en diu res,
#' la lletra per defecte del document i del seu tema)
#' @noRd
.template_font <- function(file) {
  tmp <- tempfile()
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  files <- tryCatch(utils::unzip(file, exdir = tmp), error = function(e) character())
  sty <- file.path(tmp, "word", "styles.xml")
  if (!file.exists(sty)) {
    cli::cli_abort("No puc llegir {.file {file}}: no sembla un document Word.")
  }
  x  <- xml2::read_xml(sty)
  ns <- xml2::xml_ns(x)
  get_font <- function(node) {
    if (inherits(node, "xml_missing")) return(NULL)
    f <- xml2::xml_attr(node, "w:ascii", ns = ns)
    if (!is.na(f) && nzchar(f)) return(f)
    th <- xml2::xml_attr(node, "w:asciiTheme", ns = ns)
    if (!is.na(th) && nzchar(th)) return(paste0("theme:", th))
    NULL
  }
  font <- get_font(xml2::xml_find_first(x, "//w:style[@w:styleId='Normal']/w:rPr/w:rFonts", ns)) %||%
    get_font(xml2::xml_find_first(x, "//w:docDefaults/w:rPrDefault/w:rPr/w:rFonts", ns))
  # Lletra del tema del document (p. ex. Calibri o Aptos)
  if (!is.null(font) && startsWith(font, "theme:")) {
    which <- if (grepl("major", font)) "majorFont" else "minorFont"
    font <- NULL
    th_file <- list.files(file.path(tmp, "word", "theme"), full.names = TRUE)
    if (length(th_file)) {
      t <- xml2::read_xml(th_file[1])
      node <- xml2::xml_find_first(t, paste0("//a:", which, "/a:latin"), xml2::xml_ns(t))
      if (!inherits(node, "xml_missing")) font <- xml2::xml_attr(node, "typeface")
    }
  }
  if (is.null(font) || is.na(font) || !nzchar(font)) {
    cli::cli_warn("No he trobat la lletra del Word model: les taules fan servir Arial.")
    font <- "Arial"
  }
  font
}

#' Word model del Rmd quan es fa Knit a Word (reference_docx), o NULL
#' @noRd
.knit_template <- function() {
  if (!isTRUE(getOption("knitr.in.progress"))) return(NULL)
  if (!requireNamespace("rmarkdown", quietly = TRUE)) return(NULL)
  out <- tryCatch(rmarkdown::metadata$output, error = function(e) NULL)
  if (!is.list(out)) return(NULL)
  ref <- NULL
  for (o in out) if (is.list(o) && !is.null(o$reference_docx)) { ref <- o$reference_docx; break }
  if (is.null(ref) || !is.character(ref) || identical(ref, "default")) return(NULL)
  if (!file.exists(ref)) {
    dir <- tryCatch(knitr::opts_knit$get("output.dir"), error = function(e) NULL) %||% "."
    ref <- file.path(dir, ref)
  }
  if (file.exists(ref)) ref else NULL
}

#' Paràmetres visuals de les taules: el tema, amb la lletra del Word model
#' si n'hi ha (set_mcs_template() o reference_docx del Knit)
#' @noRd
.theme_pars <- function(theme) {
  th <- .mcs_themes[[theme]]
  st <- getOption("mcstabs.table_style")
  if (is.null(st)) {
    ref <- .knit_template()
    if (!is.null(ref)) {
      font <- .knit_font_cache(ref)
      if (!is.null(font)) st <- list(font = font)
    }
  }
  if (!is.null(st)) {
    for (k in names(st)) if (!is.null(st[[k]])) th[[k]] <- st[[k]]
  }
  th
}

.mcs_cache <- new.env(parent = emptyenv())

#' Lletra del Word model del Knit (es llegeix una sola vegada per fitxer)
#' @noRd
.knit_font_cache <- function(ref) {
  key <- normalizePath(ref, mustWork = FALSE)
  if (is.null(.mcs_cache[[key]])) {
    .mcs_cache[[key]] <- tryCatch(suppressWarnings(.template_font(ref)), error = function(e) NA_character_)
  }
  f <- .mcs_cache[[key]]
  if (is.na(f)) NULL else f
}
