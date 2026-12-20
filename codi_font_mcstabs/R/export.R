#' Exporta taules i gràfics de mcstabs a Word
#'
#' Desa en un fitxer Word una taula, un gràfic o diversos (en una llista),
#' l'un a sota de l'altre i en l'ordre de la llista.
#'
#' * **Taules**: si caben en una pàgina vertical, es desen tal qual. Si no
#'   hi caben, la pàgina es posa en horitzontal, la lletra a 9 pt i la taula
#'   s'ajusta a l'amplada de la pàgina (les etiquetes llargues ocupen dues
#'   línies i, si cal, la lletra es fa una mica més petita). Si la taula té
#'   post-hoc ([tab_indep()]), es desa també a sota.
#' * **Gràfics**: es desen com a imatge de `width` × `height` polzades. Si
#'   és una llista de gràfics (diverses variables), surten un a sota de
#'   l'altre; si s'ha fet amb `combine = TRUE`, surten en una sola figura.
#'
#' @param x Una taula o un gràfic fet amb `mcstabs`, o una llista amb
#'   diversos, p. ex. `list(t2, g2)`.
#' @param file Ruta del fitxer `.docx` que es crearà.
#' @param landscape `TRUE` (horitzontal), `FALSE` (vertical) o `NULL`
#'   (automàtic, segons l'amplada de les taules). Per defecte `NULL`.
#' @param template Word model (`.docx` o `.dotx`) a partir del qual es fa el
#'   document: se'n mantenen els estils, els marges, la capçalera i el peu de
#'   pàgina (el text que tingui s'esborra). Per defecte, el fixat amb
#'   [set_mcs_template()] o, si no n'hi ha, cap (document en blanc, A4 amb
#'   marges de 2 cm).
#' @param width,height Mida de cada gràfic en polzades. Per defecte 6.3 × 4
#'   (amplada d'un A4 vertical). En una figura amb `combine = TRUE`, l'alçada
#'   es multiplica pel nombre de files.
#' @return La ruta del fitxer, de manera invisible.
#' @examples
#' \dontrun{
#' t2 <- tab_indep(survival::lung, vars = c("age", "wt.loss"), group = "sex")
#' export_word(t2, "taula2.docx")
#'
#' g2 <- plot_indep(survival::lung, vars = "age", group = "sex")
#' export_word(list(t2, g2), "taula_i_grafic.docx")
#' }
#' @export
export_word <- function(x, file, landscape = NULL, width = 6.3, height = 4, template = NULL) {
  if (!is.character(file) || length(file) != 1L || !grepl("\\.docx$", file, ignore.case = TRUE)) {
    cli::cli_abort("{.arg file} ha d'acabar en {.file .docx}, p. ex. {.code \"taula.docx\"}.")
  }
  doc <- .build_docx(x, landscape, width, height, template)
  print(doc, target = file)
  cli::cli_inform("Desat a {.file {file}}.")
  invisible(file)
}

#' Exporta taules i gràfics de mcstabs a PDF
#'
#' Fa el mateix document que [export_word()] i el converteix a PDF. Per
#' convertir-lo fa servir el paquet `doconv`, que fa servir el Microsoft
#' Word de l'ordinador (Windows o Mac) o, si no n'hi ha, LibreOffice.
#'
#' @inheritParams export_word
#' @param file Ruta del fitxer `.pdf` que es crearà.
#' @return La ruta del fitxer, de manera invisible.
#' @examples
#' \dontrun{
#' t2 <- tab_indep(survival::lung, vars = c("age", "wt.loss"), group = "sex")
#' export_pdf(t2, "taula2.pdf")
#' }
#' @export
export_pdf <- function(x, file, landscape = NULL, width = 6.3, height = 4, template = NULL) {
  if (!is.character(file) || length(file) != 1L || !grepl("\\.pdf$", file, ignore.case = TRUE)) {
    cli::cli_abort("{.arg file} ha d'acabar en {.file .pdf}, p. ex. {.code \"taula.pdf\"}.")
  }
  if (!requireNamespace("doconv", quietly = TRUE)) {
    cli::cli_abort(c("Per desar en PDF cal el paquet {.pkg doconv}.",
                     "i" = "Instal\u00b7la'l una vegada amb {.code install.packages(\"doconv\")}."))
  }
  doc <- .build_docx(x, landscape, width, height, template)
  tmp <- tempfile(fileext = ".docx")
  on.exit(unlink(tmp), add = TRUE)
  print(doc, target = tmp)
  # Primer amb Microsoft Word (Windows i Mac); si no, amb LibreOffice
  conv <- function(f) tryCatch({ f(); file.exists(file) }, error = function(e) FALSE)
  ok <- conv(function() doconv::docx2pdf(input = tmp, output = file)) ||
        conv(function() doconv::to_pdf(input = tmp, output = file))
  if (!ok || !file.exists(file)) {
    cli::cli_abort(c("No s'ha pogut convertir el document a PDF.",
                     "i" = "Cal tenir Microsoft Word o LibreOffice instal\u00b7lat. Tamb\u00e9 pots desar-lo amb {.fn export_word} i convertir-lo a PDF des del Word."))
  }
  cli::cli_inform("Desat a {.file {file}}.")
  invisible(file)
}

#' Llista d'elements a desar: taules (amb el post-hoc a sota) i gràfics
#' @noRd
.export_items <- function(x, call = rlang::caller_env()) {
  is_tab  <- function(z) inherits(z, "flextable")
  is_plot <- function(z) inherits(z, c("ggplot", "mcs_plots"))
  items <- if (is_tab(x) || is_plot(x)) list(x) else if (is.list(x)) x else list(x)
  ok <- vapply(items, function(z) is_tab(z) || is_plot(z), logical(1))
  if (!length(items) || !all(ok)) {
    cli::cli_abort(c("{.arg x} ha de ser una taula o un gr\u00e0fic fet amb {.pkg mcstabs}, o una llista amb diversos.",
                     "i" = "Exemple: {.code list(taula, grafic)}."), call = call)
  }
  out <- list()
  for (z in items) {
    if (is_tab(z)) {
      out <- c(out, list(list(type = "table", value = .main_table(z))))
      if (!is.null(attr(z, "posthoc"))) {
        out <- c(out, list(list(type = "table", value = attr(z, "posthoc"))))
      }
    } else if (inherits(z, "mcs_plot_grid")) {
      nc <- min(attr(z, "ncol") %||% 2L, length(z))
      out <- c(out, list(list(type = "plot", value = z, rows = ceiling(length(z) / nc))))
    } else if (inherits(z, "mcs_plots")) {
      for (g in unclass(z)) out <- c(out, list(list(type = "plot", value = g, rows = 1L)))
    } else {
      out <- c(out, list(list(type = "plot", value = z, rows = 1L)))
    }
  }
  out
}

#' Document Word (officer) amb tots els elements
#' @noRd
.build_docx <- function(x, landscape, width, height, template = NULL, call = rlang::caller_env()) {
  template <- template %||% getOption("mcstabs.template")
  if (!is.null(template)) template <- .check_template(template, call = call)
  if (!is.null(landscape) && (!is.logical(landscape) || length(landscape) != 1L || is.na(landscape))) {
    cli::cli_abort("{.arg landscape} ha de ser {.code TRUE}, {.code FALSE} o {.code NULL}.", call = call)
  }
  for (a in c("width", "height")) {
    v <- get(a)
    if (!is.numeric(v) || length(v) != 1L || is.na(v) || v <= 0) {
      cli::cli_abort("{.arg {a}} ha de ser un nombre positiu (polzades).", call = call)
    }
  }
  items <- .export_items(x, call)
  is_t  <- vapply(items, function(it) it$type == "table", logical(1))
  # Si les taules caben en vertical, no es toquen. Si alguna no hi cap:
  # pàgina horitzontal, lletra de 9 pt i ajust a l'amplada útil.
  fits <- rep(TRUE, length(items))
  fits[is_t] <- vapply(items[is_t], function(it) .ft_width(it$value) <= .page_width("portrait"),
                       logical(1))
  if (is.null(landscape)) landscape <- !all(fits)
  max_w <- .page_width(if (landscape) "landscape" else "portrait")
  width <- min(width, max_w)

  sect <- officer::prop_section(
    page_size    = officer::page_size(width = 8.27, height = 11.69,
                                      orient = if (landscape) "landscape" else "portrait"),
    page_margins = officer::page_mar(top = 0.79, bottom = 0.79, left = 0.79, right = 0.79)
  )
  doc <- if (is.null(template)) officer::read_docx() else .read_template(template)
  # Amb Word model, les taules fan servir la seva lletra
  t_font <- if (!is.null(template)) {
    getOption("mcstabs.table_style")$font %||% .template_font(template)
  }
  for (k in seq_along(items)) {
    it <- items[[k]]
    if (k > 1L) doc <- officer::body_add_par(doc, "")
    if (it$type == "table") {
      ft <- it$value
      if (!is.null(t_font)) ft <- flextable::font(ft, fontname = t_font, part = "all")
      if (!fits[k]) ft <- .fit_page(ft, max_w = max_w, size = 9)
      doc <- flextable::body_add_flextable(doc, ft)
    } else {
      p <- it$value
      # El gràfic s'insereix dins de la crida perquè officer la pugui avaluar
      instr <- do.call(officer::plot_instr, list(code = bquote(print(.(p)))))
      doc <- officer::body_add_plot(doc, value = instr,
                                    width = width, height = height * it$rows,
                                    res = 300)
    }
  }
  # Amb Word model: es mantenen els seus marges i mida de pàgina (només es
  # gira la pàgina si cal horitzontal)
  if (!is.null(template)) {
    doc <- officer::body_remove(officer::cursor_begin(doc))   # paràgraf buit inicial
    if (!landscape) return(doc)
    sect <- officer::prop_section(page_size = officer::page_size(orient = "landscape"))
  }
  officer::body_set_default_section(doc, sect)
}

#' Obre el Word model i en buida el contingut (es queden els estils, la
#' capçalera, el peu de pàgina i la configuració de la pàgina)
#' @noRd
.read_template <- function(file) {
  doc  <- officer::read_docx(file)
  body <- xml2::xml_find_first(officer::docx_body_xml(doc), "w:body")
  kids <- xml2::xml_children(body)
  kids <- kids[xml2::xml_name(kids) != "sectPr"]
  # Es deixa un paràgraf buit perquè officer hi pugui afegir els elements
  # darrere (s'esborra en acabar, a .build_docx())
  for (k in kids) xml2::xml_remove(k)
  xml2::xml_add_child(body, "w:p", .where = 0)
  officer::cursor_begin(doc)
}
