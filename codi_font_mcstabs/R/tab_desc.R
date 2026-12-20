#' Taula 1: descriptiva de les variables
#'
#' Resumeix un conjunt de variables, de forma global o per grups, amb el
#' format de taula del Servei de Consultoria Matemàtica. És una taula
#' només descriptiva: no fa contrastos ni mostra p-valors.
#'
#' **Tipus de variable i estadístics**
#'
#' | Tipus          | Detecció automàtica                     | Estadístics                          |
#' |----------------|-----------------------------------------|--------------------------------------|
#' | `continuous`   | numèrica amb més de 10 valors diferents | n, mitjana ± DE, \[mín; màx\]        |
#' | `discrete`     | numèrica amb 3 a 10 valors diferents    | n, mediana \[Q1; Q3\], \[mín; màx\] |
#' | `skewed`       | mai (només si es demana amb `type`)     | n, mediana \[Q1; Q3\], \[mín; màx\]  |
#' | `categorical`  | factor, caràcter, lògica o numèrica amb només 2 valors (p. ex. 0/1) | n, n (%) de cada categoria |
#'
#' **Com és la taula**
#'
#' Les variables surten una a sota de l'altra, en l'ordre de `vars`. Cada
#' variable té una fila amb el seu nom (en negreta) i, a sota, amb sagnat:
#'
#' * numèriques: `n`, `Mitjana ± DE` (contínues) o `Mediana [Q1; Q3]`
#'   (discretes i asimètriques) i `[Mín; Màx]`;
#' * categòriques: `n` i una fila per categoria amb n (%).
#'
#' Hi ha una columna "Global (N = ...)" i, si hi ha `group`, una columna per
#' grup ("Home (N = ...)", ...). Els percentatges es calculen sobre els
#' valors vàlids (sense mancants). No hi ha fila de mancants: la fila `n`
#' mostra els valors vàlids de cada variable.
#'
#' @param data `data.frame` amb les dades.
#' @param vars Variables a resumir. Vector de noms de columna; si un element
#'   té nom, el nom és la columna i el valor l'etiqueta que es mostrarà, p. ex.
#'   `c("age" = "Edat (anys)", "sex")`. Sense etiqueta, s'usa l'atribut
#'   `label` de la columna o, si no en té, el nom de la columna. Si és `NULL`,
#'   s'usen totes les columnes excepte `group`.
#' @param group Nom (text) de la variable de grup, o `NULL` per a una sola
#'   columna global. Amb grup, es mostra una columna per grup i una de
#'   "Global". Les observacions amb el grup mancant s'exclouen (amb avís).
#' @param type Vector amb nom per forçar el tipus d'alguna variable, p. ex.
#'   `c(age = "skewed", ph.ecog = "categorical")`. Valors possibles:
#'   `"continuous"`, `"discrete"`, `"skewed"`, `"categorical"`.
#' @param digits Nombre de decimals de mitjanes, DE, medianes, quartils,
#'   mínims, màxims i percentatges. Per defecte 1.
#' @param language Idioma de la taula: `"ca"`, `"es"` o `"en"`. Per defecte,
#'   el fixat amb [set_mcs_language()] o, si no n'hi ha, `"ca"`.
#' @param theme Tema visual. Per defecte, el fixat amb [set_mcs_theme()] o,
#'   si no n'hi ha, `"mcs"`.
#'
#' @return Un objecte `flextable`, llest per veure'l a RStudio o exportar-lo
#'   amb [export_word()].
#'
#' @seealso [set_mcs_language()], [set_mcs_theme()], [export_word()]
#'
#' @examples
#' if (requireNamespace("survival", quietly = TRUE)) {
#'   d <- survival::lung
#'   d$sex <- factor(d$sex, levels = 1:2, labels = c("Home", "Dona"))
#'
#'   tab_desc(d,
#'     vars  = c("age" = "Edat (anys)", "ph.ecog" = "ECOG",
#'               "ph.karno" = "Karnofsky (metge)", "wt.loss" = "Pèrdua de pes (lliures)"),
#'     group = "sex"
#'   )
#' }
#' @export
tab_desc <- function(data,
                     vars = NULL,
                     group = NULL,
                     type = NULL,
                     digits = 1,
                     language = NULL,
                     theme = NULL) {

  # 1. Comprovacions d'entrada -------------------------------------------------
  if (!is.data.frame(data)) {
    cli::cli_abort("{.arg data} ha de ser un {.cls data.frame}.")
  }
  if (!is.null(group)) {
    if (!is.character(group) || length(group) != 1L || !group %in% names(data)) {
      cli::cli_abort("{.arg group} ha de ser el nom d'una columna de {.arg data}.")
    }
  }
  if (!is.numeric(digits) || length(digits) != 1L || digits < 0) {
    cli::cli_abort("{.arg digits} ha de ser un nombre enter no negatiu.")
  }
  digits   <- as.integer(digits)
  language <- .check_language(language)
  theme    <- .check_theme(theme)

  # 2. Variables, etiquetes i tipus --------------------------------------------
  vinfo <- .resolve_vars(data, vars, group)
  if (!is.null(group) && group %in% vinfo$var) {
    cli::cli_abort("La variable de grup {.var {group}} no pot ser tamb\u00e9 a {.arg vars}.")
  }
  types <- .detect_types(data, vinfo$var, type)

  # 3. Dades de treball i grups de columnes -----------------------------------
  dat <- as.data.frame(data)[, c(vinfo$var, group), drop = FALSE]
  if (!is.null(group)) {
    n_na <- sum(is.na(dat[[group]]))
    if (n_na > 0) {
      cli::cli_warn("S'exclouen {n_na} observaci{?\u00f3/ons} amb {.var {group}} mancant.")
      dat <- dat[!is.na(dat[[group]]), , drop = FALSE]
    }
    dat[[group]] <- droplevels(as.factor(dat[[group]]))
  }
  if (!nrow(dat)) {
    cli::cli_abort(if (is.null(group)) "{.arg data} no t\u00e9 cap fila: no hi ha res a resumir."
                   else "No queda cap observaci\u00f3: {.var {group}} \u00e9s mancant a totes les files.")
  }
  # Cada grup de columnes = files de dat que hi entren (Global sempre primer)
  cols <- list(seq_len(nrow(dat)))
  names(cols) <- .tr("global", language)
  if (!is.null(group)) {
    lv <- levels(dat[[group]])
    cols <- c(cols, stats::setNames(lapply(lv, function(l) which(dat[[group]] == l)), lv))
  }
  col_titles <- paste0(names(cols), " (N = ", lengths(cols), ")")
  n_grp <- length(cols)

  # 4-5. Files de la taula (nom de cada variable i estadístics a sota) ------
  rows <- .desc_rows(dat, vinfo, types, cols, digits, language)

  # 6. Taula final -------------------------------------------------------------
  kinds <- vapply(rows, `[[`, character(1), "kind")
  ft <- .desc_flextable(rows, kinds, col_titles, n_grp, theme)
  size  <- .theme_pars(theme)$size
  # Amplada disponible: la del text del document si s'està fent Knit a Word o
  # PDF; si no (pantalla), la d'una pàgina horitzontal.
  doc_w <- .knit_width()
  max_w <- doc_w %||% .page_width("landscape")
  if (.natural_width(ft, size = size) > max_w) size <- size - 1

  if (!is.null(doc_w)) {
    # Knit a Word/PDF: la taula s'ajusta a l'amplada del text (etiquetes en
    # dues línies, columnes de grup iguals i, si cal, lletra més petita)
    return(.fit_page(ft, max_w = doc_w, size = size))
  }
  # Pantalla (Viewer de RStudio, HTML): amplades naturals i, si la taula és
  # ampla, ocupa el 100% de la finestra i el text s'ajusta.
  ft <- .fit_page(ft, max_w = Inf, size = size)
  if (.ft_width(ft) > .page_width("portrait")) {
    ft <- flextable::set_table_properties(ft, layout = "fixed", width = 1)
  }
  ft
}

#' Munta el flextable a partir de les files calculades
#' @noRd
.desc_flextable <- function(rows, kinds, col_titles, n_grp, theme) {
  keys <- c("label", paste0("g", seq_len(n_grp), "_1"))
  df <- as.data.frame(do.call(rbind, lapply(rows, function(r) c(r$label, r$cells))),
                      stringsAsFactors = FALSE)
  names(df) <- keys

  ft <- flextable::flextable(df, col_keys = keys)
  hdr <- stats::setNames(as.list(c("", col_titles)), keys)
  ft <- flextable::set_header_labels(ft, values = hdr)
  .style_desc(ft, theme, kinds = kinds, n_grp = n_grp, per_grp = 1L)
}
