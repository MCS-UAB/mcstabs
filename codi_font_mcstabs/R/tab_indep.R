#' Taula 2: comparació de grups independents
#'
#' Compara un conjunt de variables entre els grups de `group` (grups
#' independents: cada persona és només en un grup). Té el mateix format que
#' [tab_desc()] (blocs per tipus de variable, una columna per grup) i hi
#' afegeix una última columna amb el p-valor de cada variable.
#'
#' **Prova que es fa a cada variable**
#'
#' | Tipus | 2 grups | 3 grups o més |
#' |-------|---------|---------------|
#' | `continuous`, normal a tots els grups | t de Welch | ANOVA de Welch |
#' | `continuous`, no normal en algun grup | U de Mann-Whitney | Kruskal-Wallis |
#' | `discrete` i `skewed` (sempre)         | U de Mann-Whitney | Kruskal-Wallis |
#' | `categorical` | khi quadrat o exacta de Fisher | khi quadrat o exacta de Fisher |
#'
#' * **Normalitat**: a cada grup, prova de Shapiro-Wilk. És normal si
#'   p \eqn{\ge} 0.05 a tots els grups. Un grup amb menys de 3 valors es
#'   considera no normal i un grup amb més de 5000 valors es considera normal
#'   (amb mostres tan grans la mitjana segueix una distribució normal).
#' * **Paramètriques**: sempre les versions de Welch (com fa R per defecte),
#'   que serveixen tant si la dispersió dels grups és igual com si no.
#' * **Categòriques**: khi quadrat de Pearson (`stats::chisq.test()`, que a
#'   les taules 2 × 2 aplica la correcció de Yates) si es
#'   compleix la regla de Cochran (cap freqüència esperada < 1 i com a molt un
#'   20% de les esperades < 5). Si no es compleix, prova exacta de Fisher.
#'   Si la taula és tan gran que el càlcul exacte no és possible, el p-valor
#'   de Fisher s'obté per simulació de Monte Carlo (100000 rèpliques).
#' * Amb `test` es pot forçar la prova paramètrica o no paramètrica d'una
#'   variable numèrica; la prova concreta es tria pel nombre de grups.
#'
#' **Post-hoc**: amb 3 grups o més, per a cada variable amb p < 0.05 es
#' comparen els grups per parelles i, a sota de la taula principal, surt una
#' segona taula amb una fila per a cada una d'aquestes variables i una
#' columna per parella. La prova depèn de la prova global: Games-Howell
#' (ANOVA de Welch), Dunn (Kruskal-Wallis) o khi quadrat / Fisher per
#' parelles (categòriques). A Dunn i a les categòriques, els p-valors
#' s'ajusten amb el mètode de Holm; Games-Howell ja porta la correcció. Es desactiva amb `posthoc = FALSE`.
#'
#' **p-valors**: amb `p_digits` decimals (3 per defecte) i "<0.001" quan són
#' més petits. El fons de la cel·la és blanc si p \eqn{\ge} 0.05 i es fa més
#' vermell com més petit és el p-valor (vermell intens si p < 0.001). Cada
#' p-valor porta una lletra (a, b, ...) que indica la prova feta, i a sota de
#' la taula hi ha una sola línia amb la llegenda de les proves utilitzades.
#'
#' @inheritParams tab_desc
#' @param group Nom (text) de la variable de grup. Obligatori. Ha de tenir 2
#'   grups o més. Les observacions amb el grup mancant s'exclouen (amb avís).
#' @param test Vector amb nom per forçar el tipus de prova d'una variable
#'   numèrica, p. ex. `c(age = "nonparametric", wt.loss = "parametric")`.
#'   Valors possibles: `"auto"`, `"parametric"`, `"nonparametric"`.
#' @param global Si és `TRUE`, s'afegeix una columna "Global" (tota la
#'   mostra) abans dels grups. Per defecte `FALSE`.
#' @param posthoc Si és `TRUE` (per defecte) i hi ha 3 grups o més, surt la
#'   taula de comparacions per parelles de les variables amb p < 0.05.
#' @param p_digits Decimals dels p-valors. Per defecte 3.
#' @param layout Disposició de les columnes de cada grup, com a
#'   [tab_desc()]: `"auto"`, `"wide"` o `"compact"`.
#'
#' @return Un objecte `flextable`, llest per veure'l a RStudio, fer Knit a
#'   Word o exportar-lo amb [export_word()]. L'atribut `"tests"` és un
#'   `data.frame` amb la prova i el p-valor exacte de cada variable. Si hi
#'   ha post-hoc, la taula de post-hoc es guarda a l'atribut `"posthoc"` (i
#'   el seu atribut `"tests"` té el p-valor de cada parella); en fer Knit,
#'   a la pantalla i amb [export_word()] surten les dues taules.
#'
#' @seealso [tab_desc()], [export_word()], [mcs_manual()]
#'
#' @examples
#' if (requireNamespace("survival", quietly = TRUE)) {
#'   d <- survival::lung
#'   d$sex <- factor(d$sex, levels = 1:2, labels = c("Home", "Dona"))
#'   d$status <- factor(d$status, levels = 1:2, labels = c("Censurat", "Mort"))
#'
#'   tab_indep(d,
#'     vars  = c("age" = "Edat (anys)", "ph.ecog" = "ECOG",
#'               "wt.loss" = "Pèrdua de pes (lliures)", "status" = "Estat"),
#'     group = "sex"
#'   )
#' }
#' @export
tab_indep <- function(data,
                      vars = NULL,
                      group,
                      type = NULL,
                      test = NULL,
                      global = FALSE,
                      posthoc = TRUE,
                      digits = 1,
                      p_digits = 3,
                      language = NULL,
                      theme = NULL,
                      layout = c("auto", "wide", "compact")) {

  # 1. Comprovacions d'entrada -------------------------------------------------
  if (!is.data.frame(data)) {
    cli::cli_abort("{.arg data} ha de ser un {.cls data.frame}.")
  }
  if (missing(group) || is.null(group)) {
    cli::cli_abort("Cal indicar {.arg group}: la variable que separa els grups.")
  }
  if (!is.character(group) || length(group) != 1L || !group %in% names(data)) {
    cli::cli_abort("{.arg group} ha de ser el nom d'una columna de {.arg data}.")
  }
  if (!is.numeric(digits) || length(digits) != 1L || digits < 0) {
    cli::cli_abort("{.arg digits} ha de ser un nombre enter no negatiu.")
  }
  if (!is.numeric(p_digits) || length(p_digits) != 1L || p_digits < 1) {
    cli::cli_abort("{.arg p_digits} ha de ser un nombre enter positiu.")
  }
  if (!is.logical(global) || length(global) != 1L || is.na(global)) {
    cli::cli_abort("{.arg global} ha de ser {.code TRUE} o {.code FALSE}.")
  }
  if (!is.logical(posthoc) || length(posthoc) != 1L || is.na(posthoc)) {
    cli::cli_abort("{.arg posthoc} ha de ser {.code TRUE} o {.code FALSE}.")
  }
  digits   <- as.integer(digits)
  p_digits <- as.integer(p_digits)
  language <- .check_language(language)
  theme    <- .check_theme(theme)
  layout <- .match_opt(layout, "layout")

  # 2. Variables, etiquetes, tipus i proves forçades ---------------------------
  vinfo <- .resolve_vars(data, vars, group)
  if (group %in% vinfo$var) {
    cli::cli_abort("La variable de grup {.var {group}} no pot ser tamb\u00e9 a {.arg vars}.")
  }
  types  <- .detect_types(data, vinfo$var, type)
  method <- .check_test(test, types)

  # 3. Dades de treball i grups de columnes -----------------------------------
  dat <- as.data.frame(data)[, c(vinfo$var, group), drop = FALSE]
  n_na <- sum(is.na(dat[[group]]))
  if (n_na > 0) {
    cli::cli_warn("S'exclouen {n_na} observaci{?\u00f3/ons} amb {.var {group}} mancant.")
    dat <- dat[!is.na(dat[[group]]), , drop = FALSE]
  }
  dat[[group]] <- droplevels(as.factor(dat[[group]]))
  lv <- levels(dat[[group]])
  if (length(lv) < 2L) {
    cli::cli_abort("{.var {group}} ha de tenir com a m\u00ednim 2 grups (en t\u00e9 {length(lv)}).")
  }
  cols <- stats::setNames(lapply(lv, function(l) which(dat[[group]] == l)), lv)
  if (global) {
    cols <- c(stats::setNames(list(seq_len(nrow(dat))), .tr("global", language)), cols)
  }
  col_titles <- paste0(names(cols), " (N = ", lengths(cols), ")")
  n_grp <- length(cols)

  # 4. Estadístics (igual que la Taula 1) i proves ----------------------------
  rows  <- .desc_rows(dat, vinfo, types, cols, digits, language)
  kinds <- vapply(rows, `[[`, character(1), "kind")
  tests <- do.call(rbind, lapply(vinfo$var, function(v) {
    r <- .indep_test(dat[[v]], dat[[group]], types[[v]], method[[v]])
    data.frame(var = v, label = vinfo$label[vinfo$var == v], type = types[[v]],
               test = r$test, p = r$p, stringsAsFactors = FALSE)
  }))
  # Lletra de cada prova, per ordre d'aparició a la taula
  row_var <- vapply(rows, function(r) r$var, character(1))
  used <- unique(stats::na.omit(tests$test[match(row_var[kinds == "var"], tests$var)]))
  tests$letter <- letters[match(tests$test, used)]
  tests$test_name <- vapply(tests$test, function(k) if (is.na(k)) NA_character_ else .tr(k, language),
                            character(1))

  # 5. Taula final -------------------------------------------------------------
  p_info <- list(
    i      = which(kinds == "var"),
    p      = tests$p[match(row_var[kinds == "var"], tests$var)],
    letter = tests$letter[match(row_var[kinds == "var"], tests$var)],
    digits = p_digits
  )
  build <- function(compact) {
    .indep_flextable(rows, kinds, types, col_titles, n_grp, theme, compact, p_info, language)
  }
  ft   <- build(compact = FALSE)
  size <- .mcs_themes[[theme]]$size
  doc_w <- .knit_width()
  max_w <- doc_w %||% .page_width("landscape")
  compact <- switch(layout,
    wide    = FALSE,
    compact = TRUE,
    auto    = .natural_width(ft, size = size - 1) > 1.15 * max_w
  )
  if (compact) ft <- build(compact = TRUE)
  if (.natural_width(ft, size = size) > max_w) size <- size - 1

  if (!is.null(doc_w)) {
    ft <- .fit_page(ft, max_w = doc_w, size = size)
  } else {
    ft <- .fit_page(ft, max_w = Inf, size = size)
    if (.ft_width(ft) > .page_width("portrait")) {
      ft <- flextable::set_table_properties(ft, layout = "fixed", width = 1)
    }
  }
  ft <- .add_test_legend(ft, tests, used, theme)
  attr(ft, "tests") <- tests[, c("var", "label", "type", "test_name", "letter", "p")]

  # 6. Post-hoc: segona taula amb les variables significatives ---------------
  if (posthoc) {
    sig <- .posthoc_sig(tests)
    ph  <- .posthoc_table(sig, lapply(sig$var, function(v) dat[[v]]), dat[[group]],
                          p_digits, theme, language, doc_w, size)
    if (!is.null(ph)) {
      attr(ft, "posthoc") <- ph
      class(ft) <- c("mcs_table", class(ft))
    }
  }
  ft
}

#' Valida l'argument `test` i retorna el mètode de cada variable
#' @noRd
.check_test <- function(test, types, call = rlang::caller_env()) {
  method <- stats::setNames(rep("auto", length(types)), names(types))
  if (is.null(test)) return(method)
  valid <- c("auto", "parametric", "nonparametric")
  if (is.null(names(test)) || any(!nzchar(names(test)))) {
    cli::cli_abort("{.arg test} ha de ser un vector amb noms, p. ex. {.code c(age = \"nonparametric\")}.",
                   call = call)
  }
  bad_t <- setdiff(test, valid)
  if (length(bad_t)) {
    cli::cli_abort("Prova no v\u00e0lida a {.arg test}: {.val {vec_i(bad_t)}}. Opcions: {.val {vec_o(valid)}}.", call = call)
  }
  bad_v <- setdiff(names(test), names(types))
  if (length(bad_v)) {
    cli::cli_abort("{.arg test} inclou variables que no s\u00f3n a {.arg vars}: {.val {vec_i(bad_v)}}.", call = call)
  }
  cat_v <- names(test)[types[names(test)] == "categorical"]
  if (length(cat_v)) {
    cli::cli_abort(c("{.arg test} nom\u00e9s serveix per a variables num\u00e8riques.",
                     "i" = "{.val {vec_i(cat_v)}} {?\u00e9s/s\u00f3n} categ\u00f2ric{?a/ues}: la prova (khi quadrat o Fisher) es tria sola."),
                   call = call)
  }
  method[names(test)] <- test
  method
}

#' Fa la prova adequada per a una variable i retorna list(test, p)
#'
#' `test` és la clau del diccionari (p. ex. "t_welch") o `NA` si no es pot
#' fer cap prova (menys de 2 grups amb dades, variable constant...).
#' @noRd
.indep_test <- function(x, g, type, method = "auto") {
  none <- list(test = NA_character_, p = NA_real_)
  ok <- !is.na(x)
  x <- x[ok]; g <- droplevels(g[ok])
  if (type == "categorical") return(.test_categorical(x, g))

  # Numèriques: calen almenys 2 grups amb 2 valors o més
  keep <- g %in% names(which(table(g) >= 2))
  x <- x[keep]; g <- droplevels(g[keep])
  k <- nlevels(g)
  if (k < 2L || length(unique(x)) < 2L) return(none)

  param <- switch(method,
    parametric    = TRUE,
    nonparametric = FALSE,
    auto          = type == "continuous" && all(tapply(x, g, .is_normal))
  )
  res <- tryCatch({
    if (param) {
      if (k == 2L) {
        list(test = "t_welch", p = stats::t.test(x ~ g)$p.value)
      } else {
        list(test = "anova_welch", p = stats::oneway.test(x ~ g)$p.value)
      }
    } else if (k == 2L) {
      list(test = "mann_whitney", p = suppressWarnings(stats::wilcox.test(x ~ g))$p.value)
    } else {
      list(test = "kruskal", p = stats::kruskal.test(x ~ g)$p.value)
    }
  }, error = function(e) none)
  if (!is.finite(res$p)) res$p <- NA_real_
  res
}

#' Normalitat d'un grup amb Shapiro-Wilk (p >= 0.05)
#'
#' Menys de 3 valors diferents: no normal; més de 5000 valors: normal.
#' @noRd
.is_normal <- function(x) {
  n <- length(x)
  if (n < 3L || length(unique(x)) < 3L) return(FALSE)
  if (n > 5000L) return(TRUE)
  p <- tryCatch(stats::shapiro.test(x)$p.value, error = function(e) NA_real_)
  !is.na(p) && p >= 0.05
}

#' Prova per a una variable categòrica: khi quadrat o exacta de Fisher
#' @noRd
.test_categorical <- function(x, g) {
  none <- list(test = NA_character_, p = NA_real_)
  tab <- table(as.character(x), g)
  tab <- tab[rowSums(tab) > 0, colSums(tab) > 0, drop = FALSE]
  if (nrow(tab) < 2L || ncol(tab) < 2L) return(none)

  # Regla de Cochran: cap esperada < 1 i com a molt un 20% de les esperades < 5
  e <- outer(rowSums(tab), colSums(tab)) / sum(tab)
  if (all(e >= 1) && mean(e < 5) <= 0.2) {
    return(list(test = "chisq", p = suppressWarnings(stats::chisq.test(tab))$p.value))
  }
  exact <- tryCatch(stats::fisher.test(tab, workspace = 2e7)$p.value, error = function(e) NULL)
  if (!is.null(exact)) return(list(test = "fisher", p = exact))

  # Taula massa gran per al càlcul exacte: simulació de Monte Carlo, amb una
  # llavor fixa (resultat reproduïble) sense tocar la de l'usuari
  has_seed <- exists(".Random.seed", envir = globalenv(), inherits = FALSE)
  if (has_seed) old_seed <- get(".Random.seed", envir = globalenv())
  on.exit(if (has_seed) assign(".Random.seed", old_seed, envir = globalenv())
          else rm(".Random.seed", envir = globalenv()))
  set.seed(20261210)
  list(test = "fisher_sim",
       p = stats::fisher.test(tab, simulate.p.value = TRUE, B = 1e5)$p.value)
}

#' Escriu un p-valor amb `digits` decimals ("<0.001" si és més petit)
#' @noRd
.fmt_p <- function(p, digits = 3) {
  lim <- 10^-digits
  ifelse(is.na(p), "-",
         ifelse(p < lim, paste0("<", formatC(lim, format = "f", digits = digits)),
                formatC(p, format = "f", digits = digits)))
}

#' Color de fons de la cel·la del p-valor
#'
#' Blanc si p >= 0.05 (o no hi ha p); de rosa clar (p just per sota de 0.05)
#' a vermell (p = 0.001), en escala logarítmica; vermell intens si p < 0.001.
#' @noRd
.p_bg <- function(p) {
  out <- rep("#FFFFFF", length(p))
  sig <- !is.na(p) & p < 0.05
  ramp <- grDevices::colorRamp(c("#FDE0DD", "#EF8A80"))
  t <- (-log10(pmax(p[sig], 0.001)) - -log10(0.05)) / (3 - -log10(0.05))
  out[sig] <- grDevices::rgb(ramp(pmin(pmax(t, 0), 1)), maxColorValue = 255)
  out[!is.na(p) & p < 0.001] <- "#E0453A"
  out
}

#' Munta el flextable de la Taula 2: estadístics per grup + columna de p
#' @noRd
.indep_flextable <- function(rows, kinds, types, col_titles, n_grp, theme, compact,
                             p_info, language) {
  per_grp <- if (compact) 1L else 3L
  cells <- lapply(rows, function(r) {
    if (!compact) return(r$cells)
    m <- matrix(r$cells, nrow = 3)
    apply(m, 2, function(z) paste(z[nzchar(z)], collapse = "\n"))
  })
  p_txt <- rep("", length(rows))
  p_txt[p_info$i] <- .fmt_p(p_info$p, p_info$digits)
  keys <- c("label", paste0("g", rep(seq_len(n_grp), each = per_grp), "_", seq_len(per_grp)), "p")
  df <- as.data.frame(do.call(rbind, Map(function(r, cl, p) c(r$label, cl, p), rows, cells, p_txt)),
                      stringsAsFactors = FALSE)
  names(df) <- keys

  ft <- flextable::flextable(df, col_keys = keys)
  hdr <- stats::setNames(as.list(c("", rep(col_titles, each = per_grp), .tr("p", language))), keys)
  ft <- flextable::set_header_labels(ft, values = hdr)
  ft <- .style_desc(ft, theme, kinds = kinds, n_grp = n_grp, per_grp = per_grp,
                    cat_block = if (compact) integer() else .cat_block_rows(kinds, types),
                    p_col = TRUE)

  # Columna p: lletra de la prova en superíndex i fons segons el p-valor
  for (k in seq_along(p_info$i)) {
    if (is.na(p_info$letter[k])) next
    ft <- flextable::compose(ft, i = p_info$i[k], j = "p", part = "body",
                             value = flextable::as_paragraph(
                               flextable::as_chunk(p_txt[p_info$i[k]]),
                               flextable::as_sup(p_info$letter[k])))
  }
  ft <- flextable::bg(ft, i = p_info$i, j = "p", bg = .p_bg(p_info$p), part = "body")
  ft <- flextable::align(ft, j = "p", align = "center", part = "all")
  ft <- flextable::valign(ft, j = "p", valign = "center", part = "body")
  flextable::autofit(ft)
}

#' Afegeix l'única nota de la taula: la llegenda de les proves utilitzades
#' @noRd
.add_test_legend <- function(ft, tests, used, theme, norm_txt = NULL) {
  if (!length(used)) return(ft)
  th <- .mcs_themes[[theme]]
  nm <- tests$test_name[match(used, tests$test)]
  chunks <- unlist(lapply(seq_along(used), function(k) {
    c(list(flextable::as_sup(letters[k]), flextable::as_chunk(paste0(" ", nm[k]))),
      if (k < length(used)) list(flextable::as_chunk("; ")))
  }), recursive = FALSE)
  if (!is.null(norm_txt)) chunks <- c(chunks, list(flextable::as_chunk(paste0(". ", norm_txt))))
  ft <- flextable::add_footer_lines(ft, values = "")
  ft <- flextable::compose(ft, i = 1, j = 1, part = "footer",
                           value = do.call(flextable::as_paragraph, chunks))
  ft |>
    flextable::font(fontname = th$font, part = "footer") |>
    flextable::fontsize(size = th$size - 2, part = "footer") |>
    flextable::color(color = th$col_text, part = "footer") |>
    flextable::align(align = "left", part = "footer") |>
    flextable::padding(padding.top = 3, part = "footer")
}
