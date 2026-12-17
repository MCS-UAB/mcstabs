#' Taula de tendència: el resultat canvia de manera ordenada entre categories?
#'
#' Descriu un conjunt de variables a cada categoria d'una variable ordenada
#' (`group`, p. ex. grups d'edat <60, 60-69, 70+) i diu si hi ha
#' **tendència**: si el resultat puja (o baixa) de manera ordenada a mesura
#' que s'avança de categoria. Té el mateix format que [tab_desc()] i
#' [tab_indep()] (blocs per tipus de variable, una columna per categoria) i hi
#' afegeix dues columnes al final: **R²** i **p tendència**.
#'
#' **Ordre de les categories**: és el dels nivells del factor `group`
#' (`levels()`), i cada categoria rep una puntuació 1, 2, 3... Si `group` és
#' numèrica, l'ordre és de menor a major. Si és text, l'ordre és alfabètic i
#' surt un avís: millor convertir-la abans en factor amb
#' `factor(x, levels = c("<60", "60-69", "70+"))`.
#'
#' **Prova que es fa a cada variable**
#'
#' | Tipus de variable | Prova | R² |
#' |-------------------|-------|----|
#' | numèrica, normal a totes les categories | regressió lineal (Pearson) | sí |
#' | numèrica no normal, `discrete` o `skewed` | correlació de Spearman | sí |
#' | Sí/No (2 categories) | Cochran-Armitage | – |
#' | 3 categories o més, ordenades | lineal per lineal | – |
#' | 3 categories o més, sense ordre | khi quadrat o Fisher (associació, no tendència) | – |
#'
#' * **Normalitat**: a cada categoria de `group`, Shapiro-Wilk, com a
#'   [tab_indep()].
#' * **Regressió lineal**: model `variable ~ puntuació` (1, 2, 3...). La p és
#'   la de la pendent (igual que la de la correlació de Pearson).
#' * **Spearman**: correlació de rangs entre la variable i la puntuació.
#' * **R²**: proporció de la variabilitat de la variable explicada per la
#'   categoria (puntuació). Va d'acord amb la prova: amb regressió lineal és
#'   l'R² del model; amb Spearman és el \eqn{\rho^2} de Spearman (la
#'   correlació de Spearman al quadrat). A les categòriques surt "–".
#' * **Cochran-Armitage**: mira si el percentatge de "Sí" puja o baixa de
#'   manera ordenada entre categories (`stats::prop.trend.test()`).
#' * **Lineal per lineal**:
#'   \eqn{M^2 = (N-1) r^2}, amb r la correlació entre les puntuacions de
#'   les dues variables; khi quadrat amb 1 grau de llibertat.
#' * Una variable categòrica de 3 categories o més es considera **ordenada**
#'   si és un factor ordenat (`factor(..., ordered = TRUE)`). Si no ho és, es
#'   fa la prova d'associació (khi quadrat, o Fisher si no es compleix la regla
#'   de Cochran, com a [tab_indep()]). Es pot forçar amb `test`.
#'
#' @inheritParams tab_indep
#' @param group Nom (text) de la variable ordenada que fa de columnes (p. ex.
#'   `"Edad.cat"`). Obligatori. Ha de tenir 2 categories o més. Les
#'   observacions amb `group` mancant s'exclouen (amb avís).
#' @param test Vector amb nom per forçar la prova d'una variable. Numèriques:
#'   `"auto"`, `"parametric"` (regressió lineal) o `"nonparametric"`
#'   (Spearman). Categòriques: `"auto"`, `"trend"` (tendència: Cochran-Armitage
#'   o lineal per lineal) o `"association"` (khi quadrat o Fisher). P. ex.
#'   `c(Dias = "nonparametric", Valoracion.salud = "trend")`.
#'
#' @return Un objecte `flextable`, llest per veure'l a RStudio, fer Knit a
#'   Word o exportar-lo amb [export_word()]. L'atribut `"tests"` és un
#'   `data.frame` amb la prova, l'R² i el p-valor exacte de cada variable.
#'
#' @seealso [tab_indep()], [tab_desc()], [export_word()], [mcs_manual()]
#'
#' @examples
#' if (requireNamespace("survival", quietly = TRUE)) {
#'   d <- survival::lung
#'   d$edat_cat <- cut(d$age, c(0, 60, 70, Inf), right = FALSE,
#'                     labels = c("<60", "60-69", "70+"))
#'   d$status <- factor(d$status, levels = 1:2, labels = c("Censurat", "Mort"))
#'   d$ph.ecog <- factor(d$ph.ecog, ordered = TRUE)
#'
#'   tab_trend(d,
#'     vars  = c("wt.loss" = "Pèrdua de pes (lliures)", "meal.cal" = "Calories",
#'               "status" = "Estat", "ph.ecog" = "ECOG"),
#'     group = "edat_cat"
#'   )
#' }
#' @export
tab_trend <- function(data,
                      vars = NULL,
                      group,
                      type = NULL,
                      test = NULL,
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
    cli::cli_abort("Cal indicar {.arg group}: la variable ordenada (p. ex. grups d'edat).")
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
  digits    <- as.integer(digits)
  p_digits  <- as.integer(p_digits)
  language  <- .check_language(language)
  theme     <- .check_theme(theme)
  layout <- .match_opt(layout, "layout")

  # 2. Variables, etiquetes, tipus i proves forçades ---------------------------
  vinfo <- .resolve_vars(data, vars, group)
  if (group %in% vinfo$var) {
    cli::cli_abort("La variable {.var {group}} no pot ser tamb\u00e9 a {.arg vars}.")
  }
  types  <- .detect_types(data, vinfo$var, type)
  method <- .check_trend_test(test, types)

  # 3. Dades de treball i categories ordenades ---------------------------------
  dat <- as.data.frame(data)[, c(vinfo$var, group), drop = FALSE]
  n_na <- sum(is.na(dat[[group]]))
  if (n_na > 0) {
    cli::cli_warn("S'exclouen {n_na} observaci{?\u00f3/ons} amb {.var {group}} mancant.")
    dat <- dat[!is.na(dat[[group]]), , drop = FALSE]
  }
  g <- dat[[group]]
  if (is.character(g) || is.logical(g)) {
    g <- factor(g)
    cli::cli_warn(c(
      "{.var {group}} \u00e9s text: les categories s'ordenen alfab\u00e8ticament ({.val {vec_i(levels(g))}}).",
      "i" = "Si l'ordre no \u00e9s aquest, converteix-la abans en factor amb {.code factor(x, levels = ...)}."
    ))
  }
  dat[[group]] <- droplevels(as.factor(g))
  lv <- levels(dat[[group]])
  if (length(lv) < 2L) {
    cli::cli_abort("{.var {group}} ha de tenir com a m\u00ednim 2 categories (en t\u00e9 {length(lv)}).")
  }
  cols <- stats::setNames(lapply(lv, function(l) which(dat[[group]] == l)), lv)
  col_titles <- paste0(names(cols), " (N = ", lengths(cols), ")")
  n_grp <- length(cols)
  score <- as.integer(dat[[group]])

  # 4. Estadístics (igual que la Taula 1) i proves ----------------------------
  rows  <- .desc_rows(dat, vinfo, types, cols, digits, language)
  kinds <- vapply(rows, `[[`, character(1), "kind")
  tests <- do.call(rbind, lapply(vinfo$var, function(v) {
    r <- .trend_test(dat[[v]], score, types[[v]], method[[v]])
    data.frame(var = v, label = vinfo$label[vinfo$var == v], type = types[[v]],
               test = r$test, r2 = r$r2, p = r$p, stringsAsFactors = FALSE)
  }))
  row_var <- vapply(rows, function(r) r$var, character(1))
  used <- unique(stats::na.omit(tests$test[match(row_var[kinds == "var"], tests$var)]))
  tests$letter <- letters[match(tests$test, used)]
  tests$test_name <- vapply(tests$test, function(k) if (is.na(k)) NA_character_ else .tr(k, language),
                            character(1))

  # 5. Taula final -------------------------------------------------------------
  m <- match(row_var[kinds == "var"], tests$var)
  p_info <- list(
    i      = which(kinds == "var"),
    p      = tests$p[m],
    r2     = tests$r2[m],
    is_num = tests$type[m] != "categorical",
    letter = tests$letter[m],
    digits = p_digits
  )
  build <- function(compact) {
    .trend_flextable(rows, kinds, types, col_titles, n_grp, theme, compact, p_info, language)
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
  attr(ft, "tests") <- tests[, c("var", "label", "type", "test_name", "letter", "r2", "p")]
  ft
}

#' Valida l'argument `test` de tab_trend() i retorna el mètode de cada variable
#' @noRd
.check_trend_test <- function(test, types, call = rlang::caller_env()) {
  method <- stats::setNames(rep("auto", length(types)), names(types))
  if (is.null(test)) return(method)
  if (is.null(names(test)) || any(!nzchar(names(test)))) {
    cli::cli_abort("{.arg test} ha de ser un vector amb noms, p. ex. {.code c(Dias = \"nonparametric\")}.",
                   call = call)
  }
  bad_v <- setdiff(names(test), names(types))
  if (length(bad_v)) {
    cli::cli_abort("{.arg test} inclou variables que no s\u00f3n a {.arg vars}: {.val {vec_i(bad_v)}}.", call = call)
  }
  for (v in names(test)) {
    valid <- if (types[[v]] == "categorical") c("auto", "trend", "association")
             else c("auto", "parametric", "nonparametric")
    if (!test[[v]] %in% valid) {
      cli::cli_abort(c("Prova no v\u00e0lida per a {.var {v}}: {.val {vec_i(test[[v]])}}.",
                       "i" = "Opcions per a aquesta variable: {.val {vec_o(valid)}}."), call = call)
    }
  }
  method[names(test)] <- test
  method
}

#' Prova de tendència d'una variable: retorna list(test, r2, p)
#'
#' `score` és la puntuació (1, 2, 3...) de la categoria de cada observació.
#' @noRd
.trend_test <- function(x, score, type, method = "auto") {
  none <- list(test = NA_character_, r2 = NA_real_, p = NA_real_)
  ok <- !is.na(x)
  x <- x[ok]; score <- score[ok]
  if (length(unique(score)) < 2L || length(unique(x)) < 2L) return(none)

  if (type == "categorical") {
    x <- droplevels(as.factor(x))
    k <- nlevels(x)
    trend <- switch(method,
      trend       = TRUE,
      association = FALSE,
      auto        = k == 2L || is.ordered(x)
    )
    if (!trend) {
      r <- .test_categorical(x, factor(score))
      r$test <- if (is.na(r$test)) NA_character_ else paste0(r$test, "_assoc")
      return(c(r["test"], list(r2 = NA_real_), r["p"]))
    }
    if (k == 2L) {
      succ <- tapply(x == levels(x)[2], score, sum)
      tot  <- tapply(x, score, length)
      p <- tryCatch(suppressWarnings(stats::prop.trend.test(succ, tot,
                      score = as.numeric(names(tot))))$p.value, error = function(e) NA_real_)
      return(list(test = "cochran_armitage", r2 = NA_real_, p = if (is.finite(p)) p else NA_real_))
    }
    n <- length(x)
    r <- stats::cor(as.integer(x), score)
    p <- stats::pchisq((n - 1) * r^2, df = 1, lower.tail = FALSE)
    return(list(test = "linear_by_linear", r2 = NA_real_, p = if (is.finite(p)) p else NA_real_))
  }

  # Numèriques
  fit <- stats::lm(x ~ score)
  param <- switch(method,
    parametric    = TRUE,
    nonparametric = FALSE,
    auto          = type == "continuous" &&
                    all(tapply(x, score, .is_normal))
  )
  p <- tryCatch({
    if (param) {
      stats::coef(summary(fit))["score", "Pr(>|t|)"]
    } else {
      suppressWarnings(stats::cor.test(x, score, method = "spearman", exact = FALSE))$p.value
    }
  }, error = function(e) NA_real_)
  # R² d'acord amb la prova: R² del model lineal o rho² de Spearman
  r2 <- tryCatch(if (param) summary(fit)$r.squared
                 else suppressWarnings(stats::cor(x, score, method = "spearman"))^2,
                 error = function(e) NA_real_)
  list(test = if (param) "lin_reg" else "spearman",
       r2 = if (is.finite(r2)) r2 else NA_real_,
       p  = if (is.finite(p)) p else NA_real_)
}

#' Munta el flextable de la taula de tendència: estadístics + R² + p
#' @noRd
.trend_flextable <- function(rows, kinds, types, col_titles, n_grp, theme, compact,
                             p_info, language) {
  per_grp <- if (compact) 1L else 3L
  cells <- lapply(rows, function(r) {
    if (!compact) return(r$cells)
    m <- matrix(r$cells, nrow = 3)
    apply(m, 2, function(z) paste(z[nzchar(z)], collapse = "\n"))
  })
  p_txt <- r2_txt <- rep("", length(rows))
  p_txt[p_info$i]  <- .fmt_p(p_info$p, p_info$digits)
  r2_txt[p_info$i] <- ifelse(!p_info$is_num, "\u2013",
                             ifelse(is.na(p_info$r2), "-", formatC(p_info$r2, format = "f", digits = 2)))
  keys <- c("label", paste0("g", rep(seq_len(n_grp), each = per_grp), "_", seq_len(per_grp)), "r2", "p")
  df <- as.data.frame(do.call(rbind, Map(function(r, cl, r2, p) c(r$label, cl, r2, p),
                                         rows, cells, r2_txt, p_txt)),
                      stringsAsFactors = FALSE)
  names(df) <- keys

  ft <- flextable::flextable(df, col_keys = keys)
  hdr <- stats::setNames(as.list(c("", rep(col_titles, each = per_grp),
                                   .tr("r2", language), .tr("p_trend", language))), keys)
  ft <- flextable::set_header_labels(ft, values = hdr)
  ft <- .style_desc(ft, theme, kinds = kinds, n_grp = n_grp, per_grp = per_grp,
                    cat_block = if (compact) integer() else .cat_block_rows(kinds, types),
                    p_col = 2L)

  for (k in seq_along(p_info$i)) {
    if (is.na(p_info$letter[k])) next
    ft <- flextable::compose(ft, i = p_info$i[k], j = "p", part = "body",
                             value = flextable::as_paragraph(
                               flextable::as_chunk(p_txt[p_info$i[k]]),
                               flextable::as_sup(p_info$letter[k])))
  }
  ft <- flextable::bg(ft, i = p_info$i, j = "p", bg = .p_bg(p_info$p), part = "body")
  ft <- flextable::align(ft, j = c("r2", "p"), align = "center", part = "all")
  ft <- flextable::valign(ft, j = c("r2", "p"), valign = "center", part = "body")
  flextable::autofit(ft)
}
