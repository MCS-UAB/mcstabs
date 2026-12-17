#' Taula 4: correlacions entre variables numèriques
#'
#' Mesura si dues variables numèriques es mouen juntes (p. ex. si a més edat
#' hi ha més fàrmacs). El coeficient **r** va de -1 a 1: 0 vol dir que no hi
#' ha relació lineal, i com més a prop d'1 (o de -1) més forta és. Si és
#' positiu, quan una puja l'altra també; si és negatiu, quan una puja l'altra
#' baixa.
#'
#' **Dues formes de taula**
#'
#' * **Matriu** (per defecte, `with = NULL`): totes les variables contra
#'   totes. Les variables surten numerades a les files (`1. Edat`, `2. Pes`...)
#'   i les columnes porten el mateix número. Només s'omple la meitat de sota
#'   (l'altra meitat repetiria el mateix). A cada casella hi ha la **r** i, a
#'   sota, el **p-valor** entre parèntesis. La columna **n** diu quantes dades
#'   vàlides té cada variable.
#' * **Llista** (`with = "Edad"`): una fila per a cada variable, correlacionada
#'   amb la variable `with`. Columnes: **n** (persones amb les dues dades),
#'   **r**, **IC 95%** i **p**.
#'
#' **Quina correlació es fa a cada parella**
#'
#' | Les dues variables... | Prova |
#' |-----------------------|-------|
#' | són `continuous` i normals | correlació de Pearson |
#' | alguna no és normal, o és `discrete`, `skewed` o un factor ordenat | correlació de Spearman |
#'
#' * **Normalitat**: de cada variable per separat (dins de cada grup si hi ha
#'   `group`), amb Shapiro-Wilk, com a [tab_indep()].
#' * **Pearson**: `stats::cor.test()`. L'IC 95% surt de la transformació z de
#'   Fisher.
#' * **Spearman**: correlació de rangs, p-valor amb l'aproximació t
#'   (`stats::cor.test(method = "spearman", exact = FALSE)`). Com a R, no té
#'   IC 95% (surt "-").
#' * **Valors mancants**: cada parella fa servir totes les persones que tenen
#'   les dues dades (no s'exclou una persona sencera perquè li falti una
#'   altra variable).
#' * **Variables que no hi entren**: les de text, les lògiques i els factors
#'   sense ordre (p. ex. Sí/No) s'exclouen amb un avís. Les numèriques amb
#'   només 2 valors (p. ex. 0/1) sí que hi entren, amb Spearman. Els factors ordenats
#'   (`factor(..., ordered = TRUE)`) hi entren amb les puntuacions 1, 2, 3...
#'   i sempre amb Spearman.
#'
#' **p-valors**: amb `p_digits` decimals (3 per defecte) i "<0.001" quan són
#' més petits. El fons de la cel·la es fa més vermell com més petit és el
#' p-valor (blanc si p \eqn{\ge} 0.05), com a [tab_indep()]. Cada r porta una
#' lletra (a, b) que indica la prova, i a sota de la taula hi ha una sola línia
#' amb la llegenda.
#'
#' @inheritParams tab_indep
#' @param vars Variables numèriques (o factors ordenats), com a [tab_desc()]:
#'   `c("Edad" = "Edat (anys)", "Peso")`. Si és `NULL`, totes les columnes
#'   que hi poden entrar (menys `with` i `group`).
#' @param with Nom (text) d'una variable. Si s'indica, la taula és una llista:
#'   cada variable de `vars` amb aquesta. Per defecte `NULL` (matriu). Per
#'   posar-li etiqueta, amb nom: `with = c("Edad" = "Edat (anys)")`.
#' @param group Nom (text) d'una variable de grup (opcional). Les correlacions
#'   es calculen dins de cada grup: a la llista, un bloc de columnes per grup;
#'   a la matriu, una matriu per grup, l'una sota l'altra.
#' @param type Vector amb nom per canviar el tipus d'una variable numèrica:
#'   `"continuous"`, `"discrete"` o `"skewed"`. Les `discrete` i `skewed`
#'   sempre van amb Spearman.
#' @param test Per forçar la prova. Un sol valor per a tota la taula
#'   (`test = "spearman"` o `test = "pearson"`), o un vector amb nom per
#'   variable: `c(Dias = "spearman")`. Valors: `"auto"`, `"pearson"` (o
#'   `"parametric"`) i `"spearman"` (o `"nonparametric"`). Una parella va amb
#'   Pearson només si les dues variables hi van.
#' @param digits Decimals de la r i de l'IC 95%. Per defecte 2.
#'
#' @return Un objecte `flextable`, llest per veure'l a RStudio, fer Knit a
#'   Word o exportar-lo amb [export_word()]. L'atribut `"tests"` és un
#'   `data.frame` amb una fila per parella: n, r, IC 95%, p-valor exacte i
#'   prova.
#'
#' @seealso [tab_trend()], [tab_indep()], [export_word()], [mcs_manual()]
#'
#' @examples
#' if (requireNamespace("survival", quietly = TRUE)) {
#'   d <- survival::lung
#'   d$sex <- factor(d$sex, levels = 1:2, labels = c("Home", "Dona"))
#'   v <- c("age" = "Edat (anys)", "wt.loss" = "Pèrdua de pes (lliures)",
#'          "meal.cal" = "Calories", "pat.karno" = "Karnofsky (pacient)")
#'
#'   # Matriu: totes contra totes
#'   tab_cor(d, vars = v)
#'
#'   # Llista: totes contra l'edat, per sexe
#'   tab_cor(d, vars = v, with = "age", group = "sex")
#' }
#' @export
tab_cor <- function(data,
                    vars = NULL,
                    with = NULL,
                    group = NULL,
                    type = NULL,
                    test = NULL,
                    digits = 2,
                    p_digits = 3,
                    language = NULL,
                    theme = NULL) {

  # 1. Comprovacions d'entrada -------------------------------------------------
  if (!is.data.frame(data)) {
    cli::cli_abort("{.arg data} ha de ser un {.cls data.frame}.")
  }
  if (!is.null(group) &&
      (!is.character(group) || length(group) != 1L || !group %in% names(data))) {
    cli::cli_abort("{.arg group} ha de ser el nom d'una columna de {.arg data}.")
  }
  with_lab <- NULL
  if (!is.null(with)) {
    if (!is.character(with) || length(with) != 1L) {
      cli::cli_abort("{.arg with} ha de ser el nom d'una sola columna, p. ex. {.code with = \"Edad\"}.")
    }
    with_in <- with
    wi <- .resolve_vars(data, with)
    with <- wi$var; with_lab <- wi$label
    if (identical(with, group)) {
      cli::cli_abort("{.arg with} i {.arg group} no poden ser la mateixa variable.")
    }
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

  # 2. Variables, etiquetes i tipus ---------------------------------------------
  vinfo <- .resolve_vars(data, vars, c(group, with))
  if (!is.null(group) && group %in% vinfo$var) {
    cli::cli_abort("La variable {.var {group}} no pot ser tamb\u00e9 a {.arg vars}.")
  }
  if (!is.null(with)) {
    # Si `with` també és a `vars` amb etiqueta (i no se n'hi ha posat cap), s'aprofita
    if (is.null(names(with_in)) && with %in% vinfo$var) with_lab <- vinfo$label[vinfo$var == with]
    vinfo <- vinfo[vinfo$var != with, , drop = FALSE]
  }
  ok_col <- function(x) is.numeric(x) || is.ordered(x)
  if (!is.null(with) && !ok_col(data[[with]])) {
    cli::cli_abort("{.arg with} ({.var {with}}) ha de ser num\u00e8rica o un factor ordenat.")
  }
  keep <- vapply(vinfo$var, function(v) ok_col(data[[v]]), logical(1))
  if (any(!keep)) {
    cli::cli_warn(c(
      "S'exclo{?u/uen} {.val {vec_i(vinfo$var[!keep])}}: nom\u00e9s hi entren variables num\u00e8riques o factors ordenats.",
      "i" = "Per a variables S\u00ed/No o de text, fes servir {.fn tab_indep} o {.fn tab_trend}."
    ))
    vinfo <- vinfo[keep, , drop = FALSE]
  }
  n_min <- if (is.null(with)) 2L else 1L
  if (nrow(vinfo) < n_min) {
    cli::cli_abort("Calen com a m\u00ednim {n_min} variable{?s} num\u00e8ric{?a/ues} a {.arg vars}.")
  }
  all_v  <- c(with, vinfo$var)
  labels <- stats::setNames(c(with_lab, vinfo$label), all_v)
  types  <- .cor_types(data, all_v, type)
  method <- .check_cor_test(test, all_v)

  # 3. Dades de treball i grups -------------------------------------------------
  dat <- as.data.frame(data)[, c(all_v, group), drop = FALSE]
  for (v in all_v) dat[[v]] <- as.numeric(if (is.ordered(dat[[v]])) as.integer(dat[[v]]) else dat[[v]])
  if (!is.null(group)) {
    n_na <- sum(is.na(dat[[group]]))
    if (n_na > 0) {
      cli::cli_warn("S'exclouen {n_na} observaci{?\u00f3/ons} amb {.var {group}} mancant.")
      dat <- dat[!is.na(dat[[group]]), , drop = FALSE]
    }
    gf <- droplevels(as.factor(dat[[group]]))
    sets <- stats::setNames(lapply(levels(gf), function(l) which(gf == l)), levels(gf))
    set_titles <- paste0(names(sets), " (N = ", lengths(sets), ")")
  } else {
    sets <- list(seq_len(nrow(dat)))
    set_titles <- ""
  }
  if (!nrow(dat)) {
    cli::cli_abort(if (is.null(group)) "{.arg data} no t\u00e9 cap fila: no hi ha res a correlacionar."
                   else "No queda cap observaci\u00f3: {.var {group}} \u00e9s mancant a totes les files.")
  }

  # 4. Correlacions de cada parella, dins de cada grup --------------------------
  pairs <- if (is.null(with)) {
    k <- length(all_v)
    idx <- which(lower.tri(diag(k)), arr.ind = TRUE)
    idx <- idx[order(idx[, "row"], idx[, "col"]), , drop = FALSE]
    data.frame(var1 = all_v[idx[, "row"]], var2 = all_v[idx[, "col"]], stringsAsFactors = FALSE)
  } else {
    data.frame(var1 = vinfo$var, var2 = with, stringsAsFactors = FALSE)
  }
  res <- do.call(rbind, lapply(seq_along(sets), function(s) {
    d <- dat[sets[[s]], all_v, drop = FALSE]
    pearson_ok <- vapply(all_v, function(v) switch(method[[v]],
      parametric    = TRUE,
      nonparametric = FALSE,
      auto          = types[[v]] == "continuous" && .is_normal(stats::na.omit(d[[v]]))
    ), logical(1))
    out <- do.call(rbind, lapply(seq_len(nrow(pairs)), function(i) {
      a <- pairs$var1[i]; b <- pairs$var2[i]
      r <- .cor_pair(d[[a]], d[[b]], pearson = pearson_ok[[a]] && pearson_ok[[b]])
      data.frame(set = s, var1 = a, var2 = b, r, stringsAsFactors = FALSE)
    }))
    out
  }))
  n_valid <- lapply(seq_along(sets), function(s) {
    vapply(dat[sets[[s]], all_v, drop = FALSE], function(x) sum(!is.na(x)), integer(1))
  })

  used <- unique(stats::na.omit(res$test))
  used <- intersect(c("pearson", "spearman"), used)
  res$letter <- letters[match(res$test, used)]
  res$test_name <- vapply(res$test, function(k) if (is.na(k)) NA_character_ else .tr(k, language),
                          character(1))

  # 5. Taula final ----------------------------------------------------------------
  ft <- if (is.null(with)) {
    .cor_matrix_ft(res, all_v, labels, n_valid, set_titles, digits, p_digits, theme)
  } else {
    .cor_list_ft(res, vinfo, with_lab, set_titles, digits, p_digits, theme, language)
  }

  size  <- .mcs_themes[[theme]]$size
  doc_w <- .knit_width()
  max_w <- doc_w %||% .page_width("landscape")
  if (.natural_width(ft, size = size) > max_w) size <- size - 1
  if (!is.null(doc_w)) {
    ft <- .fit_page(ft, max_w = doc_w, size = size)
  } else {
    ft <- .fit_page(ft, max_w = Inf, size = size)
    if (.ft_width(ft) > .page_width("portrait")) {
      ft <- flextable::set_table_properties(ft, layout = "fixed", width = 1)
    }
  }
  leg <- data.frame(test = used, test_name = vapply(used, .tr, character(1), language = language),
                    stringsAsFactors = FALSE)
  ft <- .add_test_legend(ft, leg, used, theme)

  # Taula de resultats exactes
  out <- data.frame(
    group  = if (is.null(group)) NA_character_ else names(sets)[res$set],
    var1 = res$var1, label1 = unname(labels[res$var1]),
    var2 = res$var2, label2 = unname(labels[res$var2]),
    n = res$n, r = res$r, ci_low = res$ci_low, ci_high = res$ci_high, p = res$p,
    test_name = res$test_name, letter = res$letter, stringsAsFactors = FALSE)
  if (is.null(group)) out$group <- NULL
  attr(ft, "tests") <- out
  ft
}

#' Tipus de cada variable de tab_cor(): numèriques com a .detect_types();
#' factors ordenats = "ordinal"
#' @noRd
.cor_types <- function(data, vars, type = NULL, call = rlang::caller_env()) {
  ord <- vapply(vars, function(v) is.ordered(data[[v]]), logical(1))
  types <- stats::setNames(rep("ordinal", length(vars)), vars)
  if (any(!ord)) types[!ord] <- .detect_types(data, vars[!ord])
  # Una numèrica amb només 2 valors (p. ex. 0/1) hi entra com a discreta (Spearman)
  types[types == "categorical" & vapply(data[vars], is.numeric, logical(1))] <- "discrete"
  if (!is.null(type)) {
    if (is.null(names(type)) || any(!nzchar(names(type)))) {
      cli::cli_abort("{.arg type} ha de ser un vector amb noms, p. ex. {.code c(Dias = \"skewed\")}.",
                     call = call)
    }
    valid <- c("continuous", "discrete", "skewed")
    bad_t <- setdiff(type, valid)
    if (length(bad_t)) {
      cli::cli_abort("Tipus no v\u00e0lid: {.val {vec_i(bad_t)}}. Opcions: {.val {vec_o(valid)}}.", call = call)
    }
    bad_v <- setdiff(names(type), vars[!ord])
    if (length(bad_v)) {
      cli::cli_abort("{.arg type} inclou variables que no s\u00f3n num\u00e8riques de la taula: {.val {vec_i(bad_v)}}.",
                     call = call)
    }
    types[names(type)] <- type
  }
  types
}

#' Valida l'argument `test` de tab_cor(): retorna "auto", "parametric" o
#' "nonparametric" per a cada variable
#' @noRd
.check_cor_test <- function(test, vars, call = rlang::caller_env()) {
  method <- stats::setNames(rep("auto", length(vars)), vars)
  if (is.null(test)) return(method)
  alias <- c(auto = "auto", pearson = "parametric", parametric = "parametric",
             spearman = "nonparametric", nonparametric = "nonparametric")
  bad <- setdiff(test, names(alias))
  if (length(bad)) {
    cli::cli_abort(c("Prova no v\u00e0lida: {.val {vec_i(bad)}}.",
                     "i" = "Opcions: {.val {vec_o(c('auto', 'pearson', 'spearman'))}}."), call = call)
  }
  if (is.null(names(test))) {
    if (length(test) != 1L) {
      cli::cli_abort("{.arg test} ha de ser un sol valor (p. ex. {.code \"spearman\"}) o un vector amb noms.",
                     call = call)
    }
    method[] <- alias[[test]]
    return(method)
  }
  if (any(!nzchar(names(test)))) {
    cli::cli_abort("Tots els elements de {.arg test} han de tenir nom, p. ex. {.code c(Dias = \"spearman\")}.",
                   call = call)
  }
  bad_v <- setdiff(names(test), vars)
  if (length(bad_v)) {
    cli::cli_abort("{.arg test} inclou variables que no s\u00f3n a la taula: {.val {vec_i(bad_v)}}.", call = call)
  }
  method[names(test)] <- alias[test]
  method
}

#' Correlació d'una parella (casos complets de la parella)
#' @return data.frame d'una fila: n, r, ci_low, ci_high, p, test
#' @noRd
.cor_pair <- function(x, y, pearson) {
  ok <- !is.na(x) & !is.na(y)
  x <- x[ok]; y <- y[ok]; n <- length(x)
  out <- data.frame(n = n, r = NA_real_, ci_low = NA_real_, ci_high = NA_real_,
                    p = NA_real_, test = NA_character_, stringsAsFactors = FALSE)
  if (n < 3L || stats::sd(x) == 0 || stats::sd(y) == 0) return(out)
  if (pearson) {
    ct <- stats::cor.test(x, y)
    out$r <- unname(ct$estimate); out$p <- ct$p.value
    if (n >= 4L) { out$ci_low <- ct$conf.int[1]; out$ci_high <- ct$conf.int[2] }
    out$test <- "pearson"
  } else {
    ct <- suppressWarnings(stats::cor.test(x, y, method = "spearman", exact = FALSE))
    out$r <- unname(ct$estimate); out$p <- ct$p.value
    out$test <- "spearman"
  }
  out
}

#' Escriu r (o un límit de l'IC) amb `digits` decimals
#' @noRd
.fmt_r <- function(r, digits) ifelse(is.na(r), "-", formatC(r, format = "f", digits = digits))

#' Estil comú de les taules de correlació
#'
#' @param title_rows Files del cos que són títols de grup (matriu amb `group`).
#' @param blocks Primera columna de cada bloc (per a les línies verticals).
#' @noRd
.style_cor <- function(ft, theme, title_rows = integer(), blocks = integer()) {
  th <- .mcs_themes[[theme]]
  b_main <- officer::fp_border(color = th$col_main, width = 1.5)
  b_thin <- officer::fp_border(color = th$col_main, width = 0.75)
  b_grid <- officer::fp_border(color = th$col_grid, width = 0.5)
  n_col  <- length(ft$col_keys)
  n_body <- nrow(ft$body$dataset)

  ft <- ft |>
    flextable::font(fontname = th$font, part = "all") |>
    flextable::fontsize(size = th$size, part = "all") |>
    flextable::color(color = th$col_text, part = "body") |>
    flextable::border_remove() |>
    flextable::padding(padding.top = 2, padding.bottom = 2, part = "all") |>
    flextable::bg(bg = th$col_main, part = "header") |>
    flextable::color(color = th$col_header, part = "header") |>
    flextable::bold(part = "header") |>
    flextable::align(align = "center", part = "header") |>
    flextable::align(j = 1, align = "left", part = "all") |>
    flextable::align(j = -1, align = "center", part = "body") |>
    flextable::valign(valign = "center", part = "all")

  for (i in title_rows) ft <- flextable::merge_at(ft, i = i, j = seq_len(n_col), part = "body")
  if (length(title_rows)) {
    ft <- ft |>
      flextable::bold(i = title_rows, part = "body") |>
      flextable::color(i = title_rows, color = th$col_main, part = "body") |>
      flextable::bg(i = title_rows, bg = th$col_band, part = "body") |>
      flextable::align(i = title_rows, align = "left", part = "body")
    sep <- setdiff(title_rows, 1L) - 1L
    if (length(sep)) ft <- flextable::hline(ft, i = sep, border = b_thin, part = "body")
  }
  ft <- ft |>
    flextable::hline_top(border = b_main, part = "header") |>
    flextable::hline_bottom(border = b_main, part = "header") |>
    flextable::hline_bottom(border = b_main, part = "body")
  body_rows <- setdiff(seq_len(n_body), title_rows)
  for (j in blocks) {
    if (length(body_rows)) ft <- flextable::vline(ft, i = body_rows, j = j - 1L, border = b_grid, part = "body")
  }
  ft
}

#' Taula en forma de matriu (meitat de sota)
#' @noRd
.cor_matrix_ft <- function(res, vars, labels, n_valid, set_titles, digits, p_digits, theme) {
  k <- length(vars)
  n_set <- length(set_titles)
  keys <- c("label", "n", paste0("g", seq_len(k - 1L), "_1"))
  rows <- list(); cell_info <- list(); title_rows <- integer()
  for (s in seq_len(n_set)) {
    if (n_set > 1L) {
      rows[[length(rows) + 1L]] <- c(set_titles[s], "", rep("", k - 1L))
      title_rows <- c(title_rows, length(rows))
    }
    for (i in seq_len(k)) {
      cells <- rep("", k - 1L)
      if (i <= k - 1L) cells[i] <- "\u2014"
      rows[[length(rows) + 1L]] <- c(paste0(i, ". ", labels[[vars[i]]]),
                                     as.character(n_valid[[s]][[vars[i]]]), cells)
      for (j in seq_len(i - 1L)) {
        m <- which(res$set == s & res$var1 == vars[i] & res$var2 == vars[j])
        cell_info[[length(cell_info) + 1L]] <- list(i = length(rows), j = keys[2L + j], m = m)
      }
    }
  }
  df <- as.data.frame(do.call(rbind, rows), stringsAsFactors = FALSE)
  names(df) <- keys
  ft <- flextable::flextable(df, col_keys = keys)
  ft <- flextable::set_header_labels(ft, values = stats::setNames(
    as.list(c("", "n", as.character(seq_len(k - 1L)))), keys))
  ft <- .style_cor(ft, theme, title_rows = title_rows)

  for (ci in cell_info) {
    r <- res[ci$m, ]
    chunks <- list(flextable::as_chunk(.fmt_r(r$r, digits)))
    if (!is.na(r$letter)) chunks <- c(chunks, list(flextable::as_sup(r$letter)))
    if (!is.na(r$p)) chunks <- c(chunks, list(flextable::as_chunk(paste0("\n(", .fmt_p(r$p, p_digits), ")"))))
    ft <- flextable::compose(ft, i = ci$i, j = ci$j, part = "body",
                             value = do.call(flextable::as_paragraph, chunks))
    ft <- flextable::bg(ft, i = ci$i, j = ci$j, bg = .p_bg(r$p), part = "body")
  }
  flextable::autofit(ft)
}

#' Taula en forma de llista: cada variable amb `with`
#' @noRd
.cor_list_ft <- function(res, vinfo, with_lab, set_titles, digits, p_digits, theme, language) {
  n_set <- length(set_titles)
  keys <- c("label", paste0("g", rep(seq_len(n_set), each = 4L), "_", 1:4))
  df <- data.frame(label = vinfo$label, stringsAsFactors = FALSE)
  for (s in seq_len(n_set)) {
    r <- res[res$set == s, ][match(vinfo$var, res$var1[res$set == s]), ]
    df[[paste0("g", s, "_1")]] <- as.character(r$n)
    df[[paste0("g", s, "_2")]] <- .fmt_r(r$r, digits)
    df[[paste0("g", s, "_3")]] <- ifelse(is.na(r$ci_low), "-",
                                         paste0(.fmt_r(r$ci_low, digits), "; ", .fmt_r(r$ci_high, digits)))
    df[[paste0("g", s, "_4")]] <- .fmt_p(r$p, p_digits)
  }
  ft <- flextable::flextable(df, col_keys = keys)
  first <- paste(.tr("cor_with", language), with_lab)
  sub <- c(.tr("n", language), .tr("r", language), .tr("ci95", language), .tr("p", language))
  if (n_set > 1L) {
    ft <- flextable::set_header_labels(ft, values = stats::setNames(
      as.list(c("", rep(sub, n_set))), keys))
    ft <- flextable::add_header_row(ft, values = c(first, set_titles), colwidths = c(1L, rep(4L, n_set)))
    ft <- flextable::merge_at(ft, i = 1:2, j = 1, part = "header")
  } else {
    ft <- flextable::set_header_labels(ft, values = stats::setNames(as.list(c(first, sub)), keys))
  }
  ft <- .style_cor(ft, theme, blocks = 2L + 4L * (seq_len(n_set) - 1L)[-1])

  for (s in seq_len(n_set)) {
    r <- res[res$set == s, ][match(vinfo$var, res$var1[res$set == s]), ]
    jr <- paste0("g", s, "_2"); jp <- paste0("g", s, "_4")
    for (i in seq_len(nrow(r))) {
      if (is.na(r$letter[i])) next
      ft <- flextable::compose(ft, i = i, j = jr, part = "body",
                               value = flextable::as_paragraph(
                                 flextable::as_chunk(.fmt_r(r$r[i], digits)),
                                 flextable::as_sup(r$letter[i])))
    }
    ft <- flextable::bg(ft, j = jp, bg = .p_bg(r$p), part = "body")
  }
  flextable::autofit(ft)
}
