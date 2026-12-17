#' Taula 3: comparació de mesures aparellades (visites repetides)
#'
#' Compara les mateixes variables mesurades diverses vegades a les mateixes
#' persones (p. ex. visites V1, V2, V3). Té el mateix format que [tab_desc()]
#' i [tab_indep()] (blocs per tipus de variable) amb una columna per visita,
#' una columna amb el canvi (només amb 2 visites) i el p-valor.
#'
#' **Format de les dades**
#'
#' * *Format llarg* (una fila per persona i visita): `vars` és un vector com a
#'   [tab_desc()] i cal indicar `id` (columna de la persona) i `time` (columna
#'   de la visita). L'ordre de les visites és el dels nivells si `time` és un
#'   factor; si no, l'ordre ascendent dels valors.
#' * *Format ample* (una fila per persona): `vars` és una llista amb nom. Cada
#'   element són les columnes de les visites, en ordre, i el nom és l'etiqueta
#'   que surt a la taula, p. ex.
#'   `list("Pes (kg)" = c("pes_V1", "pes_V2"))`. `time` són els noms de les
#'   visites a la taula (per defecte "V1", "V2"...). Els noms de les columnes
#'   poden ser qualsevol: no es dedueix res del nom.
#'
#' **Persones que entren a cada variable**: només les que tenen dada a
#' **totes** les visites d'aquella variable (casos complets). Per això, en una
#' mateixa fila, tots els estadístics i la prova són de les mateixes persones.
#' La columna "n" diu quantes són.
#'
#' **Prova que es fa a cada variable**
#'
#' | Tipus | 2 visites | 3 visites o més |
#' |-------|-----------|-----------------|
#' | `continuous`, diferències (2 visites) o residus (3+) normals | t de Student aparellada | ANOVA de mesures repetides |
#' | `continuous`, no normals | Wilcoxon (rangs amb signe) | Friedman |
#' | `discrete` i `skewed` (sempre) | Wilcoxon (rangs amb signe) | Friedman |
#' | `categorical`, 2 categories | McNemar | Q de Cochran |
#' | `categorical`, 3 categories o més | McNemar-Bowker | (cap prova) |
#'
#' * **Normalitat**: amb 2 visites, de la diferència de cada persona
#'   (V2 - V1); amb 3 visites o més, dels residus (cada valor menys la
#'   mitjana de la persona i la de la visita, més la mitjana global).
#'   Shapiro-Wilk.
#' * **ANOVA de mesures repetides**: es fa la prova d'esfericitat de Mauchly.
#'   Si p < 0.05, el p-valor porta la correcció de Greenhouse-Geisser.
#' * **McNemar**: `stats::mcnemar.test()`, com fa R per defecte.
#' * **McNemar-Bowker** (prova de simetria): es calcula amb les parelles de
#'   categories on hi ha algun canvi.
#'
#' **Grups** (`group`): la taula es repeteix per a cada grup, amb la prova
#' dins de cada grup, i s'hi afegeix una última columna que compara els
#' grups:
#' * Amb 2 visites, **canvi entre grups**: es compara el canvi (V2 - V1)
#'   entre els grups amb la mateixa lògica que [tab_indep()] (t de
#'   Welch o U de Mann-Whitney amb 2 grups; ANOVA de Welch o Kruskal-Wallis
#'   amb 3 o més). Amb 3 grups o més i p < 0.05, a sota surt la taula de
#'   post-hoc del canvi, com a [tab_indep()] (es desactiva amb
#'   `posthoc = FALSE`).
#' * Amb 3 visites o més, **evolució entre grups**: model mixt lineal
#'   (`nlme::lme(y ~ visita * grup, random = ~ 1 | persona)`) i p-valor de la
#'   interacció visita × grup. Si els residus no són normals (Shapiro-Wilk),
#'   o la variable és `discrete` o `skewed`, el model es fa sobre els rangs
#'   dels valors.
#'
#' A les variables categòriques aquesta columna queda buida.
#'
#' @inheritParams tab_indep
#' @param data `data.frame` amb les dades, en format llarg o ample.
#' @param vars Format llarg: vector de variables com a [tab_desc()], p. ex.
#'   `c("pes" = "Pes (kg)", "tas")`; si és `NULL`, totes les columnes menys
#'   `id`, `time` i `group`. Format ample: llista amb nom, p. ex.
#'   `list("Pes (kg)" = c("pes_V1", "pes_V2"))`.
#' @param id Format llarg: nom de la columna que identifica cada persona.
#'   Format ample: opcional (no es fa servir per calcular).
#' @param time Format llarg: nom de la columna de la visita. Format ample:
#'   noms de les visites per a la taula (per defecte "V1", "V2"...).
#' @param group Opcional. Nom de la columna de grup (p. ex. tractament). Ha de
#'   tenir el mateix valor a totes les visites de cada persona.
#' @param type Vector amb nom per canviar el tipus d'una variable, com a
#'   [tab_desc()]. Format ample: el nom és l'etiqueta de la llista.
#' @param test Vector amb nom per forçar la prova paramètrica o no
#'   paramètrica d'una variable numèrica, com a [tab_indep()].
#'
#' @param layout Només amb `group`. `"wide"`: els grups un al costat de
#'   l'altre (columnes); `"compact"`: els grups un sota l'altre (una fila per
#'   grup), molt més estret; `"auto"` (per defecte): `"wide"` si cap a la
#'   pàgina i, si no, `"compact"`.
#' @return Un objecte `flextable`. L'atribut `"tests"` és un `data.frame` amb
#'   la prova i el p-valor exacte de cada variable (i de cada grup).
#'
#' @seealso [tab_desc()], [tab_indep()], [export_word()], [mcs_manual()]
#'
#' @examples
#' set.seed(1)
#' llarg <- data.frame(
#'   pacient = rep(1:40, each = 2),
#'   visita  = rep(c("V1", "V2"), 40),
#'   pes     = round(rnorm(80, 75, 10), 1),
#'   fuma    = sample(c("No", "Sí"), 80, TRUE)
#' )
#' tab_paired(llarg, vars = c("pes" = "Pes (kg)", "fuma" = "Fumador"),
#'            id = "pacient", time = "visita")
#'
#' ample <- data.frame(pes_ini = rnorm(30, 75, 10), pes_fi = rnorm(30, 73, 10))
#' tab_paired(ample, vars = list("Pes (kg)" = c("pes_ini", "pes_fi")),
#'            time = c("Inici", "Final"))
#' @export
tab_paired <- function(data,
                       vars = NULL,
                       id = NULL,
                       time = NULL,
                       group = NULL,
                       type = NULL,
                       test = NULL,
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
  if (!is.numeric(digits) || length(digits) != 1L || digits < 0) {
    cli::cli_abort("{.arg digits} ha de ser un nombre enter no negatiu.")
  }
  if (!is.numeric(p_digits) || length(p_digits) != 1L || p_digits < 1) {
    cli::cli_abort("{.arg p_digits} ha de ser un nombre enter positiu.")
  }
  if (!is.null(group) && (!is.character(group) || length(group) != 1L || !group %in% names(data))) {
    cli::cli_abort("{.arg group} ha de ser el nom d'una columna de {.arg data}.")
  }
  if (!is.logical(posthoc) || length(posthoc) != 1L || is.na(posthoc)) {
    cli::cli_abort("{.arg posthoc} ha de ser {.code TRUE} o {.code FALSE}.")
  }
  layout <- .match_opt(layout, "layout")
  digits    <- as.integer(digits)
  p_digits  <- as.integer(p_digits)
  language  <- .check_language(language)
  theme     <- .check_theme(theme)

  # 2. Dades en format "una matriu per variable" ------------------------------
  pd <- if (is.list(vars) && !is.data.frame(vars)) {
    .paired_from_wide(data, vars, time, group)
  } else {
    .paired_from_long(data, vars, id, time, group)
  }
  vinfo  <- pd$vinfo
  times  <- pd$times
  n_time <- length(times)
  types  <- .detect_types(pd$stack, vinfo$var, type)
  method <- .check_test(test, types)

  # 3. Grups de columnes -------------------------------------------------------
  g <- pd$group
  if (is.null(g)) {
    grp_rows <- list(seq_along(pd$ids))
    grp_titles <- NULL
  } else {
    lv <- levels(g)
    grp_rows <- stats::setNames(lapply(lv, function(l) which(g == l)), lv)
    grp_titles <- paste0(lv, " (N = ", lengths(grp_rows), ")")
  }
  n_grp   <- length(grp_rows)
  between <- !is.null(g)

  # 4. Files, estadístics, proves i taula -------------------------------------
  # Signe menys tipogràfic; en PDF via LaTeX (pdflatex no el coneix), un guionet
  latex <- requireNamespace("knitr", quietly = TRUE) && isTRUE(knitr::is_latex_output())
  minus <- if (latex) "-" else "\u2212"
  chg_lab <- paste0(.tr("change", language), "\n(", times[2], " ", minus, " ", times[1], ")")
  build <- function(compact) {
    res <- .paired_rows(pd$mats, vinfo, types, method, grp_rows, g, n_time,
                        digits, language, compact = compact)
    tests <- res$tests
    used  <- unique(stats::na.omit(tests$test[order(tests$order)]))
    tests$letter <- letters[match(tests$test, used)]
    tests$test_name <- vapply(tests$test, function(k) if (is.na(k)) NA_character_ else .tr(k, language),
                              character(1))
    ft <- .paired_flextable(res, tests, times, chg_lab, grp_titles, group, between,
                            compact, theme, p_digits, language)
    list(ft = ft, tests = tests, used = used)
  }

  # 5. Taula final -------------------------------------------------------------
  out   <- build(compact = FALSE)
  size  <- .mcs_themes[[theme]]$size
  doc_w <- .knit_width()
  max_w <- doc_w %||% .page_width("landscape")
  compact <- n_grp > 1 && switch(layout,
    wide    = FALSE,
    compact = TRUE,
    auto    = .natural_width(out$ft, size = size - 1) > 1.15 * max_w
  )
  if (compact) out <- build(compact = TRUE)
  ft <- out$ft; tests <- out$tests; used <- out$used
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
  ft <- .add_test_legend(ft, tests, used, theme)
  attr(ft, "tests") <- tests[order(tests$order),
                             c("var", "label", "type", "group", "test_name", "letter", "p")]
  rownames(attr(ft, "tests")) <- NULL

  # 6. Post-hoc del canvi entre grups (2 visites, 3 grups o més) -------------
  if (posthoc && between && n_time == 2L && nlevels(g) >= 3L) {
    bt  <- tests[tests$group %in% "between", , drop = FALSE]
    sig <- .posthoc_sig(bt[order(bt$order), , drop = FALSE])
    xs  <- lapply(sig$var, function(v) pd$mats[[v]][[2]] - pd$mats[[v]][[1]])
    ph  <- .posthoc_table(sig, xs, g, p_digits, theme, language, doc_w, size)
    if (!is.null(ph)) {
      attr(ft, "posthoc") <- ph
      class(ft) <- c("mcs_table", class(ft))
    }
  }
  ft
}

# Lectura de les dades ---------------------------------------------------------

#' Format llarg -> una matriu (persones x visites) per variable
#' @noRd
.paired_from_long <- function(data, vars, id, time, group, call = rlang::caller_env()) {
  for (a in c("id", "time")) {
    v <- get(a)
    if (is.null(v)) {
      cli::cli_abort(c("Amb dades en format llarg cal indicar {.arg {a}}.",
                       "i" = "Si les dades s\u00f3n en format ample (una fila per persona), {.arg vars} ha de ser una llista, p. ex. {.code list(\"Pes\" = c(\"pes_V1\", \"pes_V2\"))}."),
                     call = call)
    }
    if (!is.character(v) || length(v) != 1L || !v %in% names(data)) {
      cli::cli_abort("{.arg {a}} ha de ser el nom d'una columna de {.arg data}.", call = call)
    }
  }
  vinfo <- .resolve_vars(data, vars, c(id, time, group), call = call)
  if (any(c(id, time, group) %in% vinfo$var)) {
    cli::cli_abort("{.arg vars} no pot incloure les columnes de {.arg id}, {.arg time} o {.arg group}.",
                   call = call)
  }
  d <- as.data.frame(data)
  drop <- is.na(d[[id]]) | is.na(d[[time]])
  if (any(drop)) {
    cli::cli_warn("S'exclouen {sum(drop)} fil{?a/es} amb {.var {id}} o {.var {time}} mancant.")
    d <- d[!drop, , drop = FALSE]
  }
  tm <- d[[time]]
  tlev <- if (is.factor(tm)) levels(droplevels(tm)) else as.character(sort(unique(tm)))
  if (length(tlev) < 2L) {
    cli::cli_abort("{.var {time}} ha de tenir com a m\u00ednim 2 visites (en t\u00e9 {length(tlev)}).", call = call)
  }
  key <- paste(d[[id]], d[[time]], sep = "\r")
  if (anyDuplicated(key)) {
    dup <- d[[id]][duplicated(key)][1]
    cli::cli_abort(c("Hi ha persones amb la mateixa visita repetida (p. ex. {.var {id}} = {.val {vec_i(dup)}}).",
                     "i" = "Cada combinaci\u00f3 de {.var {id}} i {.var {time}} ha de sortir un sol cop."),
                   call = call)
  }
  ids <- unique(d[[id]])
  ri  <- match(d[[id]], ids)
  ci  <- match(as.character(tm), tlev)

  mats <- lapply(vinfo$var, function(v) {
    x <- d[[v]]
    out <- rep(x[NA_integer_], length(ids) * length(tlev))
    if (is.factor(x)) out <- factor(rep(NA, length(out)), levels = levels(x))
    out[(ci - 1L) * length(ids) + ri] <- x
    lapply(seq_along(tlev), function(k) out[(k - 1L) * length(ids) + seq_along(ids)])
  })
  names(mats) <- vinfo$var

  grp <- NULL
  if (!is.null(group)) {
    gv <- d[[group]]
    n_g <- tapply(as.character(gv), ri, function(z) length(unique(stats::na.omit(z))))
    if (any(n_g > 1)) {
      cli::cli_abort("{.var {group}} ha de tenir el mateix valor a totes les visites de cada persona.",
                     call = call)
    }
    first <- tapply(seq_along(ri), ri, function(k) {
      k <- k[!is.na(gv[k])]
      if (length(k)) k[1] else NA_integer_
    })
    grp <- gv[first[as.character(seq_along(ids))]]
  }
  .paired_finish(mats, vinfo, tlev, ids, grp, group, call)
}

#' Format ample -> una matriu (persones x visites) per variable
#' @noRd
.paired_from_wide <- function(data, vars, time, group, call = rlang::caller_env()) {
  if (is.null(names(vars)) || any(!nzchar(names(vars)))) {
    cli::cli_abort(c("Amb dades en format ample, {.arg vars} ha de ser una llista amb noms.",
                     "i" = "Exemple: {.code list(\"Pes (kg)\" = c(\"pes_V1\", \"pes_V2\"))}."),
                   call = call)
  }
  if (anyDuplicated(names(vars))) {
    cli::cli_abort("Hi ha noms repetits a {.arg vars}.", call = call)
  }
  k <- unique(lengths(vars))
  if (length(k) != 1L) {
    cli::cli_abort("Totes les variables de {.arg vars} han de tenir el mateix nombre de visites.",
                   call = call)
  }
  if (k < 2L) cli::cli_abort("Cada variable ha de tenir com a m\u00ednim 2 visites (2 columnes).", call = call)
  cols <- unlist(vars, use.names = FALSE)
  miss <- setdiff(cols, names(data))
  if (length(miss)) {
    cli::cli_abort("Aquestes columnes no s\u00f3n a {.arg data}: {.val {vec_i(miss)}}.", call = call)
  }
  times <- time %||% paste0("V", seq_len(k))
  if (length(times) != k) {
    cli::cli_abort("{.arg time} ha de tenir {k} noms (un per visita).", call = call)
  }
  d <- as.data.frame(data)
  mats <- lapply(vars, function(cc) {
    xs <- lapply(cc, function(c) d[[c]])
    cls <- vapply(xs, function(x) is.numeric(x), logical(1))
    if (length(unique(cls)) > 1L) {
      cli::cli_abort("Les columnes {.val {vec_i(cc)}} han de ser totes num\u00e8riques o totes categ\u00f2riques.",
                     call = call)
    }
    if (!cls[1]) {
      lev <- unique(unlist(lapply(xs, function(x) if (is.factor(x)) levels(x) else sort(unique(stats::na.omit(as.character(x)))))))
      xs <- lapply(xs, function(x) factor(as.character(x), levels = lev))
    }
    xs
  })
  vinfo <- data.frame(var = names(vars), label = names(vars), stringsAsFactors = FALSE)
  .paired_finish(mats, vinfo, times, seq_len(nrow(d)),
                 if (!is.null(group)) d[[group]], group, call)
}

#' Comú als dos formats: grup, dades apilades per detectar el tipus
#' @noRd
.paired_finish <- function(mats, vinfo, times, ids, grp, group, call) {
  if (!length(ids)) {
    cli::cli_abort("{.arg data} no t\u00e9 cap fila: no hi ha res a comparar.", call = call)
  }
  if (!is.null(grp)) {
    ok <- !is.na(grp)
    if (any(!ok)) {
      cli::cli_warn("S'exclouen {sum(!ok)} persona{?/es} amb {.var {group}} mancant.")
      mats <- lapply(mats, function(m) lapply(m, function(x) x[ok]))
      ids <- ids[ok]; grp <- grp[ok]
    }
    grp <- droplevels(as.factor(grp))
    if (nlevels(grp) < 2L) {
      cli::cli_abort("{.var {group}} ha de tenir com a m\u00ednim 2 grups.", call = call)
    }
  }
  # Variables de text o lògiques: factor amb les mateixes categories a totes
  # les visites
  mats <- lapply(mats, function(m) {
    if (is.numeric(m[[1]]) || is.factor(m[[1]])) return(m)
    lev <- sort(unique(stats::na.omit(unlist(lapply(m, as.character)))))
    lapply(m, function(x) factor(as.character(x), levels = lev))
  })
  # Dades apilades (totes les visites) per detectar el tipus de cada variable
  stack <- as.data.frame(lapply(mats, function(m) {
    if (is.factor(m[[1]])) factor(unlist(lapply(m, as.character)), levels = levels(m[[1]]))
    else unlist(m)
  }), check.names = FALSE, stringsAsFactors = FALSE)
  names(stack) <- vinfo$var
  list(mats = mats, vinfo = vinfo, times = as.character(times), ids = ids,
       group = grp, stack = stack)
}

# Estadístics i proves ---------------------------------------------------------

#' Files de la taula i proves
#'
#' Retorna `rows` (cada fila: `kind`, `cells` amb nom = columna), `tests`
#' (una fila per prova, amb la fila i la columna on va el p-valor) i `spans`
#' (files de cada variable, per al format compacte).
#' @noRd
.paired_rows <- function(mats, vinfo, types, method, grp_rows, g, n_time,
                         digits, language, compact = FALSE) {
  n_grp   <- length(grp_rows)
  between <- !is.null(g)
  chg_col <- n_time == 2L
  keys    <- .paired_keys(n_grp, n_time, between, compact)
  t_idx   <- seq_len(n_time)

  fmt <- function(x) ifelse(is.na(x), "-", formatC(x, format = "f", digits = digits))
  st_mean_sd <- function(x) {
    if (!length(x)) return("-")
    paste0(fmt(mean(x)), " \u00b1 ", fmt(if (length(x) > 1) stats::sd(x) else NA))
  }
  st_med_iqr <- function(x) {
    if (!length(x)) return("-")
    q <- stats::quantile(x, c(0.5, 0.25, 0.75), names = FALSE)
    paste0(fmt(q[1]), " [", fmt(q[2]), "; ", fmt(q[3]), "]")
  }

  rows <- list(); tests <- list(); spans <- list()
  add_row <- function(kind, cells = list()) {
    r <- stats::setNames(as.list(rep("", length(keys))), keys)
    r[names(cells)] <- cells
    rows[[length(rows) + 1L]] <<- list(kind = kind, cells = unlist(r))
    length(rows)
  }
  add_test <- function(v, grp, r, row, key) {
    tests[[length(tests) + 1L]] <<- data.frame(
      var = v, label = vinfo$label[vinfo$var == v], type = types[[v]], group = grp,
      test = r$test, p = r$p, row = row, key = key, order = length(tests) + 1L,
      stringsAsFactors = FALSE)
  }
  # Noms de les columnes d'un grup: en format ample, cada grup té les seves
  gk <- function(k) {
    s <- if (compact) 1L else k
    list(n = paste0("n_", s), t = paste0("g", s, "_t", t_idx), chg = paste0("g", s, "_chg"),
         p = paste0("p_", s))
  }
  grp_name <- function(k) if (n_grp > 1) names(grp_rows)[k] else NA_character_

  blocks <- list(
    list(type = "continuous",  title = "blk_cont", central = "mean_sd",    f = st_mean_sd),
    list(type = "discrete",    title = "blk_disc", central = "median_iqr", f = st_med_iqr),
    list(type = "skewed",      title = "blk_skew", central = "median_iqr", f = st_med_iqr),
    list(type = "categorical", title = "blk_cat",  central = "n_pct",      f = NULL)
  )

  for (b in blocks) {
    vb <- vinfo$var[types[vinfo$var] == b$type]
    if (!length(vb)) next
    add_row("title", list(label = .tr(b$title, language)))
    sub <- list(label = .tr("variable", language))
    for (k in if (compact) 1L else seq_len(n_grp)) {
      kk <- gk(k)
      sub[[kk$n]] <- .tr("n", language)
      sub[kk$t] <- .tr(b$central, language)
      if (chg_col && b$type != "categorical") sub[[kk$chg]] <- .tr(b$central, language)
    }
    add_row("subhdr", sub)

    for (v in vb) {
      m  <- mats[[v]]
      cc <- Reduce(`&`, lapply(m, function(x) !is.na(x)))     # casos complets
      ixs <- lapply(grp_rows, function(ix) ix[cc[ix]])
      first <- length(rows) + 1L

      if (b$type != "categorical") {
        res <- lapply(seq_len(n_grp), function(k) {
          xs <- lapply(m, function(x) x[ixs[[k]]])
          list(n = as.character(length(ixs[[k]])),
               st = vapply(xs, b$f, character(1)),
               chg = if (chg_col) b$f(xs[[2]] - xs[[1]]) else "",
               test = .paired_test(xs, b$type, method[[v]]))
        })
        cells <- list(label = vinfo$label[vinfo$var == v])
        for (k in seq_len(n_grp)) {
          kk <- gk(k)
          cells[[kk$n]] <- res[[k]]$n
          cells[kk$t]   <- res[[k]]$st
          if (chg_col) cells[[kk$chg]] <- res[[k]]$chg
          if (compact) cells$grp <- names(grp_rows)[k]
          if (compact || k == n_grp) {
            row <- add_row("var", cells)
            for (kt in if (compact) k else seq_len(n_grp)) {
              add_test(v, grp_name(kt), res[[kt]]$test, row, gk(kt)$p)
            }
            cells <- list(label = "")
          }
        }
        if (between) {
          ix <- which(cc)
          r <- if (n_time == 2L) {
            .indep_test(m[[2]][ix] - m[[1]][ix], droplevels(g[ix]), b$type, method[[v]])
          } else {
            .mixed_test(lapply(m, function(x) x[ix]), droplevels(g[ix]), b$type, method[[v]])
          }
          add_test(v, "between", r, first, "pb")
        }
      } else {
        lev <- levels(m[[1]])
        lev <- lev[vapply(lev, function(l) any(vapply(m, function(x) any(x[cc] == l), logical(1))),
                          logical(1))]
        pct <- function(ix, l) vapply(m, function(x) {
          if (!length(ix)) return("-")
          k <- sum(x[ix] == l)
          paste0(k, " (", fmt(100 * k / length(ix)), "%)")
        }, character(1))
        test_k <- function(k) {
          .paired_test(lapply(m, function(x) factor(as.character(x[ixs[[k]]]), levels = lev)),
                       "categorical", "auto")
        }
        if (!compact) {
          cells <- list(label = vinfo$label[vinfo$var == v])
          for (k in seq_len(n_grp)) cells[[gk(k)$n]] <- as.character(length(ixs[[k]]))
          row <- add_row("var", cells)
          for (k in seq_len(n_grp)) add_test(v, grp_name(k), test_k(k), row, gk(k)$p)
          for (l in lev) {
            cells <- list(label = l)
            for (k in seq_len(n_grp)) cells[gk(k)$t] <- pct(ixs[[k]], l)
            add_row("level", cells)
          }
        } else {
          add_row("var", list(label = vinfo$label[vinfo$var == v]))
          for (k in seq_len(n_grp)) {
            row <- add_row("var", stats::setNames(list(names(grp_rows)[k], as.character(length(ixs[[k]]))),
                                                  c("grp", "n_1")))
            add_test(v, grp_name(k), test_k(k), row, "p_1")
            for (l in lev) add_row("level", c(list(label = l), stats::setNames(as.list(pct(ixs[[k]], l)), gk(1)$t)))
          }
        }
      }
      spans[[length(spans) + 1L]] <- list(rows = first:length(rows), cat = b$type == "categorical")
    }
  }
  list(rows = rows, tests = do.call(rbind, tests), spans = spans, keys = keys)
}

#' Noms de les columnes de la Taula 3
#'
#' Les columnes d'estadístics es diuen g<grup>_<...> (s'estrenyen si la taula
#' no cap a la pàgina); les de la n i el p-valor, no (mantenen l'amplada).
#' @noRd
.paired_keys <- function(n_grp, n_time, between, compact) {
  gs <- if (compact) 1L else seq_len(n_grp)
  c("label", if (compact) "grp",
    unlist(lapply(gs, function(k) {
      c(paste0("n_", k), paste0("g", k, "_t", seq_len(n_time)),
        if (n_time == 2L) paste0("g", k, "_chg"), paste0("p_", k))
    })),
    if (between) "pb")
}

#' Prova aparellada per a una variable
#'
#' `xs` és una llista amb els valors de cada visita (mateixes persones, en el
#' mateix ordre, sense mancants). Retorna list(test, p).
#' @noRd
.paired_test <- function(xs, type, method = "auto") {
  none <- list(test = NA_character_, p = NA_real_)
  k <- length(xs)
  n <- length(xs[[1]])
  if (n < 2L) return(none)
  if (type == "categorical") return(.paired_categorical(xs))

  m <- do.call(cbind, xs)
  res <- tryCatch({
    if (k == 2L) {
      d <- m[, 2] - m[, 1]
      if (all(d == 0)) return(none)
      param <- switch(method,
        parametric    = TRUE,
        nonparametric = FALSE,
        auto          = type == "continuous" && .is_normal(d)
      )
      if (param) {
        list(test = "t_paired", p = stats::t.test(m[, 2], m[, 1], paired = TRUE)$p.value)
      } else {
        list(test = "wilcoxon", p = suppressWarnings(
          stats::wilcox.test(m[, 2], m[, 1], paired = TRUE))$p.value)
      }
    } else {
      if (n < 3L) return(none)
      resid <- m - rowMeans(m) - rep(colMeans(m), each = n) + mean(m)
      param <- switch(method,
        parametric    = TRUE,
        nonparametric = FALSE,
        auto          = type == "continuous" && .is_normal(as.vector(resid))
      )
      if (param) .rm_anova(m) else list(test = "friedman", p = stats::friedman.test(m)$p.value)
    }
  }, error = function(e) none)
  if (is.null(res$p) || !is.finite(res$p)) res$p <- NA_real_
  res
}

#' Evolució entre grups amb 3 visites o més: model mixt lineal
#'
#' `nlme::lme(y ~ visita * grup, random = ~ 1 | persona)` i p-valor (F) de
#' la interacció visita × grup. Amb `method = "auto"`, es fa sobre els
#' valors si la variable és contínua i els residus són normals
#' (Shapiro-Wilk); si no, sobre els rangs dels valors.
#' @param xs Llista amb els valors de cada visita (mateixes persones, sense
#'   mancants).
#' @param g Grup de cada persona.
#' @noRd
.mixed_test <- function(xs, g, type, method = "auto") {
  none <- list(test = NA_character_, p = NA_real_)
  n <- length(xs[[1]]); k <- length(xs)
  if (nlevels(g) < 2L || any(table(g) < 2L)) return(none)
  long <- data.frame(y = unlist(xs, use.names = FALSE),
                     time = factor(rep(seq_len(k), each = n)),
                     grp = rep(g, k), id = factor(rep(seq_len(n), k)))
  if (length(unique(long$y)) < 2L) return(none)
  fit_p <- function(d) {
    fit <- nlme::lme(y ~ time * grp, random = ~ 1 | id, data = d,
                     control = nlme::lmeControl(returnObject = TRUE))
    list(fit = fit, p = stats::anova(fit)["time:grp", "p-value"])
  }
  tryCatch({
    use_raw <- switch(method,
      parametric    = TRUE,
      nonparametric = FALSE,
      auto          = type == "continuous"
    )
    if (use_raw) {
      r <- fit_p(long)
      if (method == "parametric" || .is_normal(as.vector(stats::residuals(r$fit)))) {
        return(list(test = "mixed", p = r$p))
      }
    }
    long$y <- rank(long$y)
    list(test = "mixed_rank", p = fit_p(long)$p)
  }, error = function(e) none)
}

#' ANOVA de mesures repetides amb la prova de Mauchly i, si cal, la
#' correcció de Greenhouse-Geisser
#' @noRd
.rm_anova <- function(m) {
  n <- nrow(m); k <- ncol(m)
  ss_time  <- n * sum((colMeans(m) - mean(m))^2)
  resid    <- m - rowMeans(m) - rep(colMeans(m), each = n) + mean(m)
  ss_err   <- sum(resid^2)
  df1 <- k - 1; df2 <- (n - 1) * (k - 1)
  f <- (ss_time / df1) / (ss_err / df2)
  # Contrastos ortonormals entre visites
  C <- stats::contr.poly(k)
  S <- t(C) %*% stats::cov(m) %*% C
  eps <- sum(diag(S))^2 / ((k - 1) * sum(S^2))
  mauchly_p <- if (n > k) {
    tryCatch(stats::mauchly.test(stats::lm(m ~ 1), X = ~1)$p.value, error = function(e) NA_real_)
  } else NA_real_
  if (!is.na(mauchly_p) && mauchly_p >= 0.05) {
    list(test = "anova_rm", p = stats::pf(f, df1, df2, lower.tail = FALSE))
  } else {
    list(test = "anova_rm_gg", p = stats::pf(f, eps * df1, eps * df2, lower.tail = FALSE))
  }
}

#' Proves aparellades per a variables categòriques
#' @noRd
.paired_categorical <- function(xs) {
  none <- list(test = NA_character_, p = NA_real_)
  k <- length(xs)
  lev <- levels(xs[[1]])
  if (length(lev) < 2L) return(none)
  if (k == 2L) {
    tab <- table(xs[[1]], xs[[2]])
    if (length(lev) == 2L) {
      b <- tab[1, 2]; c <- tab[2, 1]
      if (b + c == 0) return(none)
      return(list(test = "mcnemar", p = stats::mcnemar.test(tab)$p.value))
    }
    # McNemar-Bowker: parelles de categories amb algun canvi
    up <- tab[upper.tri(tab)]; lo <- t(tab)[upper.tri(tab)]
    ok <- (up + lo) > 0
    if (!any(ok)) return(none)
    stat <- sum((up[ok] - lo[ok])^2 / (up[ok] + lo[ok]))
    return(list(test = "bowker", p = stats::pchisq(stat, sum(ok), lower.tail = FALSE)))
  }
  if (length(lev) != 2L) return(none)
  # Q de Cochran (2 categories, 3 visites o més): 1 = segona categoria
  y <- vapply(xs, function(x) as.integer(x == lev[2]), integer(length(xs[[1]])))
  if (is.null(dim(y))) y <- matrix(y, nrow = 1)
  cj <- colSums(y); ri <- rowSums(y); N <- sum(y)
  den <- k * N - sum(ri^2)
  if (den == 0) return(none)
  q <- (k - 1) * (k * sum(cj^2) - N^2) / den
  list(test = "cochran_q", p = stats::pchisq(q, k - 1, lower.tail = FALSE))
}

# Taula ------------------------------------------------------------------------

#' Munta el flextable de la Taula 3
#' @noRd
.paired_flextable <- function(res, tests, times, chg_lab, grp_titles, group_lab, between,
                              compact, theme, p_digits, language) {
  rows  <- res$rows
  keys  <- res$keys
  kinds <- vapply(rows, `[[`, character(1), "kind")
  n_time  <- length(times)
  chg_col <- n_time == 2L
  n_grp   <- if (compact || is.null(grp_titles)) 1L else length(grp_titles)
  per_grp <- 2L + n_time + as.integer(chg_col) + as.integer(compact)

  df <- as.data.frame(do.call(rbind, lapply(rows, `[[`, "cells")), stringsAsFactors = FALSE)
  names(df) <- keys
  p_txt <- .fmt_p(tests$p, p_digits)
  for (k in seq_len(nrow(tests))) df[tests$row[k], tests$key[k]] <- p_txt[k]

  ft <- flextable::flextable(df, col_keys = keys)
  if (!is.null(grp_titles) && !compact) chg_lab <- .tr("change", language)
  sub_lab <- c(.tr("n", language), times, if (chg_col) chg_lab, .tr("p", language))
  btw_key <- if (n_time == 2L) "chg_between" else "evo_between"
  pb_lab  <- paste0(.tr("p", language), "\n",
                    sub(" (\\S+)$", "\n\\1", tolower(.tr(btw_key, language))))
  hdr <- if (compact) {
    c("", group_lab, sub_lab, if (between) pb_lab)
  } else {
    c("", rep(sub_lab, n_grp), if (between) .tr("p", language))
  }
  ft <- flextable::set_header_labels(ft, values = stats::setNames(as.list(hdr), keys))
  if (n_grp > 1) {
    top <- c("", grp_titles, if (between) sub(" ", "\n", .tr(btw_key, language)))
    ft <- flextable::add_header_row(ft, values = top,
                                    colwidths = c(1, rep(per_grp, n_grp), if (between) 1))
  }
  ft <- .style_desc(ft, theme, kinds = kinds, n_grp = n_grp, per_grp = per_grp,
                    cat_block = integer(), p_col = between)
  if (n_grp > 1) {
    ft <- flextable::merge_v(ft, j = 1, part = "header")
    ft <- flextable::hline(ft, i = 1, j = 2:(length(keys) - as.integer(between)),
                           border = officer::fp_border(color = "#FFFFFF", width = 0.75),
                           part = "header")
  }

  # Format compacte: una fila per grup; l'etiqueta i el p del canvi entre
  # grups ocupen totes les files de la variable; línia suau entre variables
  if (compact) {
    th <- .mcs_themes[[theme]]
    for (s in res$spans) {
      if (!s$cat) {
        ft <- flextable::merge_at(ft, i = s$rows, j = "label", part = "body")
        if (between) ft <- flextable::merge_at(ft, i = s$rows, j = "pb", part = "body")
      }
      last <- max(s$rows)
      if (last < length(rows) && kinds[last + 1L] != "title") {
        ft <- flextable::hline(ft, i = last, border = officer::fp_border(color = th$col_grid, width = 0.5),
                               part = "body")
      }
    }
    ft <- flextable::align(ft, j = "grp", align = "left", part = "all")
  }

  # Columnes de p: lletra de la prova en superíndex i fons segons el p-valor
  for (k in seq_len(nrow(tests))) {
    if (!is.na(tests$letter[k])) {
      ft <- flextable::compose(ft, i = tests$row[k], j = tests$key[k], part = "body",
                               value = flextable::as_paragraph(
                                 flextable::as_chunk(p_txt[k]),
                                 flextable::as_sup(tests$letter[k])))
    }
    ft <- flextable::bg(ft, i = tests$row[k], j = tests$key[k], bg = .p_bg(tests$p[k]), part = "body")
  }
  ft <- flextable::valign(ft, valign = "center", part = "body")
  flextable::autofit(ft)
}
