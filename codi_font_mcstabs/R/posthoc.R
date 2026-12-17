#' Comparacions per parelles (post-hoc) d'una variable
#'
#' Segons la prova global feta a la Taula 2:
#' * ANOVA de Welch -> Games-Howell.
#' * Kruskal-Wallis -> Dunn (amb correcció d'empats), p ajustada per Holm.
#' * Khi quadrat / Fisher -> la mateixa prova (regla de Cochran) a cada
#'   parella de grups, p ajustada per Holm.
#'
#' @param x Valors de la variable.
#' @param g Factor de grup.
#' @param test Clau de la prova global (p. ex. "anova_welch", "kruskal", "chisq").
#' @param pairs Matriu de 2 files amb les parelles de nivells (de `combn()`).
#' @return list(test = clau de la prova post-hoc, p = vector de p-valors, un
#'   per parella, `NA` si la parella no es pot comparar).
#' @noRd
.posthoc_test <- function(x, g, test, pairs) {
  p <- rep(NA_real_, ncol(pairs))
  ok <- !is.na(x) & !is.na(g)
  x <- x[ok]; g <- droplevels(g[ok])
  if (test %in% c("chisq", "fisher", "fisher_sim")) {
    for (k in seq_len(ncol(pairs))) {
      s <- g %in% pairs[, k]
      if (length(unique(g[s])) < 2L) next
      p[k] <- .test_categorical(x[s], droplevels(g[s]))$p
    }
    return(list(test = "ph_cat", p = stats::p.adjust(p, "holm")))
  }
  # Numèriques: només els grups amb 2 valors o més (com a la prova global)
  keep <- g %in% names(which(table(g) >= 2))
  x <- x[keep]; g <- droplevels(g[keep])
  lv <- levels(g)
  ok_pair <- pairs[1, ] %in% lv & pairs[2, ] %in% lv
  if (test == "anova_welch") {
    m <- tapply(x, g, mean); v <- tapply(x, g, stats::var); n <- tapply(x, g, length)
    k_grp <- nlevels(g)
    for (k in which(ok_pair)) {
      a <- pairs[1, k]; b <- pairs[2, k]
      se2 <- v[[a]] / n[[a]] + v[[b]] / n[[b]]
      if (se2 == 0) next
      df <- se2^2 / ((v[[a]] / n[[a]])^2 / (n[[a]] - 1) + (v[[b]] / n[[b]])^2 / (n[[b]] - 1))
      q  <- abs(m[[a]] - m[[b]]) / sqrt(se2 / 2)
      p[k] <- stats::ptukey(q, nmeans = k_grp, df = df, lower.tail = FALSE)
    }
    return(list(test = "ph_gh", p = p))
  }
  # Kruskal-Wallis -> Dunn
  r <- rank(x); N <- length(x)
  rm <- tapply(r, g, mean); n <- tapply(r, g, length)
  ties <- table(x); ties <- sum(ties^3 - ties)
  s2 <- N * (N + 1) / 12 - ties / (12 * (N - 1))
  for (k in which(ok_pair)) {
    a <- pairs[1, k]; b <- pairs[2, k]
    z <- (rm[[a]] - rm[[b]]) / sqrt(s2 * (1 / n[[a]] + 1 / n[[b]]))
    p[k] <- 2 * stats::pnorm(-abs(z))
  }
  list(test = "ph_dunn", p = stats::p.adjust(p, "holm"))
}

#' Variables de la taula de post-hoc: les que tenen p < 0.05 en una prova
#' de 3 grups o més
#' @noRd
.posthoc_sig <- function(tests) {
  tests[!is.na(tests$p) & tests$p < 0.05 & !is.na(tests$test) &
          tests$test %in% c("anova_welch", "kruskal", "chisq", "fisher", "fisher_sim"), ,
        drop = FALSE]
}

#' Taula de post-hoc (Taula 2 i canvi entre grups de la Taula 3)
#'
#' Una fila per variable significativa i una columna per parella de grups.
#' @param sig `data.frame` amb `var`, `label` i `test` (prova global).
#' @param xs Llista amb els valors de cada variable de `sig` (mateix ordre).
#' @param g Factor de grup (mateixa llargada que cada element de `xs`).
#' Retorna `NULL` si no hi ha cap variable o hi ha menys de 3 grups.
#' @noRd
.posthoc_table <- function(sig, xs, g, p_digits, theme, language, doc_w,
                           size = .mcs_themes[[theme]]$size) {
  lv <- levels(g)
  if (length(lv) < 3L || !nrow(sig)) return(NULL)

  pairs <- utils::combn(lv, 2)
  res <- lapply(seq_len(nrow(sig)), function(i) .posthoc_test(xs[[i]], g, sig$test[i], pairs))
  ph <- data.frame(var = rep(sig$var, each = ncol(pairs)),
                   label = rep(sig$label, each = ncol(pairs)),
                   group1 = pairs[1, ], group2 = pairs[2, ],
                   test = rep(vapply(res, `[[`, character(1), "test"), each = ncol(pairs)),
                   p = unlist(lapply(res, `[[`, "p")), stringsAsFactors = FALSE)
  used <- unique(ph$test)
  ph$letter <- letters[match(ph$test, used)]
  ph$test_name <- vapply(ph$test, .tr, character(1), language = language)

  # Taula: etiqueta + una columna per parella
  np   <- ncol(pairs)
  keys <- c("label", paste0("g", seq_len(np), "_1"))
  pm   <- matrix(.fmt_p(ph$p, p_digits), ncol = np, byrow = TRUE)
  df   <- as.data.frame(cbind(sig$label, pm), stringsAsFactors = FALSE)
  names(df) <- keys
  ft <- flextable::flextable(df, col_keys = keys)
  hdr <- stats::setNames(as.list(c(.tr("posthoc_title", language),
                                   paste(pairs[1, ], "vs", pairs[2, ]))), keys)
  ft <- flextable::set_header_labels(ft, values = hdr)
  ft <- .style_desc(ft, theme, kinds = rep("var", nrow(sig)), n_grp = np, per_grp = 1L)
  ft <- flextable::align(ft, j = 1, align = "left", part = "header")
  ft <- flextable::valign(ft, valign = "center", part = "all")

  # Lletra de la prova en superíndex i fons segons el p-valor
  pv <- matrix(ph$p, ncol = np, byrow = TRUE)
  lt <- matrix(ph$letter, ncol = np, byrow = TRUE)
  for (i in seq_len(nrow(sig))) for (j in seq_len(np)) {
    if (is.na(pv[i, j])) next
    ft <- flextable::compose(ft, i = i, j = keys[j + 1L], part = "body",
                             value = flextable::as_paragraph(flextable::as_chunk(pm[i, j]),
                                                             flextable::as_sup(lt[i, j])))
    ft <- flextable::bg(ft, i = i, j = keys[j + 1L], bg = .p_bg(pv[i, j]), part = "body")
  }

  if (!is.null(doc_w)) {
    ft <- .fit_page(ft, max_w = doc_w, size = size)
  } else {
    ft <- .fit_page(ft, max_w = Inf, size = size)
  }
  ft <- .add_test_legend(ft, ph, used, theme)
  attr(ft, "tests") <- ph[, c("var", "label", "group1", "group2", "test_name", "letter", "p")]
  ft
}

#' Treu la marca de taula doble i retorna només la taula principal
#' @noRd
.main_table <- function(x) {
  class(x) <- setdiff(class(x), "mcs_table")
  attr(x, "posthoc") <- NULL
  x
}

#' Mostra la Taula 2 i, a sota, la taula de post-hoc
#'
#' Quan [tab_indep()] fa post-hoc, retorna la taula principal amb la taula de
#' post-hoc guardada a dins. En fer Knit d'un Rmd, a la pantalla de RStudio i
#' amb [export_word()] surten les dues, una a sota de l'altra.
#' @param x Taula creada per [tab_indep()].
#' @param ... No es fa servir.
#' @return `x`, de manera invisible.
#' @export
print.mcs_table <- function(x, ...) {
  ph <- attr(x, "posthoc")
  main <- .main_table(x)
  if (!interactive()) {
    print(main); print(ph)
    return(invisible(x))
  }
  page <- htmltools::tagList(flextable::htmltools_value(main), htmltools::br(),
                             flextable::htmltools_value(ph))
  print(htmltools::browsable(page))
  invisible(x)
}

#' @exportS3Method knitr::knit_print
knit_print.mcs_table <- function(x, ...) {
  a <- knitr::knit_print(.main_table(x), ...)
  b <- knitr::knit_print(attr(x, "posthoc"), ...)
  knitr::asis_output(paste(c(a, "", b), collapse = "\n\n"),
                     meta = c(attr(a, "knit_meta"), attr(b, "knit_meta")))
}
