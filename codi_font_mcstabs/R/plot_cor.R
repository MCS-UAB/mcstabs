#' Gràfic de correlacions (núvol de punts)
#'
#' Fa un núvol de punts per a cada parella de variables numèriques. És la
#' parella gràfica de [tab_cor()]: les parelles, la r i el p-valor són els
#' de la taula.
#'
#' **Quin gràfic surt**
#'
#' * Cada persona és un **punt gris** (només les que tenen les dues dades).
#' * Una **línia vermella** mostra la tendència: la recta de regressió.
#'   Amb `line = FALSE` no surt.
#' * **A dalt**: la r (Pearson) o la \eqn{\rho} (Spearman), el p-valor, la
#'   prova i la n, com a [tab_cor()].
#' * **Parelles**: sense `with`, totes les parelles de variables de `vars`
#'   (les de la meitat de sota de la matriu de [tab_cor()]). Amb `with`, cada
#'   variable de `vars` amb la variable `with`, que va a l'eix horitzontal.
#' * **Grups** (`group`): un requadre per grup, amb la seva r i p al títol.
#'
#' @inheritParams tab_cor
#' @inheritParams plot_indep
#' @param line Si és `TRUE` (per defecte), surt la línia vermella de
#'   tendència (recta de regressió).
#' @param digits Decimals de la r. Per defecte 2.
#'
#' @return Com [plot_indep()]: un gràfic `ggplot` si hi ha una sola parella,
#'   o una llista de gràfics si n'hi ha diverses. L'atribut `"tests"` és el
#'   de [tab_cor()].
#'
#' @seealso [tab_cor()], [mcs_manual()]
#'
#' @examples
#' if (requireNamespace("survival", quietly = TRUE)) {
#'   d <- survival::lung
#'   plot_cor(d, vars = c("ph.karno" = "Karnofsky (metge)"),
#'            with = c("age" = "Edat (anys)"))
#' }
#' @export
plot_cor <- function(data,
                     vars = NULL,
                     with = NULL,
                     group = NULL,
                     type = NULL,
                     test = NULL,
                     line = TRUE,
                     digits = 2,
                     p = TRUE,
                     p_digits = 3,
                     combine = FALSE,
                     ncol = NULL,
                     language = NULL,
                     theme = NULL) {

  # 1. Comprovacions -----------------------------------------------------------
  if (!is.data.frame(data)) {
    cli::cli_abort("{.arg data} ha de ser un {.cls data.frame}.")
  }
  for (a in c("line", "p", "combine")) {
    v <- get(a)
    if (!is.logical(v) || length(v) != 1L || is.na(v)) {
      cli::cli_abort("{.arg {a}} ha de ser {.code TRUE} o {.code FALSE}.")
    }
  }
  .check_plot_args(digits, NULL, p_digits, ncol)
  language <- .check_language(language)
  theme    <- .check_theme(theme)

  # 2. Correlacions: exactament les de tab_cor() -------------------------------
  tests <- attr(tab_cor(data, vars = vars, with = with, group = group, type = type,
                        test = test, digits = digits, p_digits = p_digits,
                        language = language, theme = theme), "tests")
  grouped <- "group" %in% names(tests)
  pairs <- unique(tests[, c("var1", "label1", "var2", "label2")])

  dat <- as.data.frame(data)
  num <- function(x) as.numeric(if (is.ordered(x)) as.integer(x) else x)
  if (grouped) {
    dat <- dat[!is.na(dat[[group]]), , drop = FALSE]
    dat[[group]] <- droplevels(as.factor(dat[[group]]))
  }

  # 3. Un gràfic per parella ---------------------------------------------------
  plots <- lapply(seq_len(nrow(pairs)), function(k) {
    pr <- pairs[k, ]
    tv <- tests[tests$var1 == pr$var1 & tests$var2 == pr$var2, , drop = FALSE]
    df <- data.frame(x = num(dat[[pr$var2]]), y = num(dat[[pr$var1]]),
                     g = if (grouped) dat[[group]] else factor("all"))
    df <- df[!is.na(df$x) & !is.na(df$y), , drop = FALSE]
    if (!nrow(df)) {
      lab <- paste(pr$label1, "\u2013", pr$label2)
      return(.plot_empty(lab, "no_data_cor", language, theme))
    }
    .plot_cor_pair(df, pr$label2, pr$label1, tv, grouped, line, digits, p, p_digits, theme)
  })
  names(plots) <- paste(pairs$var1, pairs$var2, sep = "_")

  if (length(plots) == 1L && !combine) {
    out <- plots[[1]]
    attr(out, "tests") <- tests
    return(out)
  }
  structure(plots, class = c(if (combine) "mcs_plot_grid", "mcs_plots"),
            ncol = as.integer(ncol %||% min(2L, length(plots))), tests = tests)
}

#' Text "r = 0.32; p = 0.004" (ρ si és Spearman)
#' @noRd
.cor_txt <- function(r, p, test_name, digits, p_digits) {
  sym <- if (!is.na(test_name) && grepl("Spearman", test_name)) "\u03c1" else "r"
  pt <- .p_subtitle(p, "", p_digits)
  pt <- sub(" \\(\\)$", "", pt)
  paste0(sym, " = ", .fmt_r(r, digits), "; ", pt)
}

#' Núvol de punts d'una parella
#' @noRd
.plot_cor_pair <- function(df, xlab, ylab, tv, grouped, line, digits, p, p_digits, theme) {
  th <- .mcs_themes[[theme]]
  gg <- ggplot2::ggplot(df, ggplot2::aes(x = .data$x, y = .data$y)) +
    ggplot2::geom_point(colour = "grey40", alpha = 0.55, size = 1.4)
  if (line) {
    gg <- gg + ggplot2::geom_smooth(method = "lm", formula = y ~ x, se = FALSE,
                                    colour = "#C00000", linewidth = 1.1)
  }
  tests_used <- unique(stats::na.omit(tv$test_name))
  if (grouped) {
    strip <- vapply(levels(df$g), function(l) {
      r <- tv[tv$group %in% l, , drop = FALSE]
      head <- paste0(l, " (n = ", if (nrow(r)) r$n[1] else 0, ")")
      if (p && nrow(r)) paste0(head, "\n", .cor_txt(r$r[1], r$p[1], r$test_name[1], digits, p_digits))
      else head
    }, character(1))
    sub <- if (p && length(tests_used)) paste(tests_used, collapse = "; ") else NULL
    gg <- gg + ggplot2::facet_wrap(~ g, nrow = 1, labeller = ggplot2::as_labeller(strip))
  } else {
    sub <- paste0(
      if (p) paste0(.cor_txt(tv$r[1], tv$p[1], tv$test_name[1], digits, p_digits), " \u00b7 "),
      "n = ", tv$n[1],
      if (p && !is.na(tv$test_name[1])) paste0("\n", tv$test_name[1]))
  }
  gg + ggplot2::labs(subtitle = sub, x = xlab, y = ylab) +
    .mcs_gg_theme(theme) +
    ggplot2::theme(axis.title.y = ggplot2::element_text(face = "bold", colour = th$col_main,
                                                        margin = ggplot2::margin(r = 4)),
                   panel.grid.major.x = ggplot2::element_line(colour = th$col_band, linewidth = 0.4),
                   strip.background = ggplot2::element_rect(fill = th$col_band, colour = NA),
                   strip.text = ggplot2::element_text(colour = th$col_main, face = "bold"))
}
