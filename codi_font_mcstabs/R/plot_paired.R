#' Gràfic de mesures aparellades (evolució entre visites)
#'
#' Fa un gràfic per a cada variable de `vars`, amb les visites a l'eix
#' horitzontal. És la parella gràfica de [tab_paired()]: les dades s'escriuen
#' igual (format ample o llarg), entren les mateixes persones (les que tenen
#' la variable a totes les visites) i el p-valor és el de la taula.
#'
#' **Quin gràfic surt**
#'
#' * **Numèriques** (`plot = "lines"`, per defecte): un punt per persona a
#'   cada visita, una línia gris fina que uneix els punts de cada persona i
#'   una línia vermella que uneix les mitjanes de les visites. Amb
#'   `plot = "box"`, un boxplot per visita, sense línies.
#' * **Categòriques**: una barra per visita que arriba al 100%, dividida per
#'   categories, amb el % escrit a dins.
#' * **Grups** (`group`): un requadre per grup, un al costat de l'altre, amb
#'   el grup i la seva n al títol.
#' * **p-valor** (a dalt): sense grups, el de la prova entre visites; amb
#'   grups, el de la comparació entre grups (canvi o evolució entre grups).
#'   A les categòriques amb grups, la p de cada grup surt al títol del seu
#'   requadre.
#'
#' @inheritParams tab_paired
#' @inheritParams plot_indep
#' @param group Opcional. Nom de la columna de grup, com a [tab_paired()].
#' @param plot Gràfic de les numèriques: `"lines"` (línia per persona i
#'   mitjana en vermell, per defecte) o `"box"` (boxplot per visita).
#' @param colors Color dels boxplots (`plot = "box"`, només el primer) i de
#'   les categories a les categòriques. Per defecte `NULL` (colors del tema).
#'
#' @return Com [plot_indep()]: un gràfic `ggplot` si hi ha una variable, o
#'   una llista de gràfics si n'hi ha diverses. L'atribut `"tests"` és el de
#'   [tab_paired()].
#'
#' @seealso [tab_paired()], [plot_indep()], [mcs_manual()]
#'
#' @examples
#' if (requireNamespace("MASS", quietly = TRUE)) {
#'   plot_paired(MASS::anorexia,
#'               vars  = list("Pes (lliures)" = c("Prewt", "Postwt")),
#'               time  = c("Abans", "Després"),
#'               group = "Treat")
#' }
#' plot_paired(ChickWeight[ChickWeight$Time %in% c(0, 10, 21), ],
#'             vars = c("weight" = "Pes (g)"), id = "Chick", time = "Time")
#' @export
plot_paired <- function(data,
                        vars = NULL,
                        id = NULL,
                        time = NULL,
                        group = NULL,
                        type = NULL,
                        test = NULL,
                        plot = c("lines", "box"),
                        digits = 1,
                        colors = NULL,
                        p = TRUE,
                        p_digits = 3,
                        combine = FALSE,
                        ncol = NULL,
                        language = NULL,
                        theme = NULL) {

  # 1. Comprovacions d'entrada -------------------------------------------------
  if (!is.data.frame(data)) {
    cli::cli_abort("{.arg data} ha de ser un {.cls data.frame}.")
  }
  if (!is.null(group) && (!is.character(group) || length(group) != 1L ||
                          !group %in% names(data))) {
    cli::cli_abort("{.arg group} ha de ser el nom d'una columna de {.arg data}.")
  }
  for (a in c("p", "combine")) {
    v <- get(a)
    if (!is.logical(v) || length(v) != 1L || is.na(v)) {
      cli::cli_abort("{.arg {a}} ha de ser {.code TRUE} o {.code FALSE}.")
    }
  }
  .check_plot_args(digits, colors, p_digits, ncol)
  plot <- .match_opt(plot, "plot")
  language <- .check_language(language)
  theme    <- .check_theme(theme)

  # 2. Dades i proves (exactament les de tab_paired) ---------------------------
  pd <- if (is.list(vars) && !is.data.frame(vars)) {
    .paired_from_wide(data, vars, time, group)
  } else {
    .paired_from_long(data, vars, id, time, group)
  }
  types <- .detect_types(pd$stack, pd$vinfo$var, type)
  tests <- suppressWarnings(attr(
    tab_paired(data, vars = vars, id = id, time = time, group = group, type = type,
               test = test, posthoc = FALSE, p_digits = p_digits,
               language = language, theme = theme),
    "tests"))

  # 3. Un gràfic per variable -------------------------------------------------
  plots <- lapply(seq_len(nrow(pd$vinfo)), function(k) {
    v   <- pd$vinfo$var[k]
    lab <- pd$vinfo$label[k]
    tv  <- tests[tests$var == v, , drop = FALSE]
    attr(tv, "btw_label") <- .tr(if (length(pd$times) == 2L) "chg_between" else "evo_between",
                                 language)
    df  <- .paired_long(pd$mats[[v]], pd$times, pd$group)
    if (!nrow(df)) {
      reason <- if (all(vapply(pd$mats[[v]], function(x) all(is.na(x)), logical(1)))) "no_data_na"
                else "no_data_paired"
      return(.plot_empty(lab, reason, language, theme))
    }
    if (types[[v]] == "categorical") {
      .plot_paired_cat(df, lab, tv, p, p_digits, digits, colors, theme)
    } else {
      .plot_paired_num(df, lab, tv, p, p_digits, plot, colors, theme)
    }
  })
  names(plots) <- pd$vinfo$var

  if (length(plots) == 1L && !combine) {
    out <- plots[[1]]
    attr(out, "tests") <- tests
    return(out)
  }
  structure(plots, class = c(if (combine) "mcs_plot_grid", "mcs_plots"),
            ncol = as.integer(ncol %||% min(2L, length(plots))), tests = tests)
}

#' Comprovacions comunes dels arguments dels gràfics
#' @noRd
.check_plot_args <- function(digits, colors, p_digits, ncol, call = rlang::caller_env()) {
  if (!is.numeric(digits) || length(digits) != 1L || digits < 0) {
    cli::cli_abort("{.arg digits} ha de ser un nombre enter no negatiu.", call = call)
  }
  if (!is.numeric(p_digits) || length(p_digits) != 1L || p_digits < 1) {
    cli::cli_abort("{.arg p_digits} ha de ser un nombre enter positiu.", call = call)
  }
  if (!is.null(ncol) && (!is.numeric(ncol) || length(ncol) != 1L || ncol < 1)) {
    cli::cli_abort("{.arg ncol} ha de ser un nombre enter positiu.", call = call)
  }
  if (!is.null(colors)) {
    ok <- is.character(colors) && length(colors) > 0 &&
      all(vapply(colors, function(z) !inherits(try(grDevices::col2rgb(z), silent = TRUE),
                                                  "try-error"), logical(1)))
    if (!ok) {
      cli::cli_abort("{.arg colors} ha de ser un vector de colors, p. ex. {.code c(\"#4472C4\", \"#ED7D31\")}.",
                     call = call)
    }
  }
  invisible(TRUE)
}

#' Una variable (llista de visites) -> data.frame llarg amb casos complets
#' @noRd
.paired_long <- function(m, times, grp) {
  ok <- Reduce(`&`, lapply(m, function(x) !is.na(x)))
  if (!is.null(grp)) ok <- ok & !is.na(grp)
  n <- sum(ok)
  data.frame(
    id    = rep(seq_len(n), times = length(m)),
    t     = rep(seq_along(times), each = n),
    time  = factor(rep(times, each = n), levels = times),
    value = unlist(lapply(m, function(x) {
      x <- x[ok]
      if (is.factor(x)) as.character(x) else x
    }), use.names = FALSE),
    g     = if (is.null(grp)) factor(rep("all", n * length(m)), levels = "all")
            else rep(droplevels(as.factor(grp))[ok], times = length(m)),
    stringsAsFactors = FALSE
  )
}

#' p-valor que surt a dalt del gràfic (amb grups: el de la comparació entre
#' grups; sense: el de les visites)
#' @noRd
.paired_p_txt <- function(tv, p_digits) {
  btw <- any(tv$group %in% "between")
  r <- if (btw) tv[tv$group %in% "between", ][1, ] else tv[1, ]
  txt <- .p_subtitle(r$p, r$test_name, p_digits)
  if (btw) txt <- paste0(attr(tv, "btw_label"), ": ", txt)
  txt
}

#' Gràfic d'una variable numèrica entre visites
#'
#' `"lines"`: un punt per persona i visita, una línia gris per persona i la
#' línia vermella de la mitjana. `"box"`: un boxplot per visita. Amb grups,
#' un requadre per grup.
#' @noRd
.plot_paired_num <- function(df, label, tv, p, p_digits, plot, colors, theme) {
  th <- .mcs_themes[[theme]]
  df$value <- as.numeric(df$value)
  grouped <- !identical(levels(df$g), "all")
  n_g <- tapply(df$id, df$g, function(z) length(unique(z)))
  sub <- if (p) .paired_p_txt(tv, p_digits) else NULL
  if (!grouped) sub <- paste(c(sub, paste0("n = ", n_g[[1]])), collapse = " \u00b7 ")
  df$pid <- interaction(df$g, df$id, drop = TRUE)

  gg <- ggplot2::ggplot(df, ggplot2::aes(x = .data$time, y = .data$value))
  if (plot == "lines") {
    red <- "#C00000"
    mn <- if (nrow(df)) stats::aggregate(value ~ time + g, data = df, FUN = mean) else df
    gg <- gg +
      ggplot2::geom_line(ggplot2::aes(group = .data$pid), colour = "grey55",
                         alpha = 0.45, linewidth = 0.35) +
      ggplot2::geom_point(colour = "grey45", alpha = 0.6, size = 1) +
      ggplot2::geom_line(data = mn, ggplot2::aes(group = .data$g), colour = red,
                         linewidth = 1.3) +
      ggplot2::geom_point(data = mn, colour = red, size = 2.4)
  } else {
    base <- .mcs_colors(1L, colors)
    gg <- gg + ggplot2::geom_boxplot(fill = .mix(base, 0.35), colour = .mix(base, -0.35),
                                     width = 0.55, linewidth = 0.5, outlier.size = 1.2)
  }
  gg <- gg +
    ggplot2::scale_x_discrete(expand = ggplot2::expansion(add = 0.4)) +
    ggplot2::labs(title = label, subtitle = sub, x = NULL, y = NULL) +
    .mcs_gg_theme(theme)
  if (grouped && nrow(df)) {           # sense dades: sense panells
    strip <- stats::setNames(paste0(levels(df$g), " (n = ", n_g[levels(df$g)], ")"), levels(df$g))
    gg <- gg + ggplot2::facet_wrap(~ g, nrow = 1, labeller = ggplot2::as_labeller(strip)) +
      ggplot2::theme(strip.background = ggplot2::element_rect(fill = th$col_band, colour = NA),
                     strip.text = ggplot2::element_text(colour = th$col_main, face = "bold"))
  }
  gg
}

#' Gràfic d'una variable categòrica entre visites (% dins de cada visita)
#' @noRd
.plot_paired_cat <- function(df, label, tv, p, p_digits, digits, colors, theme) {
  grouped <- !identical(levels(df$g), "all")
  x <- factor(df$value)
  if (is.factor(df$value)) x <- df$value
  cats <- levels(x)
  tab <- as.data.frame(table(cat = x, time = df$time, g = df$g), stringsAsFactors = FALSE)
  tot <- stats::ave(tab$Freq, tab$time, tab$g, FUN = sum)
  tab$pct <- ifelse(tot > 0, 100 * tab$Freq / tot, 0)
  tab$cat  <- factor(tab$cat, levels = cats)
  tab$time <- factor(tab$time, levels = levels(df$time))
  tab$txt  <- ifelse(tab$pct > 0, paste0(formatC(tab$pct, format = "f", digits = digits), "%"), "")
  cols <- stats::setNames(.mcs_colors(length(cats), colors), cats)

  n_g <- tapply(df$id, df$g, function(z) length(unique(z)))
  if (grouped) {
    # Títol de cada requadre: grup, n i p de les visites dins del grup
    strip <- vapply(levels(df$g), function(l) {
      r <- tv[tv$group %in% l, , drop = FALSE]
      pt <- if (p && nrow(r)) paste0("\n", .p_subtitle(r$p[1], r$test_name[1], p_digits)) else ""
      paste0(l, " (n = ", n_g[[l]], ")", pt)
    }, character(1))
    tab$g <- factor(strip[tab$g], levels = strip)
    sub <- NULL
  } else {
    sub <- paste(c(if (p) .paired_p_txt(tv, p_digits), paste0("n = ", n_g[[1]])),
                 collapse = " \u00b7 ")
  }
  size_txt <- (.mcs_themes[[theme]]$size - 2) / ggplot2::.pt
  gg <- ggplot2::ggplot(tab, ggplot2::aes(x = .data$time, y = .data$pct, fill = .data$cat)) +
    ggplot2::geom_col(position = ggplot2::position_stack(reverse = TRUE), width = 0.8,
                      colour = "white", linewidth = 0.4) +
    ggplot2::geom_text(ggplot2::aes(label = .data$txt, group = .data$cat),
                       position = ggplot2::position_stack(vjust = 0.5, reverse = TRUE),
                       colour = "black", size = size_txt, family = "sans") +
    ggplot2::scale_fill_manual(values = cols, drop = FALSE) +
    ggplot2::scale_y_continuous(limits = c(0, 100.01), labels = function(b) paste0(b, "%"),
                                expand = ggplot2::expansion(mult = c(0, 0.03))) +
    ggplot2::labs(title = label, subtitle = sub, x = NULL, y = NULL) +
    .mcs_gg_theme(theme) +
    ggplot2::theme(legend.position = "bottom",
                   legend.key.size = ggplot2::unit(0.4, "cm"),
                   legend.margin = ggplot2::margin(t = -4))
  if (grouped && nrow(df)) {           # sense dades: sense panells
    th <- .mcs_themes[[theme]]
    gg <- gg + ggplot2::facet_wrap(~ g, nrow = 1) +
      ggplot2::theme(strip.background = ggplot2::element_rect(fill = th$col_band, colour = NA),
                     strip.text = ggplot2::element_text(colour = th$col_main, face = "bold"))
  }
  gg
}
