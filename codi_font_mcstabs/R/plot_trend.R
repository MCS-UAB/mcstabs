#' Gràfic de tendència per categories ordenades
#'
#' Fa un gràfic per a cada variable de `vars`, amb les categories ordenades
#' de `group` (p. ex. grups d'edat) a l'eix horitzontal. És la parella gràfica
#' de [tab_trend()]: la p de tendència i la R\eqn{^2} són les de la taula.
#'
#' **Quin gràfic surt**
#'
#' * **Numèriques** (`plot = "points"`, per defecte): un punt gris per
#'   persona a cada categoria (una mica separats perquè es vegin tots) i una
#'   línia vermella que uneix les mitjanes de les categories. Amb
#'   `plot = "box"`, un boxplot per categoria i la mateixa línia vermella.
#' * **Categòriques**: una barra per categoria que arriba al 100%, dividida
#'   per categories de la variable, amb el % escrit a dins (com a
#'   [plot_indep()]).
#' * Sota cada categoria surt la n de dades vàlides i, sota l'eix, el nom de
#'   `group`.
#' * **A dalt**: la p de tendència i la R\eqn{^2} de [tab_trend()] i, a sota,
#'   la prova.
#'
#' @inheritParams tab_trend
#' @inheritParams plot_indep
#' @param group Nom (text) de la variable amb ordre. Obligatori. Es pot donar
#'   amb el nom que es veurà a l'eix, p. ex. `c("edat_g" = "Edat")`.
#' @param plot Gràfic de les numèriques: `"points"` (punts i línia de
#'   mitjanes, per defecte) o `"box"` (boxplot i línia de mitjanes).
#' @param colors Color dels boxplots (`plot = "box"`, només el primer) i de
#'   les categories a les variables categòriques. Per defecte `NULL`.
#'
#' @return Com [plot_indep()]: un gràfic `ggplot` si hi ha una variable, o
#'   una llista de gràfics si n'hi ha diverses. L'atribut `"tests"` és el de
#'   [tab_trend()].
#'
#' @seealso [tab_trend()], [mcs_manual()]
#'
#' @examples
#' if (requireNamespace("survival", quietly = TRUE)) {
#'   d <- survival::lung
#'   d$edat_g <- cut(d$age, c(0, 60, 70, Inf), right = FALSE,
#'                   labels = c("<60", "60-69", "70+"))
#'   plot_trend(d, vars = c("meal.cal" = "Calories per àpat"),
#'              group = c("edat_g" = "Edat"))
#' }
#' @export
plot_trend <- function(data,
                       vars = NULL,
                       group,
                       type = NULL,
                       test = NULL,
                       plot = c("points", "box"),
                       digits = 1,
                       colors = NULL,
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
  if (missing(group) || is.null(group)) {
    cli::cli_abort("Cal indicar {.arg group}: la variable ordenada (p. ex. grups d'edat).")
  }
  if (!is.character(group) || length(group) != 1L) {
    cli::cli_abort("{.arg group} ha de ser el nom d'una columna de {.arg data}.")
  }
  g_label <- NULL
  if (!is.null(names(group)) && nzchar(names(group))) {
    g_label <- unname(group); group <- names(group)
  }
  group <- unname(group)
  if (!group %in% names(data)) {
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
  g_label  <- g_label %||% attr(data[[group]], "label", exact = TRUE) %||% group

  # 2. Proves: exactament les de tab_trend() -----------------------------------
  tests <- attr(tab_trend(data, vars = vars, group = group, type = type, test = test,
                          p_digits = p_digits, language = language, theme = theme),
                "tests")
  types <- stats::setNames(tests$type, tests$var)

  # 3. Dades (com a tab_trend: sense el grup mancant, categories en ordre) ----
  dat <- as.data.frame(data)
  dat <- dat[!is.na(dat[[group]]), , drop = FALSE]
  gv <- dat[[group]]
  if (is.character(gv) || is.logical(gv)) gv <- factor(gv)
  gv <- droplevels(as.factor(gv))

  # 4. Un gràfic per variable -------------------------------------------------
  plots <- lapply(seq_len(nrow(tests)), function(k) {
    v   <- tests$var[k]
    sub <- if (p) .trend_subtitle(tests[k, ], p_digits, language) else NULL
    if (all(is.na(dat[[v]]))) return(.plot_empty(tests$label[k], "no_data_na", language, theme))
    if (types[[v]] == "categorical") {
      .plot_cat(dat[[v]], gv, tests$label[k], g_label, sub, "stack", digits, colors, theme)
    } else {
      .plot_trend_num(dat[[v]], gv, tests$label[k], g_label, sub, plot, colors, theme)
    }
  })
  names(plots) <- tests$var

  if (length(plots) == 1L && !combine) {
    out <- plots[[1]]
    attr(out, "tests") <- tests
    return(out)
  }
  structure(plots, class = c(if (combine) "mcs_plot_grid", "mcs_plots"),
            ncol = as.integer(ncol %||% min(2L, length(plots))), tests = tests)
}

#' Subtítol: "p tendència = 0.004; R² = 0.04" i, a sota, la prova
#' @noRd
.trend_subtitle <- function(r, p_digits, language) {
  pt <- sub(" \\(\\)$", "", .p_subtitle(r$p, "", p_digits))
  pt <- sub("^p", .tr("p_trend", language), pt)
  r2 <- if (!is.na(r$r2)) paste0("; ", .tr("r2", language), " = ",
                                 formatC(r$r2, format = "f", digits = 2)) else ""
  paste0(pt, r2, if (!is.na(r$test_name)) paste0("\n", r$test_name))
}

#' Gràfic d'una variable numèrica per categories ordenades
#' @noRd
.plot_trend_num <- function(x, g, label, g_label, subtitle, plot, colors, theme) {
  df <- data.frame(x = as.numeric(x), g = g)
  df <- df[!is.na(df$x), , drop = FALSE]
  mn <- if (nrow(df)) stats::aggregate(x ~ g, data = df, FUN = mean) else df
  red <- "#C00000"
  gg <- ggplot2::ggplot(df, ggplot2::aes(x = .data$g, y = .data$x))
  if (plot == "points") {
    gg <- gg + ggplot2::geom_point(
      position = ggplot2::position_jitter(width = 0.15, height = 0, seed = 1),
      colour = "grey45", alpha = 0.5, size = 1.1)
  } else {
    base <- .mcs_colors(1L, colors)
    gg <- gg + ggplot2::geom_boxplot(fill = .mix(base, 0.35), colour = .mix(base, -0.35),
                                     width = 0.55, linewidth = 0.5, outlier.size = 1.2)
  }
  gg +
    ggplot2::geom_line(data = mn, ggplot2::aes(group = 1), colour = red, linewidth = 1.3) +
    ggplot2::geom_point(data = mn, colour = red, size = 2.6) +
    ggplot2::scale_x_discrete(labels = .grp_labels(x, g), drop = FALSE) +
    ggplot2::labs(title = label, subtitle = subtitle, x = g_label, y = NULL) +
    .mcs_gg_theme(theme)
}
