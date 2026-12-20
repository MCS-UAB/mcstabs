#' Gràfic de grups independents
#'
#' Fa un gràfic per a cada variable de `vars`, amb els grups de `group` a
#' l'eix horitzontal. És la parella gràfica de [tab_indep()]: fa servir les
#' mateixes variables, els mateixos tipus i la mateixa prova per al p-valor.
#'
#' **Quin gràfic surt**
#'
#' | Tipus de variable | Gràfic |
#' |-------------------|--------|
#' | Numèrica (`continuous`, `discrete`, `skewed`) | Boxplot per grup (o barres o violí, amb `plot`) |
#' | `categorical` | Una barra per grup amb el % de cada categoria |
#'
#' * **Boxplot**: la línia del mig és la mediana, la caixa va del primer al
#'   tercer quartil (Q1-Q3) i les línies arriben fins al valor més extrem
#'   que no s'allunya més d'1.5 vegades l'amplada de la caixa. Els punts
#'   que queden més enllà es dibuixen sols.
#' * Cada grup té el seu color. Sota el nom de cada grup surt el nombre de
#'   dades vàlides (n) de la variable, i sota l'eix, el nom de la variable
#'   de grup.
#' * Les barres de les categòriques porten escrit el % de cada categoria
#'   dins del grup.
#' * **p-valor**: a dalt, amb la prova que hi hauria a [tab_indep()]
#'   (t / ANOVA de Welch, U de Mann-Whitney / Kruskal-Wallis, khi quadrat o
#'   Fisher).
#'
#' @inheritParams tab_indep
#' @param group Nom (text) de la variable de grup. Obligatori. Es pot donar
#'   amb el nom que es veurà a l'eix, p. ex. `c("ecog_g" = "ECOG")`. Les
#'   observacions amb el grup mancant s'exclouen (amb avís).
#' @param plot Gràfic de les variables numèriques: `"box"` (boxplot, per
#'   defecte), `"bar"` (barra amb la mitjana i línia amb ± 1 desviació
#'   estàndard) o `"violin"` (violí, amb un boxplot estret a dins).
#' @param points Si és `TRUE`, es dibuixa cada dada com un punt a sobre del
#'   gràfic de les numèriques. Per defecte `FALSE`.
#' @param position Barres de les categòriques: `"stack"` (una barra per grup
#'   que arriba al 100%, dividida per categories, per defecte) o `"dodge"`
#'   (una barra per categoria, una al costat de l'altra, dins de cada grup).
#' @param digits Decimals dels % escrits a les barres de les categòriques.
#'   Per defecte 1.
#' @param colors Colors dels grups (numèriques) i de les categories
#'   (categòriques), p. ex. `c("#4472C4", "#ED7D31")`. Per defecte `NULL`
#'   (colors del tema: blau, taronja, verd, groc...).
#' @param p Si és `TRUE` (per defecte), surt el p-valor a dalt del gràfic.
#' @param combine Si és `FALSE` (per defecte), surt un gràfic separat per a
#'   cada variable. Si és `TRUE`, tots els gràfics s'ajunten en una sola
#'   figura en forma de quadrícula.
#' @param ncol Nombre de columnes de la quadrícula quan `combine = TRUE`. Per
#'   defecte `NULL` (2 columnes, o 1 si només hi ha una variable).
#'
#' @return Si hi ha una sola variable, un gràfic `ggplot` (es pot retocar
#'   amb `+`). Si n'hi ha diverses, una llista de gràfics `ggplot` amb el nom
#'   de cada variable, que en fer Knit surten un darrere l'altre (o en una
#'   sola figura si `combine = TRUE`). L'atribut `"tests"` té la prova i el
#'   p-valor exacte de cada variable.
#'
#' @seealso [tab_indep()], [mcs_manual()]
#'
#' @examples
#' if (requireNamespace("survival", quietly = TRUE)) {
#'   d <- survival::lung
#'   d$sex <- factor(d$sex, levels = 1:2, labels = c("Home", "Dona"))
#'   d$status <- factor(d$status, levels = 1:2, labels = c("Censurat", "Mort"))
#'
#'   plot_indep(d, vars = c("age" = "Edat (anys)"), group = "sex")
#'   plot_indep(d,
#'     vars    = c("age" = "Edat (anys)", "status" = "Estat"),
#'     group   = "sex",
#'     combine = TRUE
#'   )
#' }
#' @export
plot_indep <- function(data,
                       vars = NULL,
                       group,
                       type = NULL,
                       test = NULL,
                       plot = c("box", "bar", "violin"),
                       points = FALSE,
                       position = c("stack", "dodge"),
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
  if (missing(group) || is.null(group)) {
    cli::cli_abort("Cal indicar {.arg group}: la variable que separa els grups.")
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
  if (!is.numeric(digits) || length(digits) != 1L || digits < 0) {
    cli::cli_abort("{.arg digits} ha de ser un nombre enter no negatiu.")
  }
  if (!is.null(colors)) {
    ok <- is.character(colors) && length(colors) > 0 &&
      all(vapply(colors, function(z) !inherits(try(grDevices::col2rgb(z), silent = TRUE),
                                                  "try-error"), logical(1)))
    if (!ok) cli::cli_abort("{.arg colors} ha de ser un vector de colors, p. ex. {.code c(\"#4472C4\", \"#ED7D31\")}.")
  }
  for (a in c("points", "p", "combine")) {
    v <- get(a)
    if (!is.logical(v) || length(v) != 1L || is.na(v)) {
      cli::cli_abort("{.arg {a}} ha de ser {.code TRUE} o {.code FALSE}.")
    }
  }
  if (!is.numeric(p_digits) || length(p_digits) != 1L || p_digits < 1) {
    cli::cli_abort("{.arg p_digits} ha de ser un nombre enter positiu.")
  }
  if (!is.null(ncol) && (!is.numeric(ncol) || length(ncol) != 1L || ncol < 1)) {
    cli::cli_abort("{.arg ncol} ha de ser un nombre enter positiu.")
  }
  plot <- .match_opt(plot, "plot")
  position <- .match_opt(position, "position")
  p_digits <- as.integer(p_digits)
  language <- .check_language(language)
  theme    <- .check_theme(theme)

  # 2. Variables, etiquetes, tipus i proves forçades ---------------------------
  vinfo <- .resolve_vars(data, vars, group)
  if (group %in% vinfo$var) {
    cli::cli_abort("La variable de grup {.var {group}} no pot ser tamb\u00e9 a {.arg vars}.")
  }
  types  <- .detect_types(data, vinfo$var, type)
  method <- .check_test(test, types)

  # 3. Dades de treball -------------------------------------------------------
  dat <- as.data.frame(data)[, c(vinfo$var, group), drop = FALSE]
  n_na <- sum(is.na(dat[[group]]))
  if (n_na > 0) {
    cli::cli_warn("S'exclouen {n_na} observaci{?\u00f3/ons} amb {.var {group}} mancant.")
    dat <- dat[!is.na(dat[[group]]), , drop = FALSE]
  }
  dat[[group]] <- droplevels(as.factor(dat[[group]]))
  if (nlevels(dat[[group]]) < 2L) {
    cli::cli_abort("{.var {group}} ha de tenir com a m\u00ednim 2 grups (en t\u00e9 {nlevels(dat[[group]])}).")
  }
  g_label <- g_label %||% attr(data[[group]], "label", exact = TRUE) %||% group

  # 4. Un gràfic per variable -------------------------------------------------
  tests <- data.frame(var = vinfo$var, label = vinfo$label, type = unname(types),
                      test_name = NA_character_, p = NA_real_, stringsAsFactors = FALSE)
  plots <- lapply(seq_len(nrow(vinfo)), function(k) {
    v <- vinfo$var[k]
    x <- dat[[v]]
    r <- .indep_test(x, dat[[group]], types[[v]], method[[v]])
    tests$p[k] <<- r$p
    tests$test_name[k] <<- if (is.na(r$test)) NA_character_ else .tr(r$test, language)
    sub <- if (p) .p_subtitle(r$p, tests$test_name[k], p_digits) else NULL
    if (all(is.na(x))) return(.plot_empty(vinfo$label[k], "no_data_na", language, theme))
    if (types[[v]] == "categorical") {
      .plot_cat(x, dat[[group]], vinfo$label[k], g_label, sub, position, digits, colors, theme)
    } else {
      .plot_num(x, dat[[group]], vinfo$label[k], g_label, sub, plot, points, colors, theme)
    }
  })
  names(plots) <- vinfo$var

  if (length(plots) == 1L && !combine) {
    out <- plots[[1]]
    attr(out, "tests") <- tests
    return(out)
  }
  structure(plots, class = c(if (combine) "mcs_plot_grid", "mcs_plots"),
            ncol = as.integer(ncol %||% min(2L, length(plots))), tests = tests)
}

#' Text del p-valor per al subtítol: "p = 0.012 (t de Welch)"
#' @noRd
.p_subtitle <- function(p, test_name, digits) {
  if (is.na(p)) return("p = -")
  txt <- .fmt_p(p, digits)
  txt <- if (startsWith(txt, "<")) paste0("p ", sub("<", "< ", txt)) else paste0("p = ", txt)
  # "model mixt (interacció ...)" -> "model mixt, interacció ...": un sol parèntesi
  test_name <- sub("\\s*\\((.*)\\)$", ", \\1", test_name)
  paste0(txt, " (", test_name, ")")
}

#' Etiquetes de l'eix X: nom del grup i, a sota, n vàlida
#' @noRd
.grp_labels <- function(x, g) {
  n <- tapply(!is.na(x), g, sum)
  n[is.na(n)] <- 0L
  stats::setNames(paste0(levels(g), "\n(n = ", n, ")"), levels(g))
}

#' Tema ggplot de mcstabs
#' @noRd
.mcs_gg_theme <- function(theme) {
  th <- .mcs_themes[[theme]]
  # "sans" és Arial a Windows i Helvetica (equivalent) a Mac i en PDF
  ggplot2::theme_classic(base_size = th$size + 1, base_family = "sans") +
    ggplot2::theme(
      plot.title       = ggplot2::element_text(face = "bold", colour = th$col_main),
      plot.subtitle    = ggplot2::element_text(size = th$size, colour = th$col_text),
      plot.title.position = "plot",
      axis.line        = ggplot2::element_line(colour = th$col_main, linewidth = 0.4),
      axis.ticks       = ggplot2::element_line(colour = th$col_main, linewidth = 0.4),
      axis.text        = ggplot2::element_text(colour = th$col_text),
      axis.title.x     = ggplot2::element_text(face = "bold", colour = th$col_main,
                                               margin = ggplot2::margin(t = 4)),
      panel.grid.major.y = ggplot2::element_line(colour = th$col_band, linewidth = 0.4),
      legend.position  = "right",
      legend.title     = ggplot2::element_blank()
    )
}

#' Gràfic buit amb un missatge, quan no hi ha dades per dibuixar
#'
#' Mostra el títol de la variable i, al mig, "No es pot fer el gràfic: <motiu>".
#' A més, avisa a la consola (en català), perquè no passi desapercebut.
#' @noRd
.plot_empty <- function(label, reason, language, theme) {
  th  <- .mcs_themes[[theme]]
  txt <- paste0(.tr("no_plot", language), ":\n", .tr(reason, language), ".")
  cli::cli_warn("No es pot fer el gr\u00e0fic de {.val {label}}: {(.tr(reason, 'ca'))}.")
  ggplot2::ggplot() +
    ggplot2::annotate("text", x = 0, y = 0, label = txt, colour = th$col_text,
                      size = th$size / ggplot2::.pt * 1.1, family = "sans", lineheight = 1.1) +
    ggplot2::labs(title = label) +
    ggplot2::theme_void(base_family = "sans") +
    ggplot2::theme(plot.title = ggplot2::element_text(face = "bold", colour = th$col_main,
                                                      size = th$size + 1),
                   plot.title.position = "plot",
                   plot.margin = ggplot2::margin(8, 8, 8, 8))
}

#' Paleta de colors del tema (es repeteix si hi ha més grups que colors)
#' @noRd
.mcs_colors <- function(n, colors = NULL) {
  pal <- colors %||% c("#4472C4", "#ED7D31", "#70AD47", "#FFC000", "#7E57C2",
                       "#26A69A", "#E15759", "#8D6E63")
  rep_len(pal, n)
}

#' Barreja un color amb blanc (t = 0: igual; t = 1: blanc) o negre (t < 0)
#' @noRd
.mix <- function(col, t) {
  m <- grDevices::col2rgb(col) / 255
  m <- if (t >= 0) m + (1 - m) * t else m * (1 + t)
  grDevices::rgb(m[1, ], m[2, ], m[3, ])
}

#' Gràfic d'una variable numèrica per grups
#' @noRd
.plot_num <- function(x, g, label, g_label, subtitle, plot, points, colors, theme) {
  base  <- .mcs_colors(nlevels(g), colors)
  fills <- stats::setNames(.mix(base, 0.35), levels(g))
  lines <- stats::setNames(.mix(base, -0.35), levels(g))
  df <- data.frame(x = x, g = g)
  df <- df[!is.na(df$x), , drop = FALSE]
  gg <- ggplot2::ggplot(df, ggplot2::aes(x = .data$g, y = .data$x,
                                         fill = .data$g, colour = .data$g)) +
    ggplot2::scale_x_discrete(labels = .grp_labels(x, g), drop = FALSE) +
    ggplot2::scale_fill_manual(values = fills, drop = FALSE, guide = "none") +
    ggplot2::scale_colour_manual(values = lines, drop = FALSE, guide = "none")

  if (plot == "box") {
    gg <- gg + ggplot2::geom_boxplot(width = 0.55, linewidth = 0.5,
                                     outlier.shape = if (points) NA else 19,
                                     outlier.size = 1.3)
  } else if (plot == "violin") {
    gg <- gg +
      ggplot2::geom_violin(linewidth = 0.5, alpha = 0.85) +
      ggplot2::geom_boxplot(fill = "white", width = 0.12, linewidth = 0.4,
                            outlier.shape = NA)
  } else {
    s <- do.call(rbind, lapply(split(df$x, df$g), function(z) {
      data.frame(m = if (length(z)) mean(z) else NA_real_,
                 s = if (length(z) > 1) stats::sd(z) else NA_real_)
    }))
    s$g <- factor(rownames(s), levels = levels(g))
    gg <- gg +
      ggplot2::geom_col(data = s, ggplot2::aes(x = .data$g, y = .data$m),
                        width = 0.55, linewidth = 0.5) +
      ggplot2::geom_errorbar(data = s, ggplot2::aes(x = .data$g, ymin = .data$m - .data$s,
                                                    ymax = .data$m + .data$s),
                             inherit.aes = FALSE, width = 0.2,
                             colour = lines[as.character(s$g)], linewidth = 0.5)
  }
  if (points) {
    gg <- gg + ggplot2::geom_point(position = ggplot2::position_jitter(width = 0.12, height = 0,
                                                                       seed = 1),
                                   alpha = 0.55, size = 1.1, show.legend = FALSE)
  }
  gg + ggplot2::labs(title = label, subtitle = subtitle, x = g_label, y = NULL) +
    .mcs_gg_theme(theme)
}

#' Gràfic d'una variable categòrica per grups (% dins de cada grup)
#' @noRd
.plot_cat <- function(x, g, label, g_label, subtitle, position, digits, colors, theme) {
  x <- as.factor(x)
  tab <- table(x, g)
  pct <- sweep(tab, 2, pmax(colSums(tab), 1), "/") * 100
  df <- as.data.frame(pct, stringsAsFactors = FALSE)
  names(df) <- c("cat", "g", "pct")
  df$cat <- factor(df$cat, levels = levels(x))
  df$g   <- factor(df$g, levels = levels(g))
  df$txt <- ifelse(df$pct > 0, paste0(formatC(df$pct, format = "f", digits = digits), "%"), "")
  cols <- stats::setNames(.mcs_colors(nlevels(x), colors), levels(x))
  stack <- position == "stack"
  # Amb barres apilades, la primera categoria queda a sota
  pos <- if (stack) ggplot2::position_stack(reverse = TRUE)
         else ggplot2::position_dodge(width = 0.85)
  pos_txt <- if (stack) ggplot2::position_stack(vjust = 0.5, reverse = TRUE)
             else ggplot2::position_dodge(width = 0.85)
  size_txt <- (.mcs_themes[[theme]]$size - 2) / ggplot2::.pt
  ggplot2::ggplot(df, ggplot2::aes(x = .data$g, y = .data$pct, fill = .data$cat)) +
    ggplot2::geom_col(position = pos, width = if (stack) 0.8 else 0.85,
                      colour = "white", linewidth = 0.4) +
    ggplot2::geom_text(ggplot2::aes(label = .data$txt, group = .data$cat),
                       position = pos_txt, vjust = if (stack) 0.5 else -0.4,
                       colour = "black",
                       size = size_txt, family = "sans") +
    ggplot2::scale_fill_manual(values = cols, drop = FALSE) +
    ggplot2::scale_x_discrete(labels = .grp_labels(x, g), drop = FALSE) +
    ggplot2::scale_y_continuous(limits = c(0, if (stack) 100.01 else NA),
                                labels = function(b) paste0(b, "%"),
                                expand = ggplot2::expansion(mult = c(0, if (stack) 0.03 else 0.1))) +
    ggplot2::labs(title = label, subtitle = subtitle, x = g_label, y = NULL) +
    .mcs_gg_theme(theme) +
    # Llegenda a sota: les barres tenen tota l'amplada del gràfic
    ggplot2::theme(legend.position = "bottom",
                   legend.key.size = ggplot2::unit(0.4, "cm"),
                   legend.margin = ggplot2::margin(t = -4))
}

#' Mostra els gràfics de mcstabs un darrere l'altre
#'
#' @param x Llista de gràfics creada amb [plot_indep()].
#' @param ... No es fa servir.
#' @return `x`, de manera invisible.
#' @export
print.mcs_plots <- function(x, ...) {
  for (g in unclass(x)) print(g)
  invisible(x)
}

#' @rdname print.mcs_plots
#' @export
print.mcs_plot_grid <- function(x, ...) {
  plots <- unclass(x)
  nc <- attr(x, "ncol") %||% 2L
  nc <- min(nc, length(plots))
  nr <- ceiling(length(plots) / nc)
  grid::grid.newpage()
  grid::pushViewport(grid::viewport(layout = grid::grid.layout(nr, nc)))
  for (k in seq_along(plots)) {
    print(plots[[k]], vp = grid::viewport(layout.pos.row = (k - 1L) %/% nc + 1L,
                                          layout.pos.col = (k - 1L) %% nc + 1L))
  }
  grid::upViewport()
  invisible(x)
}
