#' Calcula les files de les taules per blocs (Taula 1 i Taula 2)
#'
#' Cada fila és una llista amb `kind` ("title", "subhdr", "var", "level"),
#' `label`, `var` (nom de la columna, només a les files "var") i `cells`
#' (3 cel·les d'estadístics per grup de columnes).
#'
#' @param dat `data.frame` de treball.
#' @param vinfo Resultat de `.resolve_vars()`.
#' @param types Resultat de `.detect_types()`.
#' @param cols Llista amb les files de `dat` de cada grup de columnes.
#' @noRd
.desc_rows <- function(dat, vinfo, types, cols, digits, language) {
  n_grp <- length(cols)
  # 4. Funcions de format -----------------------------------------------------
  fmt  <- function(x) ifelse(is.na(x), "-", formatC(x, format = "f", digits = digits))
  st_n <- function(x) as.character(sum(!is.na(x)))
  st_mean_sd <- function(x) {
    x <- x[!is.na(x)]
    if (!length(x)) return("-")
    paste0(fmt(mean(x)), " \u00b1 ", fmt(if (length(x) > 1) stats::sd(x) else NA))
  }
  st_med_iqr <- function(x) {
    x <- x[!is.na(x)]
    if (!length(x)) return("-")
    q <- stats::quantile(x, c(0.5, 0.25, 0.75), names = FALSE)
    paste0(fmt(q[1]), " [", fmt(q[2]), "; ", fmt(q[3]), "]")
  }
  st_min_max <- function(x) {
    x <- x[!is.na(x)]
    if (!length(x)) return("-")
    paste0("[", fmt(min(x)), "; ", fmt(max(x)), "]")
  }

  # 5. Construcció de les files -----------------------------------------------
  # Cada fila: tipus ("title", "subhdr", "var", "level"), etiqueta i
  # 3 cel·les d'estadístics per grup de columnes.
  rows <- list()
  add_row <- function(kind, label, cells, var = NA_character_) {
    rows[[length(rows) + 1L]] <<- list(kind = kind, label = label, cells = cells, var = var)
  }
  rep_grp <- function(v3) rep(v3, n_grp)            # repeteix 3 cel·les per grup

  blocks <- list(
    list(type = "continuous",  title = "blk_cont", central = "mean_sd",    f = st_mean_sd),
    list(type = "discrete",    title = "blk_disc", central = "median_iqr", f = st_med_iqr),
    list(type = "skewed",      title = "blk_skew", central = "median_iqr", f = st_med_iqr),
    list(type = "categorical", title = "blk_cat",  central = NULL,         f = NULL)
  )

  for (b in blocks) {
    vb <- vinfo$var[types[vinfo$var] == b$type]     # ordre de vars dins el bloc
    if (!length(vb)) next                           # blocs buits: no surten
    add_row("title", .tr(b$title, language), rep_grp(rep("", 3)))

    if (b$type != "categorical") {
      add_row("subhdr", .tr("variable", language),
              rep_grp(c(.tr("n", language), .tr(b$central, language), .tr("min_max", language))))
      for (v in vb) {
        x <- dat[[v]]
        cells <- unlist(lapply(cols, function(ix) {
          c(st_n(x[ix]), b$f(x[ix]), st_min_max(x[ix]))
        }), use.names = FALSE)
        add_row("var", vinfo$label[vinfo$var == v], cells, var = v)
      }
    } else {
      add_row("subhdr", .tr("variable", language),
              rep_grp(c(.tr("n", language), .tr("n_pct", language), "")))
      for (v in vb) {
        x <- dat[[v]]
        x <- if (is.factor(x)) droplevels(x, exclude = NULL) else factor(x)
        x <- factor(x, levels = levels(x)[!is.na(levels(x))])
        # Fila de la variable: només la n vàlida
        add_row("var", vinfo$label[vinfo$var == v],
                unlist(lapply(cols, function(ix) c(st_n(x[ix]), "", "")), use.names = FALSE),
                var = v)
        # Una fila (amb sagnat) per categoria: n (%) sobre els vàlids
        for (l in levels(x)) {
          cells <- unlist(lapply(cols, function(ix) {
            nv <- sum(!is.na(x[ix])); k <- sum(x[ix] == l, na.rm = TRUE)
            c("", if (nv == 0) "-" else paste0(k, " (", fmt(100 * k / nv), "%)"), "")
          }), use.names = FALSE)
          add_row("level", l, cells)
        }
      }
    }
  }

  rows
}
