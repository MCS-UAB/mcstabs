#' Calcula les files de les taules descriptives (Taula 1, Taula 2 i tendència)
#'
#' Cada fila és una llista amb `kind` ("var", "stat", "level"), `label`,
#' `var` (nom de la columna, només a les files "var") i `cells` (una cel·la
#' per grup de columnes).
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
  # Les variables surten en l'ordre de `vars`. Cada variable té una fila amb
  # el nom ("var") i, a sota, files amb sagnat: els estadístics ("stat") o,
  # a les categòriques, la n i una fila per categoria ("level"). Cada fila
  # té una cel·la per grup de columnes.
  rows <- list()
  add_row <- function(kind, label, cells, var = NA_character_) {
    rows[[length(rows) + 1L]] <<- list(kind = kind, label = label, cells = cells, var = var)
  }
  per_col <- function(f) vapply(cols, f, character(1), USE.NAMES = FALSE)
  empty   <- rep("", n_grp)

  for (v in vinfo$var) {
    x   <- dat[[v]]
    typ <- types[[v]]
    add_row("var", vinfo$label[vinfo$var == v], empty, var = v)

    if (typ != "categorical") {
      central <- if (typ == "continuous") "mean_sd" else "median_iqr"
      f <- if (typ == "continuous") st_mean_sd else st_med_iqr
      add_row("stat", .tr("n", language), per_col(function(ix) st_n(x[ix])))
      add_row("stat", .tr(central, language), per_col(function(ix) f(x[ix])))
      add_row("stat", .tr("min_max", language), per_col(function(ix) st_min_max(x[ix])))
    } else {
      x <- if (is.factor(x)) droplevels(x, exclude = NULL) else factor(x)
      x <- factor(x, levels = levels(x)[!is.na(levels(x))])
      add_row("stat", .tr("n", language), per_col(function(ix) st_n(x[ix])))
      # Una fila per categoria: n (%) sobre els vàlids
      for (l in levels(x)) {
        add_row("level", l, per_col(function(ix) {
          nv <- sum(!is.na(x[ix])); k <- sum(x[ix] == l, na.rm = TRUE)
          if (nv == 0) "-" else paste0(k, " (", fmt(100 * k / nv), "%)")
        }))
      }
    }
  }

  rows
}
