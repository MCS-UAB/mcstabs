# Paleta i paràmetres visuals dels temes disponibles --------------------------
.mcs_themes <- list(
  mcs = list(
    font       = "Arial",
    size       = 10,
    col_main   = "#1F3864",   # blau fosc: línies i capçalera
    col_header = "#FFFFFF",   # text de la capçalera
    col_band   = "#EEF2F8",   # fons dels títols de bloc
    col_grid   = "#BFC9D9",   # separació suau entre grups
    col_text   = "#000000"
  )
)

#' Valida el tema i, si no s'indica, agafa el de la sessió
#' @noRd
.check_theme <- function(theme) {
  theme <- theme %||% getOption("mcstabs.theme", "mcs")
  .match_opt(theme, "theme", names(.mcs_themes))
}

#' Fixa el tema visual per defecte de la sessió
#'
#' @param theme Nom del tema. De moment només `"mcs"`.
#' @return El tema anterior, de manera invisible.
#' @examples
#' set_mcs_theme("mcs")
#' @export
set_mcs_theme <- function(theme = "mcs") {
  theme <- .check_theme(theme)
  old <- getOption("mcstabs.theme", "mcs")
  options(mcstabs.theme = theme)
  invisible(old)
}

#' Aplica el tema a la taula descriptiva per blocs
#'
#' @param ft Objecte `flextable` amb columnes `label` i 1 o 3 columnes per grup.
#' @param theme Nom del tema.
#' @param kinds Tipus de cada fila del cos: "title", "subhdr", "var", "level".
#' @param n_grp Nombre de grups de columnes (Global + grups).
#' @param per_grp Columnes per grup: 3 (format ample) o 1 (compacte).
#' @param cat_block Files del bloc de categòriques (n (%) ocupa 2 cel·les).
#' @param p_col `TRUE` si la taula té una última columna de p-valors (Taula 2),
#'   o el nombre de columnes finals (2 a la taula de tendència: R² i p).
#' @noRd
.style_desc <- function(ft, theme, kinds, n_grp, per_grp = 3L, cat_block = integer(),
                        p_col = FALSE) {
  th <- .mcs_themes[[theme]]
  b_main <- officer::fp_border(color = th$col_main, width = 1.5)
  b_thin <- officer::fp_border(color = th$col_main, width = 0.75)
  b_grid <- officer::fp_border(color = th$col_grid, width = 0.5)
  n_col  <- 1L + per_grp * n_grp + as.integer(p_col)
  first_of_grp <- 2L + per_grp * (seq_len(n_grp) - 1L)

  i_title  <- which(kinds == "title")
  i_subhdr <- which(kinds == "subhdr")
  i_level  <- which(kinds == "level")

  ft <- ft |>
    flextable::font(fontname = th$font, part = "all") |>
    flextable::fontsize(size = th$size, part = "all") |>
    flextable::color(color = th$col_text, part = "body") |>
    flextable::border_remove() |>
    flextable::padding(padding.top = 2, padding.bottom = 2, part = "all") |>
    # Capçalera: un títol per grup (Global, grup 1...) que ocupa 3 columnes
    flextable::merge_h(part = "header") |>
    flextable::bg(bg = th$col_main, part = "header") |>
    flextable::color(color = th$col_header, part = "header") |>
    flextable::bold(part = "header") |>
    flextable::align(align = "center", part = "header") |>
    # Cos: etiquetes a l'esquerra, estadístics centrats
    flextable::align(j = 1, align = "left", part = "body") |>
    flextable::align(j = -1, align = "center", part = "body")

  # Títols de bloc: una sola cel·la a tota l'amplada, negreta, fons suau
  for (i in i_title) ft <- flextable::merge_at(ft, i = i, j = seq_len(n_col), part = "body")
  ft <- ft |>
    flextable::bold(i = i_title, part = "body") |>
    flextable::color(i = i_title, color = th$col_main, part = "body") |>
    flextable::bg(i = i_title, bg = th$col_band, part = "body") |>
    flextable::align(i = i_title, align = "left", part = "body")

  # Subcapçaleres de cada bloc: negreta, color del tema i línia fina a sota
  ft <- ft |>
    flextable::bold(i = i_subhdr, part = "body") |>
    flextable::color(i = i_subhdr, color = th$col_main, part = "body") |>
    flextable::hline(i = i_subhdr, border = b_thin, part = "body")

  # Bloc de categòriques: "n (%)" ocupa les dues últimes cel·les de cada grup
  for (i in cat_block) for (g in first_of_grp) {
    ft <- flextable::merge_at(ft, i = i, j = g + 1:2, part = "body")
  }

  # Categories amb sagnat
  if (length(i_level)) {
    ft <- flextable::padding(ft, i = i_level, j = 1, padding.left = 18, part = "body")
  }

  # Línies: a dalt i a baix de la taula, abans de cada bloc nou i separació
  # vertical suau entre grups de columnes
  ft <- ft |>
    flextable::hline_top(border = b_main, part = "header") |>
    flextable::hline_bottom(border = b_main, part = "header") |>
    flextable::hline_bottom(border = b_main, part = "body")
  sep <- setdiff(i_title, 1L) - 1L
  if (length(sep)) ft <- flextable::hline(ft, i = sep, border = b_thin, part = "body")
  if (n_grp > 1) {
    body_rows <- setdiff(seq_along(kinds), i_title)
    ft <- flextable::vline(ft, i = body_rows, j = first_of_grp[-1] - 1L,
                           border = b_grid, part = "body")
  }
  if (p_col) {
    body_rows <- setdiff(seq_along(kinds), i_title)
    ft <- flextable::vline(ft, i = body_rows, j = n_col - as.integer(p_col), border = b_grid, part = "body")
  }

  # Format compacte: estadístics apilats, centrats verticalment
  if (per_grp == 1L) ft <- flextable::valign(ft, valign = "center", part = "body")

  flextable::autofit(ft)
}

#' Amplada útil (polzades) d'un A4 amb marges de 2 cm
#' @noRd
.page_width <- function(orient = c("portrait", "landscape")) {
  orient <- match.arg(orient)
  c(portrait = 8.27, landscape = 11.69)[[orient]] - 2 * 0.79
}

#' Amplada total (polzades) d'un flextable
#' @noRd
.ft_width <- function(ft) sum(flextable::flextable_dim(ft)$widths)

#' Ajusta un flextable a l'amplada de la pàgina
#'
#' 1. Calcula l'amplada natural de cada columna amb la lletra `size`.
#'    Totes les columnes de grup tenen la mateixa amplada (la més gran).
#' 2. Limita la columna d'etiquetes a `max_label` polzades: les etiquetes
#'    llargues passen a ocupar dues o més línies.
#' 3. Si la taula encara és més ampla que `max_w`, estreny l'etiqueta fins a
#'    1.6 polzades i redueix proporcionalment les columnes de grup i la lletra
#'    (fins a un mínim de `min_size` pt).
#' 4. Fixa les amplades perquè Word i el visor de RStudio les respectin.
#' @noRd
.fit_page <- function(ft, max_w, size = 10, max_label = 2.4, min_size = 7) {
  ft <- flextable::fontsize(ft, size = size, part = "all")
  ft <- flextable::autofit(ft)
  w  <- .equal_group_widths(ft, flextable::dim_pretty(ft)$widths)
  # L'etiqueta no ocupa mai més d'un 30% de l'amplada disponible
  max_label <- min(max_label, max(1.4, 0.3 * max_w))
  w[1] <- min(w[1], max_label)
  if (sum(w) > max_w) {
    # Primer s'estreny l'etiqueta (fins a 1.6 polzades) i després, si cal,
    # es redueixen proporcionalment les columnes de grup i la lletra. Les
    # altres columnes (p. ex. la del p-valor) mantenen la seva amplada.
    w[1] <- min(w[1], max(min(1.6, max_label), max_w - sum(w[-1])))
    grp  <- grepl("^g\\d+_", ft$col_keys)
    fix  <- sum(w[!grp]) - w[1]
    f    <- (max_w - w[1] - fix) / sum(w[grp])
    if (f < 1) {
      w[grp] <- w[grp] * f
      ft <- flextable::fontsize(ft, size = round(size * max(f, min_size / size), 1), part = "all")
    }
  }
  ft <- flextable::width(ft, j = seq_along(w), width = w)
  flextable::set_table_properties(ft, layout = "fixed")
}

#' Amplada natural (polzades) que tindria la taula amb la columna
#' d'etiquetes limitada
#' @noRd
.natural_width <- function(ft, size, max_label = 2.4) {
  w <- flextable::dim_pretty(flextable::fontsize(ft, size = size, part = "all"))$widths
  w <- .equal_group_widths(ft, w)
  w[1] <- min(w[1], max_label)
  sum(w)
}

#' Iguala l'amplada de les columnes equivalents de cada grup
#'
#' Les columnes es diuen `g<grup>_<posició>`: totes les de la mateixa posició
#' (p. ex. la "n" de cada grup) prenen l'amplada més gran.
#' @noRd
.equal_group_widths <- function(ft, w) {
  pos <- sub("^g\\d+_", "", ft$col_keys)
  is_grp <- grepl("^g\\d+_", ft$col_keys)
  for (p in unique(pos[is_grp])) {
    k <- is_grp & pos == p
    w[k] <- max(w[k])
  }
  # Les cel·les "n (%)" de les categòriques ocupen 2 columnes fusionades
  # (g*_2 + g*_3) i autofit no les té en compte: cal que hi càpiguen.
  k2 <- which(grepl("^g\\d+_2$", ft$col_keys))
  k3 <- which(grepl("^g\\d+_3$", ft$col_keys))
  if (length(k2) && length(k2) == length(k3)) {
    df <- ft$body$dataset
    txt <- unlist(lapply(seq_along(k2), function(i) {
      a <- df[[ft$col_keys[k2[i]]]]; b <- df[[ft$col_keys[k3[i]]]]
      a[nzchar(a) & !nzchar(b)]
    }))
    if (length(txt)) {
      need <- .text_width(ft, txt)
      short <- need - (w[k2] + w[k3])
      if (any(short > 0)) w[k3] <- w[k3] + max(short)
    }
  }
  w
}

#' Amplada (polzades, amb marges de cel·la) del text més llarg de `txt`,
#' amb la lletra i la mida del cos de `ft`
#' @noRd
.text_width <- function(ft, txt) {
  fam  <- ft$body$styles$text$font.family$data[1, 1]
  size <- ft$body$styles$text$font.size$data[1, 1]
  tmp <- flextable::flextable(data.frame(x = unique(txt), stringsAsFactors = FALSE))
  tmp <- flextable::font(tmp, fontname = fam, part = "all")
  tmp <- flextable::fontsize(tmp, size = size, part = "all")
  tmp <- flextable::padding(tmp, padding.top = 2, padding.bottom = 2, part = "all")
  max(flextable::dim_pretty(tmp, part = "body")$widths)
}

#' Amplada de text (polzades) quan es fa Knit d'un Rmd a Word o PDF
#'
#' Retorna `NULL` si no s'està generant un document Word/PDF (pantalla, HTML).
#' L'amplada per defecte (6.3 polzades = A4 o Letter amb marges de 2.5 cm)
#' es pot canviar amb `options(mcstabs.page_width = ...)`, p. ex. 9.2 per a
#' una pàgina A4 horitzontal.
#' @noRd
.knit_width <- function() {
  if (!isTRUE(getOption("knitr.in.progress"))) return(NULL)
  to <- knitr::opts_knit$get("rmarkdown.pandoc.to")
  if (is.null(to) || !to %in% c("docx", "latex", "beamer", "odt")) return(NULL)
  getOption("mcstabs.page_width", 6.3)
}
