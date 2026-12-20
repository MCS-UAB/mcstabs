#' Resol les variables i les seves etiquetes
#'
#' Accepta un vector com `c("age" = "Edat (anys)", "sex")`: si l'element té
#' nom, el nom és la columna i el valor l'etiqueta; si no en té, el valor és
#' la columna i l'etiqueta surt de l'atribut `label` o, si no n'hi ha, del
#' nom de la columna.
#'
#' @return `data.frame` amb columnes `var` i `label`.
#' @noRd
.resolve_vars <- function(data, vars, group = NULL, call = rlang::caller_env()) {
  if (is.null(vars)) vars <- setdiff(names(data), group)
  vars <- stats::setNames(as.character(vars), names(vars))
  nms <- names(vars) %||% rep("", length(vars))
  nms[is.na(nms)] <- ""
  col <- ifelse(nzchar(nms), nms, vars)

  missing_cols <- setdiff(col, names(data))
  if (length(missing_cols)) {
    cli::cli_abort("Aquestes variables no s\u00f3n a {.arg data}: {.val {vec_i(missing_cols)}}.", call = call)
  }
  if (anyDuplicated(col)) {
    cli::cli_abort("Hi ha variables repetides a {.arg vars}: {.val {vec_i(unique(col[duplicated(col)]))}}.", call = call)
  }

  lab <- vapply(seq_along(col), function(k) {
    if (nzchar(nms[k])) return(vars[[k]])
    attr(data[[col[k]]], "label", exact = TRUE) %||% col[k]
  }, character(1))

  data.frame(var = col, label = lab, stringsAsFactors = FALSE)
}

#' Detecta el tipus de cada variable
#'
#' Factor, caràcter, lògica o numèrica amb només 2 valors diferents (p. ex.
#' 0/1) = `"categorical"`; numèrica amb 3 a 10 valors diferents =
#' `"discrete"`; resta de numèriques = `"continuous"`.
#' Els tipus indicats a `type` tenen prioritat.
#'
#' @return Vector amb nom (columna = tipus).
#' @noRd
.detect_types <- function(data, vars, type = NULL, call = rlang::caller_env()) {
  valid <- c("continuous", "discrete", "skewed", "categorical")

  # Valors infinits (Inf o -Inf): solen ser un error de les dades
  has_inf <- vars[vapply(vars, function(v) is.numeric(data[[v]]) && any(is.infinite(data[[v]])), logical(1))]
  if (length(has_inf)) {
    un <- length(has_inf) == 1L
    cli::cli_abort(c(paste("{.val {vec_i(has_inf)}}", if (un) "t\u00e9" else "tenen",
                           "valors infinits ({.code Inf} o {.code -Inf})."),
                     "i" = paste0("Revisa", if (un) "-la" else "-les",
                                  " (p. ex. una divisi\u00f3 per zero) i, si cal, converteix-los en {.code NA}: {.code x[is.infinite(x)] <- NA}.")),
                   call = call)
  }

  auto <- vapply(vars, function(v) {
    x <- data[[v]]
    if (is.factor(x) || is.character(x) || is.logical(x)) return("categorical")
    if (is.numeric(x)) {
      nu <- length(unique(stats::na.omit(x)))
      if (nu == 0L) return("continuous")             # tota NA: es mostra amb "-"
      if (nu == 2L) return("categorical")
      if (nu <= 10) return("discrete")
      return("continuous")
    }
    cli::cli_abort("No s\u00e9 com resumir {.var {v}} (classe {.cls {class(x)}}).", call = call)
  }, character(1))

  if (!is.null(type)) {
    if (is.null(names(type)) || any(!nzchar(names(type)))) {
      cli::cli_abort("{.arg type} ha de ser un vector amb noms, p. ex. {.code c(age = \"skewed\")}.", call = call)
    }
    bad_t <- setdiff(type, valid)
    if (length(bad_t)) cli::cli_abort("Tipus no v\u00e0lid: {.val {vec_i(bad_t)}}. Opcions: {.val {vec_o(valid)}}.", call = call)
    bad_v <- setdiff(names(type), vars)
    if (length(bad_v)) cli::cli_abort("{.arg type} inclou variables que no s\u00f3n a {.arg vars}: {.val {vec_i(bad_v)}}.", call = call)
    num_needed <- names(type)[type != "categorical"]
    not_num <- num_needed[!vapply(data[num_needed], is.numeric, logical(1))]
    if (length(not_num)) cli::cli_abort("{.val {vec_i(not_num)}} no {?\u00e9s/s\u00f3n} num\u00e8ric{?a/s} i no es pot resumir com a cont\u00ednua o discreta.", call = call)
    auto[names(type)] <- type
  }
  auto
}

#' Llistes en català als missatges: "a, b i c" (vec_i) o "a, b o c" (vec_o)
#' @noRd
vec_i <- function(x) cli::cli_vec(x, list("vec-sep2" = " i ", "vec-last" = " i "))
#' @noRd
vec_o <- function(x) cli::cli_vec(x, list("vec-sep2" = " o ", "vec-last" = " o "))

#' Comprova que un argument és una de les opcions permeses (missatge en
#' català). Si `choices` és `NULL`, es prenen del valor per defecte de
#' l'argument a la funció que la crida; si `x` és aquest valor per defecte
#' (tot el vector), es retorna la primera opció.
#' @noRd
.match_opt <- function(x, arg, choices = NULL, call = rlang::caller_env()) {
  if (is.null(choices)) {
    choices <- eval(formals(sys.function(sys.parent()))[[arg]])
    if (identical(x, choices)) return(choices[[1]])
  }
  if (!is.character(x) || length(x) != 1L || is.na(x) || !x %in% choices) {
    got <- if (is.character(x) && length(x) == 1L) x else deparse(x)[1]
    cli::cli_abort("{.arg {arg}} ha de ser {.val {vec_o(choices)}}, no {.val {vec_i(got)}}.",
                   call = call)
  }
  x
}
