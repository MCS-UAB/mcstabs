#' Obre el manual d'una funció de mcstabs
#'
#' Obre el manual en PDF (o Word) que s'instal·la amb el paquet.
#'
#' @param fun Nom de la funció, p. ex. `"tab_desc"`, o `"publicar"` per a la guia
#'   de GitHub (penjar i instal·lar el paquet).
#' @param format `"pdf"` (per defecte) o `"docx"` (Word).
#' @return La ruta del fitxer, de manera invisible.
#' @examples
#' \dontrun{
#' mcs_manual("tab_desc")
#' mcs_manual("tab_desc", format = "docx")
#' mcs_manual("tab_indep")
#' mcs_manual("tab_paired")
#' mcs_manual("tab_trend")
#' mcs_manual("tab_cor")
#' mcs_manual("plot_indep")
#' mcs_manual("plot_paired")
#' mcs_manual("plot_cor")
#' mcs_manual("plot_trend")
#' mcs_manual("publicar")  # guia per penjar el paquet a GitHub i instal·lar-lo
#' }
#' @export
mcs_manual <- function(fun = "tab_desc", format = c("pdf", "docx")) {
  format <- .match_opt(format, "format")
  file <- system.file("manuals", paste0("manual_", fun, ".", format), package = "mcstabs")
  if (!nzchar(file)) {
    disp <- sub("^manual_(.*)\\.pdf$", "\\1",
                list.files(system.file("manuals", package = "mcstabs"), pattern = "\\.pdf$"))
    cli::cli_abort("No hi ha manual per a {.val {vec_i(fun)}}. Manuals disponibles: {.val {vec_o(disp)}}.")
  }
  utils::browseURL(file)
  invisible(file)
}
