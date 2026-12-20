test_that("export_word desa taules, gràfics i llistes", {
  skip_if_not_installed("survival")
  skip_if_not_installed("xml2")
  d <- survival::lung
  d$sex <- factor(d$sex, levels = 1:2, labels = c("Home", "Dona"))
  t2 <- tab_indep(d, vars = c("age", "wt.loss"), group = "sex")
  g1 <- plot_indep(d, vars = "age", group = "sex")
  g2 <- plot_indep(d, vars = c("age", "wt.loss"), group = "sex")
  g3 <- plot_indep(d, vars = c("age", "wt.loss", "meal.cal"), group = "sex", combine = TRUE)
  f <- tempfile(fileext = ".docx"); on.exit(unlink(f))
  expect_message(export_word(list(t2, g1, g2, g3), f), "Desat")
  xml <- xml2::read_xml(unzip(f, "word/document.xml", exdir = tempdir()))
  ns <- xml2::xml_ns(xml)
  expect_length(xml2::xml_find_all(xml, "//w:tbl", ns), 1)
  expect_length(xml2::xml_find_all(xml, "//w:drawing", ns), 4)
  expect_message(export_word(g1, f), "Desat")
})

test_that("errors d'export en català", {
  expect_error(export_word(mtcars, "a.docx"), "taula o un gr\u00e0fic")
  expect_error(export_word(tab_desc(mtcars, vars = "mpg"), "a.doc"), ".docx")
  expect_error(export_pdf(tab_desc(mtcars, vars = "mpg"), "a.docx"), ".pdf")
  expect_error(export_word(tab_desc(mtcars, vars = "mpg"), "a.docx", width = -1), "width")
})

test_that("export_pdf crea el PDF", {
  skip_if_not_installed("doconv")
  skip_on_cran()
  f <- tempfile(fileext = ".pdf"); on.exit(unlink(f))
  res <- try(export_pdf(tab_desc(mtcars, vars = c("mpg", "cyl")), f), silent = TRUE)
  skip_if(inherits(res, "try-error"), "Sense Word ni LibreOffice")
  expect_true(file.exists(f))
})

test_that("opcions no vàlides: missatge en català", {
  expect_error(tab_paired(data.frame(a = 1:3, b = 1:3), vars = list(x = c("a", "b")), layout = "x"),
               "`layout` ha de ser \"auto\", \"wide\" o \"compact\"")
  expect_error(tab_desc(mtcars, vars = "mpg", language = "fr"), "ha de ser")
  expect_error(tab_desc(mtcars, vars = c("mpg", "xx", "yy")), "\"xx\" i \"yy\"")
})
