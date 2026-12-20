# Word model de prova: lletra Georgia al tema del document (com Calibri o
# Aptos als Word reals)
make_model <- function() {
  dir <- tempfile(); dir.create(dir)
  ref <- file.path(dir, "ref.docx")
  doc <- officer::read_docx()
  doc <- officer::body_add_par(doc, "TEXT DEL MODEL")
  print(doc, target = ref)
  x <- file.path(dir, "x"); utils::unzip(ref, exdir = x)
  # La lletra del text normal ve del tema del document (minorFont)
  th <- list.files(file.path(x, "word", "theme"), full.names = TRUE)[1]
  s <- readLines(th, warn = FALSE, encoding = "UTF-8")
  s <- sub('(<a:minorFont><a:latin typeface=")[^"]*"', '\\1Georgia"', s)
  writeLines(s, th, useBytes = TRUE)
  out <- file.path(dir, "model.docx")
  old <- setwd(x); on.exit(setwd(old))
  utils::zip(out, list.files(".", recursive = TRUE, all.files = TRUE), flags = "-q")
  out
}

test_that("set_mcs_template(): les taules agafen la lletra del Word model", {
  skip_if_not(nzchar(Sys.which("zip")))
  m <- make_model()
  expect_equal(.template_font(m), "Georgia")
  on.exit(options(mcstabs.template = NULL, mcstabs.table_style = NULL))
  expect_message(set_mcs_template(m, color = "darkgreen"), "Georgia")
  ft <- tab_desc(survival::lung, vars = "age")
  expect_equal(unname(ft$body$styles$text$font.family$data[1, 1]), "Georgia")
  f <- tempfile(fileext = ".docx")
  export_word(ft, f)
  xml <- paste(readLines(unz(f, "word/document.xml"), warn = FALSE), collapse = "")
  expect_false(grepl("TEXT DEL MODEL", xml))
  expect_true(grepl("Georgia", xml))
  set_mcs_template(NULL)
  ft <- tab_desc(survival::lung, vars = "age")
  expect_equal(unname(ft$body$styles$text$font.family$data[1, 1]), "Arial")
})

test_that("export_word(template =) sense set_mcs_template()", {
  skip_if_not(nzchar(Sys.which("zip")))
  m <- make_model()
  f <- tempfile(fileext = ".docx")
  export_word(tab_desc(survival::lung, vars = "age"), f, template = m)
  xml <- paste(readLines(unz(f, "word/document.xml"), warn = FALSE), collapse = "")
  expect_true(grepl("Georgia", xml))
})

test_that("errors clars amb el Word model", {
  expect_error(set_mcs_template("noexisteix.docx"), "No trobo")
  expect_error(set_mcs_template("model.txt"), "docx")
  expect_error(export_word(tab_desc(mtcars, vars = "mpg"), tempfile(fileext = ".docx"), template = "no.docx"), "No trobo")
})
