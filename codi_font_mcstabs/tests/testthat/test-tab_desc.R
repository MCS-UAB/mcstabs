d <- survival::lung
d$sex <- factor(d$sex, levels = 1:2, labels = c("Home", "Dona"))

hdr_txt <- function(ft) {
  vapply(ft$header$content$data[1, ], function(x) paste(x$txt, collapse = ""), character(1))
}

test_that("tab_desc retorna un flextable amb Global i grups", {
  ft <- tab_desc(d, vars = c("age" = "Edat", "ph.ecog"), group = "sex")
  expect_s3_class(ft, "flextable")
  h <- hdr_txt(ft)
  expect_true(any(h == "Global (N = 228)"))
  expect_true(any(h == "Home (N = 138)"))
  expect_length(ft$col_keys, 1 + 3 * 3)
})

test_that("sense grup hi ha un sol grup de columnes", {
  ft <- tab_desc(d, vars = c("age", "sex"))
  expect_equal(ft$col_keys, c("label", "g1_1", "g1_2", "g1_3"))
})

test_that("blocs per tipus, en ordre i sense blocs buits", {
  ft <- tab_desc(d, vars = c("sex", "age" = "Edat", "ph.ecog"),
                 type = c(ph.ecog = "skewed"))
  lab <- ft$body$dataset$label
  expect_equal(lab[lab %in% c("Variables contínues", "Variables discretes",
                              "Variables asimètriques", "Variables categòriques")],
               c("Variables contínues", "Variables asimètriques", "Variables categòriques"))
  b <- ft$body$dataset
  expect_equal(b$g1_2[b$label == "Edat"], "62.4 ± 9.1")
  expect_equal(b$g1_2[b$label == "Home"], "138 (60.5%)")
})

test_that("detecció de tipus i tipus manual", {
  ty <- .detect_types(d, c("age", "ph.ecog", "sex"), type = c(age = "skewed"))
  expect_equal(unname(ty), c("skewed", "discrete", "categorical"))
  expect_error(.detect_types(d, "age", type = c(age = "xx")))
})

test_that("etiquetes: amb nom, atribut label o nom de columna", {
  attr(d$wt.loss, "label") <- "Pes perdut"
  v <- .resolve_vars(d, c("age" = "Edat", "wt.loss", "ph.ecog"))
  expect_equal(v$label, c("Edat", "Pes perdut", "ph.ecog"))
  expect_error(.resolve_vars(d, "noexisteix"))
})

test_that("idioma i decimals", {
  ft <- tab_desc(d, vars = "age", language = "en", digits = 2)
  b <- ft$body$dataset
  expect_true("Continuous variables" %in% b$label)
  expect_equal(b$g1_2[b$label == "age"], "62.45 ± 9.07")
})

test_that("layout: wide, compact i auto", {
  d$edat_g <- cut(d$age, c(0, 50, 57, 64, 71, Inf), right = FALSE)
  v <- c("age", "ph.ecog", "sex")
  expect_length(tab_desc(d, vars = v, group = "edat_g", layout = "wide")$col_keys, 1 + 3 * 6)
  cp <- tab_desc(d, vars = v, group = "edat_g", layout = "compact")
  expect_length(cp$col_keys, 1 + 6)
  expect_equal(cp$body$dataset$g1_1[cp$body$dataset$label == "age"], "228\n62.4 ± 9.1\n[39.0; 82.0]")
  # auto: 2 grups es queda ample, 5 grups passa a compacte
  expect_length(tab_desc(d, vars = c("age", "ph.ecog", "wt.loss"), group = "sex")$col_keys, 1 + 3 * 3)
  expect_length(tab_desc(d, vars = v, group = "edat_g")$col_keys, 1 + 6)
  expect_error(tab_desc(d, vars = v, layout = "xx"))
})

test_that("taules amples: 100% a pantalla i exportables a Word", {
  d$hosp <- sample(c("Hospital Universitari Vall d'Hebron", "Hospital de la Santa Creu i Sant Pau",
                     "Hospital del Mar", "Hospital Germans Trias i Pujol", "Hospital Clínic",
                     "Hospital de Bellvitge"), nrow(d), TRUE)
  v <- c("age" = "Edat del pacient en el moment de la inclusió a l'estudi (anys)",
         "ph.ecog" = "Escala ECOG de capacitat funcional valorada pel metge", "sex")
  for (g in c("sex", "hosp")) {
    gv <- if (g == "sex") v[1:2] else v
    ft <- tab_desc(d, vars = gv, group = g)
    doc <- tempfile(fileext = ".docx"); export_word(ft, doc)
    expect_true(file.exists(doc))
    if (.ft_width(ft) > .page_width("portrait")) expect_equal(ft$properties$width, 1)
  }
})

test_that("en fer Knit a Word la taula s'ajusta a l'amplada del text", {
  d$edat_g <- cut(d$age, c(0, 50, 57, 64, 71, Inf), right = FALSE)
  old <- options(knitr.in.progress = TRUE)
  knitr::opts_knit$set(rmarkdown.pandoc.to = "docx")
  on.exit({ options(old); knitr::opts_knit$set(rmarkdown.pandoc.to = NULL) })
  for (g in c("sex", "edat_g")) {
    ft <- tab_desc(d, vars = c("age" = "Edat del pacient en el moment de la inclusió (anys)",
                               "ph.ecog", "status"), group = g)
    expect_lte(.ft_width(ft), 6.3 + 1e-6)
  }
  options(mcstabs.page_width = 9.2)
  ft <- tab_desc(d, vars = c("age", "ph.ecog"), group = "sex")
  expect_lte(.ft_width(ft), 9.2 + 1e-6)
  options(mcstabs.page_width = NULL)
})

test_that("una numèrica amb només 2 valors (0/1) es tracta com a categòrica", {
  d <- data.frame(x = c(0, 1, 1, 0, NA, 1), y = c(1, 2, 3, 1, 2, 3))
  ty <- .detect_types(d, c("x", "y"))
  expect_equal(unname(ty), c("categorical", "discrete"))
  expect_equal(unname(.detect_types(d, "x", type = c(x = "discrete"))), "discrete")
})

test_that("dades difícils: Inf, type no vàlid, 0 files i tota NA", {
  d <- data.frame(x = c(1:9, Inf), y = c(1:9, NA), z = NA_real_, g = rep(c("A", "B"), 5))
  expect_error(tab_desc(d, vars = "x"), "infinits", class = "rlang_error")
  expect_error(tab_indep(d, vars = "x", group = "g"), "infinits", class = "rlang_error")
  expect_error(tab_cor(d, vars = c("x", "y")), "infinits", class = "rlang_error")
  expect_error(tab_desc(d, vars = "y", type = c(y = "normal")), "Tipus no v", class = "rlang_error")
  expect_error(tab_desc(d[0, ], vars = "y"), "cap fila", class = "rlang_error")
  d$g2 <- NA_character_
  expect_error(suppressWarnings(tab_desc(d, vars = "y", group = "g2")), "cap observaci", class = "rlang_error")
  ft <- tab_desc(d, vars = c("y", "z"))
  expect_equal(ft$body$dataset$label[1], "Variables cont\u00ednues")
})
