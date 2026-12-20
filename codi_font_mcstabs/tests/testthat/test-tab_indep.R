d <- survival::lung
d$sex    <- factor(d$sex, levels = 1:2, labels = c("Home", "Dona"))
d$status <- factor(d$status, levels = 1:2, labels = c("Censurat", "Mort"))
d$edat_g <- cut(d$age, c(0, 57, 64, Inf), right = FALSE, labels = c("<57", "57-63", ">=64"))
d$ecog_f <- factor(d$ph.ecog)

hdr_txt <- function(ft) {
  vapply(ft$header$content$data[1, ], function(x) paste(x$txt, collapse = ""), character(1))
}
tests_of <- function(ft) attr(ft, "tests")

test_that("columnes: un grup per columna i p; Global només amb global = TRUE", {
  ft <- tab_indep(d, vars = c("age", "status"), group = "sex")
  expect_s3_class(ft, "flextable")
  expect_equal(ft$col_keys, c("label", "g1_1", "g2_1", "p"))
  h <- hdr_txt(ft)
  expect_false(any(grepl("Global", h)))
  expect_true(all(c("Home (N = 138)", "Dona (N = 90)", "p") %in% h))
  ftg <- tab_indep(d, vars = c("age", "status"), group = "sex", global = TRUE)
  expect_true("Global (N = 228)" %in% hdr_txt(ftg))
  expect_length(ftg$col_keys, 1 + 3 + 1)
})

test_that("els estadístics són els mateixos que a tab_desc()", {
  a <- tab_indep(d, vars = c("age", "ph.ecog", "status"), group = "sex")$body$dataset
  b <- tab_desc(d, vars = c("age", "ph.ecog", "status"), group = "sex")$body$dataset
  expect_equal(a$label, b$label)
  expect_equal(a$g1_1, b$g2_1)
  expect_equal(a$g2_1, b$g3_1)
})

test_that("contínues: normalitat (sempre Welch) i nombre de grups", {
  set.seed(1)
  s <- data.frame(g2 = rep(c("A", "B"), each = 60), g3 = rep(c("A", "B", "C"), each = 40))
  s$norm   <- rnorm(120, 50, 10) + (s$g2 == "B") * 5
  s$hetero <- rnorm(120, 50, ifelse(s$g2 == "A", 2, 20))
  s$expo   <- rexp(120)
  ty <- c(norm = "continuous", hetero = "continuous", expo = "continuous")
  t2 <- tests_of(tab_indep(s, vars = names(ty), group = "g2", type = ty))
  expect_equal(t2$test_name, c("t de Welch", "t de Welch", "U de Mann-Whitney"))
  expect_equal(t2$p[1], t.test(norm ~ g2, data = s)$p.value)
  expect_equal(t2$p[2], t.test(hetero ~ g2, data = s)$p.value)
  expect_equal(t2$p[3], wilcox.test(expo ~ g2, data = s)$p.value)
  t3 <- tests_of(tab_indep(s, vars = c("norm", "expo"), group = "g3", type = ty[c(1, 3)]))
  expect_equal(t3$test_name, c("ANOVA de Welch", "Kruskal-Wallis"))
  expect_equal(t3$p[1], oneway.test(norm ~ g3, data = s)$p.value)
})

test_that("discretes i asimètriques: sempre no paramètriques; test forçat", {
  t <- tests_of(tab_indep(d, vars = c("ph.ecog", "age"), group = "sex",
                          type = c(age = "skewed")))
  expect_equal(t$test_name, c("U de Mann-Whitney", "U de Mann-Whitney"))
  t <- tests_of(tab_indep(d, vars = c("ph.ecog", "age"), group = "edat_g",
                          test = c(ph.ecog = "parametric")))
  expect_equal(t$test_name[1], "ANOVA de Welch")
  expect_error(tab_indep(d, vars = "status", group = "sex", test = c(status = "parametric")),
               "numèriques")
  expect_error(tab_indep(d, vars = "age", group = "sex", test = c(age = "xx")))
})

test_that("categòriques: khi quadrat o Fisher segons la regla de Cochran", {
  t <- tests_of(tab_indep(d, vars = c("status", "ecog_f"), group = "sex"))
  expect_equal(t$test_name, c("khi quadrat", "exacta de Fisher"))
  expect_equal(t$p[1], chisq.test(table(d$status, d$sex))$p.value)
  expect_equal(t$p[2], fisher.test(table(d$ecog_f, d$sex))$p.value)
})

test_that("p-valors: decimals, <0.001, lletres i colors", {
  expect_equal(.fmt_p(c(0.5, 0.0004, NA, 0.04567)), c("0.500", "<0.001", "-", "0.046"))
  expect_equal(.fmt_p(0.0004, 4), "0.0004")
  expect_equal(.p_bg(c(0.2, NA, 0.0001)), c("#FFFFFF", "#FFFFFF", "#E0453A"))
  bg <- .p_bg(c(0.049, 0.01, 0.002))
  expect_false(any(bg == "#FFFFFF"))
  ft <- tab_indep(d, vars = c("age", "status"), group = "sex")
  expect_equal(tests_of(ft)$letter, c("a", "b"))
  foot <- paste(ft$footer$content$data[1, 1][[1]]$txt, collapse = "")
  expect_equal(foot, "a U de Mann-Whitney; b khi quadrat")
  # La llegenda només diu les proves (no la prova de normalitat)
  ft <- tab_indep(d, vars = c("ph.ecog", "status"), group = "sex")
  foot <- paste(ft$footer$content$data[1, 1][[1]]$txt, collapse = "")
  expect_equal(foot, "a U de Mann-Whitney; b khi quadrat")
  ft <- tab_indep(d, vars = "age", group = "sex", language = "en")
  foot <- paste(ft$footer$content$data[1, 1][[1]]$txt, collapse = "")
  expect_false(grepl("Normality", foot))
})

test_that("idioma", {
  ft <- tab_indep(d, vars = c("age", "status"), group = "sex", language = "en")
  expect_equal(tests_of(ft)$test_name, c("Mann-Whitney U test", "Chi-square test"))
})

test_that("errors d'entrada", {
  expect_error(tab_indep(d, vars = "age"), "group")
  d1 <- d[d$sex == "Home", ]
  expect_error(tab_indep(d1, vars = "age", group = "sex"), "2 grups")
  expect_error(tab_indep(d, vars = c("age", "sex"), group = "sex"))
})

test_that("Knit a Word: la taula cap a l'amplada del text", {
  old <- options(knitr.in.progress = TRUE)
  knitr::opts_knit$set(rmarkdown.pandoc.to = "docx")
  on.exit({ options(old); knitr::opts_knit$set(rmarkdown.pandoc.to = NULL) })
  for (g in c("sex", "edat_g")) {
    ft <- tab_indep(d, vars = c("age" = "Edat del pacient en el moment de la inclusió (anys)",
                                "ph.ecog", "status"), group = g, global = TRUE)
    expect_lte(.ft_width(ft), 6.3 + 1e-6)
  }
  doc <- tempfile(fileext = ".docx")
  export_word(tab_indep(d, vars = c("age", "status"), group = "edat_g"), doc)
  expect_true(file.exists(doc))
})

test_that("normalitat: Shapiro-Wilk", {
  set.seed(5)
  x <- rnorm(80); y <- rexp(80)
  expect_true(.is_normal(x)); expect_false(.is_normal(y))
  expect_false(.is_normal(c(1, 2)))
  expect_true(.is_normal(rexp(6000)))
  expect_error(tab_indep(d, vars = "age", group = "sex", normality = "sw"))
})

test_that("Knit a Word amb molts grups de nom llarg: la columna p no s'encongeix", {
  set.seed(2)
  d$hosp <- sample(c("Hospital Universitari Vall d'Hebron", "Hospital de la Santa Creu i Sant Pau",
                     "Hospital del Mar", "Hospital Germans Trias i Pujol", "Hospital Clínic",
                     "Hospital de Bellvitge"), nrow(d), TRUE)
  old <- options(knitr.in.progress = TRUE)
  knitr::opts_knit$set(rmarkdown.pandoc.to = "docx")
  on.exit({ options(old); knitr::opts_knit$set(rmarkdown.pandoc.to = NULL) })
  ft <- tab_indep(d, vars = c("age", "ph.ecog", "status"), group = "hosp")
  w <- flextable::flextable_dim(ft)$widths
  expect_lte(sum(w), 6.3 + 1e-6)
  expect_gte(w[length(w)], 0.4)
})

test_that("post-hoc: només variables significatives, amb 3 grups o més", {
  d3 <- survival::lung
  d3$g <- factor(ifelse(d3$ph.ecog >= 2, "2-3", d3$ph.ecog), levels = c("0", "1", "2-3"))
  d3$status <- factor(d3$status)
  ft <- suppressWarnings(tab_indep(d3, vars = c("age", "sex", "status"), group = "g"))
  expect_s3_class(ft, "mcs_table")
  ph <- attr(attr(ft, "posthoc"), "tests")
  expect_equal(unique(ph$var), c("age", "status"))      # sex (p = 0.74) no hi surt
  # Dunn amb correcció de Holm (comparat amb dunn.test)
  expect_equal(ph$p[ph$var == "age"], c(0.845480728, 0.003947523, 0.003189038), tolerance = 1e-6)
  # Games-Howell després de l'ANOVA de Welch
  ft2 <- suppressWarnings(tab_indep(d3, vars = "age", group = "g", test = c(age = "parametric")))
  expect_equal(attr(attr(ft2, "posthoc"), "tests")$test_name[1], "Games-Howell")
  # posthoc = FALSE o 2 grups: sense taula de post-hoc
  ft3 <- suppressWarnings(tab_indep(d3, vars = "age", group = "g", posthoc = FALSE))
  expect_null(attr(ft3, "posthoc"))
  expect_null(attr(tab_indep(d, vars = c("age", "status"), group = "sex"), "posthoc"))
  # export_word guarda les dues taules
  doc <- tempfile(fileext = ".docx")
  export_word(ft, doc)
  body <- officer::docx_body_xml(officer::read_docx(doc))
  expect_equal(length(xml2::xml_find_all(body, "/w:document/w:body/w:tbl")), 2)
})

test_that("post-hoc: Games-Howell després d'ANOVA de Welch", {
  set.seed(9)
  s <- data.frame(g = factor(rep(c("A", "B", "C"), c(30, 30, 30))),
                  y = c(rnorm(30, 10, 1), rnorm(30, 11, 4), rnorm(30, 14, 8)))
  ft <- tab_indep(s, vars = "y", group = "g", test = c(y = "parametric"))
  expect_equal(tests_of(ft)$test_name, "ANOVA de Welch")
  ph <- attr(attr(ft, "posthoc"), "tests")
  expect_equal(unique(ph$test_name), "Games-Howell")
  # A vs C, calculat a mà
  a <- s$y[s$g == "A"]; c3 <- s$y[s$g == "C"]
  se2 <- var(a) / 30 + var(c3) / 30
  df <- se2^2 / ((var(a) / 30)^2 / 29 + (var(c3) / 30)^2 / 29)
  p_ac <- ptukey(abs(mean(a) - mean(c3)) / sqrt(se2 / 2), 3, df, lower.tail = FALSE)
  expect_equal(ph$p[ph$group1 == "A" & ph$group2 == "C"], p_ac)
})
