d <- survival::lung
d$sex    <- factor(d$sex, levels = 1:2, labels = c("Home", "Dona"))
d$ecog_o <- factor(d$ph.ecog, ordered = TRUE)
d$status <- factor(d$status, levels = 1:2, labels = c("Censurat", "Mort"))

hdr_txt <- function(ft) {
  x <- flextable::information_data_chunk(ft)
  x <- x[x$.part == "header", ]
  tapply(x$txt, paste(x$.row_id, x$.col_id), paste, collapse = "")
}
tests_of <- function(ft) attr(ft, "tests")

test_that("matriu: una fila per variable, columnes numerades, meitat de sota", {
  ft <- tab_cor(d, vars = c("age", "wt.loss", "meal.cal"))
  expect_s3_class(ft, "flextable")
  expect_equal(ft$col_keys, c("label", "n", "g1_1", "g2_1"))
  df <- ft$body$dataset
  expect_equal(df$label, c("1. age", "2. wt.loss", "3. meal.cal"))
  expect_equal(df$n, as.character(colSums(!is.na(d[, c("age", "wt.loss", "meal.cal")]))))
  expect_equal(df$g2_1[1], "")          # meitat de dalt buida
  expect_equal(df$g1_1[1], "—")    # diagonal
  t <- tests_of(ft)
  expect_equal(nrow(t), 3)
  expect_equal(t$var1, c("wt.loss", "meal.cal", "meal.cal"))
  expect_equal(t$var2, c("age", "age", "wt.loss"))
})

test_that("Pearson si les dues són normals; si no, Spearman (p i r com cor.test)", {
  set.seed(1)
  s <- data.frame(x = rnorm(200))
  s$y <- s$x + rnorm(200)
  s$z <- exp(s$x + rnorm(200))
  t <- tests_of(tab_cor(s, vars = c("x", "y", "z")))
  expect_equal(t$test_name, c("correlació de Pearson", "correlació de Spearman",
                              "correlació de Spearman"))
  ct <- cor.test(s$y, s$x)
  expect_equal(t$r[1], unname(ct$estimate))
  expect_equal(t$p[1], ct$p.value)
  expect_equal(c(t$ci_low[1], t$ci_high[1]), ct$conf.int[1:2])
  cs <- suppressWarnings(cor.test(s$z, s$x, method = "spearman", exact = FALSE))
  expect_equal(t$r[2], unname(cs$estimate))
  expect_equal(t$p[2], cs$p.value)
  expect_equal(t$letter, c("a", "b", "b"))
})

test_that("discrete i skewed sempre Spearman; test força la prova", {
  set.seed(3)
  s <- data.frame(x = rnorm(100), y = rnorm(100))
  t1 <- tests_of(tab_cor(s, vars = c("x", "y"), type = c(y = "skewed")))
  expect_equal(t1$test_name, "correlació de Spearman")
  t2 <- tests_of(tab_cor(s, vars = c("x", "y"), test = "spearman"))
  expect_equal(t2$test_name, "correlació de Spearman")
  t3 <- tests_of(tab_cor(d, vars = c("age", "meal.cal"), test = "pearson"))
  expect_equal(t3$test_name, "correlació de Pearson")
  t4 <- tests_of(tab_cor(s, vars = c("x", "y"), test = c(x = "spearman")))
  expect_equal(t4$test_name, "correlació de Spearman")
  expect_error(tab_cor(s, vars = c("x", "y"), test = "kendall"), "no vàlida")
})

test_that("valors mancants: cada parella amb els seus casos complets", {
  t <- tests_of(tab_cor(d, vars = c("wt.loss", "meal.cal"), test = "pearson"))
  ok <- complete.cases(d$wt.loss, d$meal.cal)
  expect_equal(t$n, sum(ok))
  expect_equal(t$r, cor(d$wt.loss[ok], d$meal.cal[ok]))
})

test_that("Spearman: sense IC 95% (com cor.test)", {
  ft <- tab_cor(d, vars = c("age", "pat.karno"), with = "age", test = "spearman")
  t <- tests_of(ft)
  expect_true(is.na(t$ci_low) && is.na(t$ci_high))
  expect_equal(ft$body$dataset$g1_3, "-")
})

test_that("llista amb with: columnes n, r, IC 95%, p i etiqueta de vars", {
  ft <- tab_cor(d, vars = c("age" = "Edat (anys)", "wt.loss", "meal.cal"), with = "age")
  expect_equal(ft$col_keys, c("label", paste0("g1_", 1:4)))
  expect_equal(ft$body$dataset$label, c("wt.loss", "meal.cal"))
  h <- hdr_txt(ft)
  expect_true("Correlació amb Edat (anys)" %in% h)
  expect_true(all(c("n", "r", "IC 95%", "p") %in% h))
  t <- tests_of(ft)
  expect_equal(t$var2, c("age", "age"))
  expect_equal(ft$body$dataset$g1_4, mcstabs:::.fmt_p(t$p, 3))
})

test_that("group: llista amb un bloc per grup i matriu per grup", {
  ft <- tab_cor(d, vars = c("wt.loss", "meal.cal"), with = "age", group = "sex")
  expect_equal(ft$col_keys, c("label", paste0("g", rep(1:2, each = 4), "_", 1:4)))
  h <- hdr_txt(ft)
  expect_true(any(grepl("^Home \\(N = 138\\)$", h)))
  t <- tests_of(ft)
  expect_equal(unique(t$group), c("Home", "Dona"))
  dh <- d[d$sex == "Home", ]
  ok <- complete.cases(dh$wt.loss, dh$age)
  expect_equal(t$n[1], sum(ok))

  fm <- tab_cor(d, vars = c("age", "wt.loss", "meal.cal"), group = "sex")
  lab <- fm$body$dataset$label
  expect_equal(lab[c(1, 5)], c("Home (N = 138)", "Dona (N = 90)"))
  expect_equal(nrow(tests_of(fm)), 6)
})

test_that("factors ordenats hi entren (Spearman); Sí/No i text s'exclouen amb avís", {
  expect_warning(ft <- tab_cor(d, vars = c("age", "ecog_o", "status")), "S'exclou")
  t <- tests_of(ft)
  expect_equal(t$var1, "ecog_o")
  expect_equal(t$test_name, "correlació de Spearman")
  ok <- !is.na(d$ecog_o)
  cs <- suppressWarnings(cor.test(as.integer(d$ecog_o[ok]), d$age[ok], method = "spearman", exact = FALSE))
  expect_equal(t$p, cs$p.value)
  expect_error(tab_cor(d, vars = c("age", "wt.loss"), with = "status"), "numèrica")
})

test_that("llegenda d'una línia, idiomes i errors d'entrada", {
  ft <- tab_cor(d, vars = c("age", "wt.loss"), language = "en")
  x <- flextable::information_data_chunk(ft)
  leg <- paste(x$txt[x$.part == "footer"], collapse = "")
  expect_match(leg, "correlation")
  expect_equal(nrow(ft$footer$dataset), 1)
  expect_error(tab_cor(d, vars = "age"), "mínim 2")
  expect_error(tab_cor(d, vars = c("age", "sex"), group = "sex"), "no pot ser")
  expect_error(tab_cor(d, vars = c("age", "wt.loss"), with = c("age", "meal.cal")), "una sola")
})

test_that("fa Knit a Word: cap a l'amplada de la pàgina", {
  withr_local <- function() {
    old <- options(knitr.in.progress = TRUE)
    knitr::opts_knit$set(rmarkdown.pandoc.to = "docx")
    function() { options(old); knitr::opts_knit$set(rmarkdown.pandoc.to = NULL) }
  }
  undo <- withr_local(); on.exit(undo())
  v <- c("age", "wt.loss", "meal.cal", "pat.karno", "ph.karno", "inst", "time")
  ft <- tab_cor(d, vars = v)
  expect_lte(sum(flextable::flextable_dim(ft)$widths), 6.3 + 1e-6)
  ft2 <- tab_cor(d, vars = v, with = "age", group = "sex")
  expect_lte(sum(flextable::flextable_dim(ft2)$widths), 6.3 + 1e-6)
})

test_that("numèriques amb només 2 valors (0/1, 1/2) hi entren amb Spearman", {
  l <- survival::lung
  t <- attr(tab_cor(l, vars = c("age", "sex", "wt.loss")), "tests")
  expect_equal(nrow(t), 3)
  expect_true(all(t$test_name[t$var1 == "sex" | t$var2 == "sex"] == "correlació de Spearman"))
})
