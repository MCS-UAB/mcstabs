d <- survival::lung
d$status  <- factor(d$status, levels = 1:2, labels = c("Censurat", "Mort"))
d$edat_g  <- cut(d$age, c(0, 60, 70, Inf), right = FALSE, labels = c("<60", "60-69", "70+"))
d$ecog_o  <- factor(d$ph.ecog, ordered = TRUE)
d$ecog_f  <- factor(d$ph.ecog)

hdr_txt <- function(ft) {
  vapply(ft$header$content$data[1, ], function(x) paste(x$txt, collapse = ""), character(1))
}
tests_of <- function(ft) attr(ft, "tests")

test_that("columnes: una per categoria, R² i p tendència", {
  ft <- tab_trend(d, vars = c("wt.loss", "status"), group = "edat_g")
  expect_s3_class(ft, "flextable")
  expect_equal(ft$col_keys, c("label", paste0("g", rep(1:3, each = 3), "_", 1:3), "r2", "p"))
  h <- hdr_txt(ft)
  expect_true(all(c("<60 (N = 83)", "R²", "p tendència") %in% h))
  expect_equal(tests_of(ft)$letter, c("a", "b"))
})

test_that("estadístics iguals que tab_desc()", {
  a <- tab_trend(d, vars = c("age", "status"), group = "edat_g")$body$dataset
  b <- tab_desc(d, vars = c("age", "status"), group = "edat_g")$body$dataset
  expect_equal(a$g1_2, b$g2_2)
  expect_equal(a$g3_2, b$g4_2)
})

test_that("numèriques: regressió lineal (R² del model) o Spearman (rho²)", {
  set.seed(2)
  s <- data.frame(g = factor(rep(c("baix", "mig", "alt"), each = 50), levels = c("baix", "mig", "alt")))
  sc <- as.integer(s$g)
  s$norm <- rnorm(150, 50, 10) + 3 * sc
  s$expo <- rexp(150) * sc
  t <- tests_of(tab_trend(s, vars = c("norm", "expo"), group = "g",
                          type = c(norm = "continuous", expo = "continuous")))
  expect_equal(t$test_name, c("regressió lineal", "correlació de Spearman"))
  expect_equal(t$p[1], cor.test(s$norm, sc)$p.value)
  expect_equal(t$p[2], suppressWarnings(cor.test(s$expo, sc, method = "spearman", exact = FALSE))$p.value)
  expect_equal(t$r2[1], summary(lm(norm ~ sc, data = s))$r.squared)
  expect_equal(t$r2[2], cor(s$expo, sc, method = "spearman")^2)
  # discretes sempre Spearman; test forçat
  t <- tests_of(tab_trend(d, vars = c("ph.ecog", "age"), group = "edat_g",
                          test = c(age = "nonparametric")))
  expect_equal(t$test_name, rep("correlació de Spearman", 2))
  t <- tests_of(tab_trend(d, vars = "ph.ecog", group = "edat_g", test = c(ph.ecog = "parametric")))
  expect_equal(t$test_name, "regressió lineal")
})

test_that("Sí/No: Cochran-Armitage", {
  t <- tests_of(tab_trend(d, vars = "status", group = "edat_g"))
  dd <- d[!is.na(d$edat_g), ]
  p <- prop.trend.test(table(dd$edat_g, dd$status)[, "Mort"], table(dd$edat_g))$p.value
  expect_equal(t$test_name, "Cochran-Armitage")
  expect_equal(t$p, p)
  expect_true(is.na(t$r2))
  ft <- tab_trend(d, vars = "status", group = "edat_g")
  expect_true("–" %in% ft$body$dataset$r2)
})

test_that("3 categories o més: lineal per lineal si és ordenada, khi quadrat si no", {
  t <- tests_of(tab_trend(d, vars = c("ecog_o", "ecog_f"), group = "edat_g"))
  ok <- !is.na(d$ecog_o)
  x <- as.integer(droplevels(d$ecog_o[ok])); y <- as.integer(d$edat_g[ok])
  m2 <- (sum(ok) - 1) * cor(x, y)^2
  expect_equal(t$test_name[1], "lineal per lineal")
  expect_equal(t$p[1], pchisq(m2, 1, lower.tail = FALSE))
  expect_match(t$test_name[2], "associació, no tendència")
  # forçar tendència a la no ordenada dona el mateix que l'ordenada
  t2 <- tests_of(tab_trend(d, vars = "ecog_f", group = "edat_g", test = c(ecog_f = "trend")))
  expect_equal(t2$p, t$p[1])
  t3 <- tests_of(tab_trend(d, vars = "status", group = "edat_g", test = c(status = "association")))
  expect_match(t3$test_name, "^khi quadrat")
})

test_that("errors i avisos", {
  expect_error(tab_trend(d, vars = "age"), "group")
  expect_error(tab_trend(d, vars = "age", group = "edat_g", test = c(age = "trend")), "no vàlida")
  expect_error(tab_trend(d, vars = "status", group = "edat_g", test = c(status = "parametric")))
  d$g_txt <- as.character(d$edat_g)
  expect_warning(tab_trend(d, vars = "age", group = "g_txt"), "alfab")
  expect_warning(tab_trend(d, vars = "age", group = "edat_g"), NA)
})

test_that("idioma i format compacte", {
  ft <- tab_trend(d, vars = "age", group = "edat_g", language = "es")
  expect_true("p tendencia" %in% hdr_txt(ft))
  ft <- tab_trend(d, vars = "age", group = "edat_g", layout = "compact")
  expect_equal(ft$col_keys, c("label", "g1_1", "g2_1", "g3_1", "r2", "p"))
})
