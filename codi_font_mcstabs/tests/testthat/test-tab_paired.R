# Dades de prova: 40 persones, 3 visites, format llarg
set.seed(11)
n <- 40
L <- data.frame(id = rep(1:n, each = 3), vis = rep(c("V1", "V2", "V3"), n),
                trt = rep(rep(c("A", "B"), each = n / 2), each = 3), stringsAsFactors = FALSE)
L$pes   <- round(rep(rnorm(n, 75, 10), each = 3) - (L$vis != "V1") * 2 + rnorm(3 * n, 0, 2), 1)
L$expo  <- round(10 + (L$vis != "V1") * rlnorm(3 * n, 0, 1.5), 2) + 0.001 * seq_len(3 * n)
L$dolor <- sample(0:6, 3 * n, TRUE)
L$fuma  <- sample(c("No", "Sí"), 3 * n, TRUE)
L$salut <- factor(sample(c("Dolenta", "Regular", "Bona"), 3 * n, TRUE),
                  levels = c("Dolenta", "Regular", "Bona"))
L$pes[2] <- NA                                  # a la persona 1 li falta la V2
L2 <- L[L$vis != "V3", ]
W <- reshape(L, idvar = c("id", "trt"), timevar = "vis", direction = "wide", sep = "_")

tests_of <- function(ft) attr(ft, "tests")
hdr_txt <- function(ft, i = 1) {
  vapply(ft$header$content$data[i, ], function(x) paste(x$txt, collapse = ""), character(1))
}
wide_of <- function(v, data = L2) {
  w <- reshape(data[, c("id", "vis", v)], idvar = "id", timevar = "vis", direction = "wide", sep = "_")
  w[stats::complete.cases(w), ]
}

test_that("format llarg i format ample donen la mateixa taula", {
  a <- tab_paired(L2, vars = c("pes" = "Pes", "fuma" = "Fuma"), id = "id", time = "vis")
  b <- tab_paired(W, vars = list("Pes" = c("pes_V1", "pes_V2"), "Fuma" = c("fuma_V1", "fuma_V2")))
  expect_equal(a$body$dataset, b$body$dataset)
  expect_equal(tests_of(a)$p, tests_of(b)$p)
  expect_true(all(c("n", "V1", "V2", "p") %in% hdr_txt(a)))
  expect_true(any(grepl("^Canvi", hdr_txt(a))))
  # amb 3 visites no hi ha columna de canvi
  c3 <- tab_paired(L, vars = "pes", id = "id", time = "vis")
  expect_false(any(grepl("^Canvi", hdr_txt(c3))))
  expect_true("V3" %in% hdr_txt(c3))
  # noms de les visites lliures en format ample
  d <- tab_paired(W, vars = list("Pes" = c("pes_V1", "pes_V2")), time = c("Inici", "Final"))
  expect_true(all(c("Inici", "Final") %in% hdr_txt(d)))
})

test_that("només entren els casos complets de cada variable", {
  ft <- tab_paired(L2, vars = c("pes", "dolor"), id = "id", time = "vis")
  ds <- ft$body$dataset
  expect_equal(ds$n_1[ds$label == "pes"], "39")
  expect_equal(ds$n_1[ds$label == "dolor"], "40")
  w <- wide_of("pes")
  expect_equal(ds$g1_t1[which(ds$label == "pes") + 1],
               paste0(formatC(mean(w$pes_V1), format = "f", digits = 1), " ± ",
                      formatC(sd(w$pes_V1), format = "f", digits = 1)))
})

test_that("2 visites: t aparellada o Wilcoxon segons la normalitat de les diferències", {
  t <- tests_of(tab_paired(L2, vars = c("pes", "expo", "dolor"), id = "id", time = "vis"))
  w <- wide_of("pes")
  expect_equal(t$test_name[1], "t de Student aparellada")
  expect_equal(t$p[1], t.test(w$pes_V2, w$pes_V1, paired = TRUE)$p.value)
  we <- wide_of("expo")
  expect_true(shapiro.test(we$expo_V2 - we$expo_V1)$p.value < 0.05)
  expect_equal(t$test_name[2], "Wilcoxon (rangs amb signe)")
  expect_equal(t$p[2], suppressWarnings(wilcox.test(we$expo_V2, we$expo_V1, paired = TRUE))$p.value)
  # discreta: sempre Wilcoxon
  wd <- wide_of("dolor")
  expect_equal(t$test_name[3], "Wilcoxon (rangs amb signe)")
  expect_equal(t$p[3], suppressWarnings(wilcox.test(wd$dolor_V2, wd$dolor_V1, paired = TRUE))$p.value)
  # prova forçada
  t <- tests_of(tab_paired(L2, vars = "expo", id = "id", time = "vis", test = c(expo = "parametric")))
  expect_equal(t$test_name, "t de Student aparellada")
})

test_that("3 visites: ANOVA de mesures repetides (Mauchly / Greenhouse-Geisser) o Friedman", {
  t <- tests_of(tab_paired(L, vars = c("pes", "dolor"), id = "id", time = "vis"))
  w <- wide_of("pes", L)
  m <- as.matrix(w[, c("pes_V1", "pes_V2", "pes_V3")])
  sph <- anova(lm(m ~ 1), X = ~1, test = "Spherical")
  mau <- mauchly.test(lm(m ~ 1), X = ~1)$p.value
  if (mau >= 0.05) {
    expect_equal(t$test_name[1], "ANOVA de mesures repetides")
    expect_equal(t$p[1], sph[1, "Pr(>F)"])
  } else {
    expect_match(t$test_name[1], "Greenhouse-Geisser")
    expect_equal(t$p[1], sph[1, "G-G Pr"])
  }
  # el F és el mateix que aov amb Error()
  dl <- data.frame(y = as.vector(m), s = factor(rep(seq_len(nrow(m)), 3)), v = factor(rep(1:3, each = nrow(m))))
  f_aov <- summary(aov(y ~ v + Error(s / v), dl))[["Error: s:v"]][[1]][1, "F value"]
  expect_equal(sph[1, "F"], f_aov)
  wd <- wide_of("dolor", L)
  expect_equal(t$test_name[2], "Friedman")
  expect_equal(t$p[2], friedman.test(as.matrix(wd[, -1]))$p.value)
})

test_that("categòriques: McNemar, McNemar-Bowker, Q de Cochran", {
  t <- tests_of(tab_paired(L2, vars = c("fuma", "salut"), id = "id", time = "vis"))
  w <- wide_of("fuma")
  tb <- table(w$fuma_V1, w$fuma_V2)
  expect_equal(t$test_name[1], "McNemar")
  expect_equal(t$p[1], mcnemar.test(tb)$p.value)
  ws <- wide_of("salut")
  tbs <- table(ws$salut_V1, ws$salut_V2)
  expect_equal(t$test_name[2], "McNemar-Bowker")
  expect_equal(t$p[2], mcnemar.test(tbs)$p.value)
  # Q de Cochran = Friedman amb dades 0/1
  t3 <- tests_of(tab_paired(L, vars = c("fuma", "salut"), id = "id", time = "vis"))
  w3 <- wide_of("fuma", L)
  y <- sapply(w3[, -1], function(x) as.integer(x == "Sí"))
  expect_equal(t3$test_name[1], "Q de Cochran")
  expect_equal(t3$p[1], friedman.test(y)$p.value)
  expect_true(is.na(t3$p[2]))                       # 3 categories i 3 visites: cap prova
})

test_that("grups: prova dins de cada grup i canvi comparat entre grups", {
  ft <- tab_paired(L2, vars = c("pes", "fuma"), id = "id", time = "vis", group = "trt",
                   layout = "wide")
  t <- tests_of(ft)
  expect_equal(t$group, c("A", "B", "between", "A", "B"))
  expect_true("pb" %in% ft$col_keys)
  w <- merge(wide_of("pes"), unique(L2[, c("id", "trt")]))
  wa <- w[w$trt == "A", ]
  expect_equal(t$p[1], t.test(wa$pes_V2, wa$pes_V1, paired = TRUE)$p.value)
  w$canvi <- w$pes_V2 - w$pes_V1
  expect_equal(t$p[3], .indep_test(w$canvi, factor(w$trt), "continuous")$p)
  expect_true(any(grepl("A \\(N = 20\\)", hdr_txt(ft, 1))))
  # compacte: una fila per grup, mateixos p-valors
  fc <- tab_paired(L2, vars = c("pes", "fuma"), id = "id", time = "vis", group = "trt",
                   layout = "compact")
  expect_equal(tests_of(fc)$p, t$p)
  expect_true("grp" %in% fc$col_keys)
  # 3 visites: columna d'evolució entre grups (model mixt)
  f3 <- tab_paired(L, vars = "pes", id = "id", time = "vis", group = "trt")
  expect_true("pb" %in% f3$col_keys)
  expect_match(tests_of(f3)$test_name[tests_of(f3)$group == "between"], "model mixt")
})

test_that("errors clars", {
  expect_error(tab_paired(L2, vars = "pes", time = "vis"), "id")
  expect_error(tab_paired(L2, vars = "pes", id = "id"), "time")
  expect_error(tab_paired(rbind(L2, L2[1, ]), vars = "pes", id = "id", time = "vis"), "repetida")
  expect_error(tab_paired(W, vars = list(c("pes_V1", "pes_V2"))), "noms")
  expect_error(tab_paired(W, vars = list(P = c("pes_V1", "xx"))), "xx")
  expect_error(tab_paired(W, vars = list(P = c("pes_V1", "pes_V2")), time = "V1"), "2 noms")
  bad <- L2; bad$trt[2] <- "B"
  expect_error(tab_paired(bad, vars = "pes", id = "id", time = "vis", group = "trt"), "mateix valor")
  expect_error(tab_paired(L2, vars = "fuma", id = "id", time = "vis", test = c(fuma = "parametric")))
})

test_that("idioma i llegenda", {
  ft <- tab_paired(L2, vars = c("pes", "fuma"), id = "id", time = "vis", language = "en")
  expect_true(any(grepl("^Change", hdr_txt(ft))))
  leg <- paste(ft$footer$content$data[1, 1][[1]]$txt, collapse = "")
  expect_match(leg, "Paired t-test")
  expect_false(grepl("Normality", leg))
})

test_that("3 visites amb grups: model mixt (evolució entre grups)", {
  cw <- as.data.frame(ChickWeight)
  cw <- cw[cw$Time %in% c(0, 10, 21), ]
  cw$Chick <- as.character(cw$Chick)
  ft <- tab_paired(cw, vars = "weight", id = "Chick", time = "Time", group = "Diet",
                   test = c(weight = "parametric"))
  tt <- attr(ft, "tests")
  bt <- tt[tt$group == "between", ]
  expect_equal(bt$test_name, "model mixt (interacció visita × grup)")
  cc <- names(which(table(cw$Chick) == 3))
  dd <- cw[cw$Chick %in% cc, ]; dd$Time <- factor(dd$Time)
  f <- nlme::lme(weight ~ Time * Diet, random = ~ 1 | Chick, data = dd)
  expect_equal(bt$p, stats::anova(f)["Time:Diet", "p-value"])
  # auto: residus no normals -> model sobre rangs
  ft2 <- tab_paired(cw, vars = "weight", id = "Chick", time = "Time", group = "Diet")
  tt2 <- attr(ft2, "tests")
  expect_match(tt2$test_name[tt2$group == "between"], "rangs")
})

test_that("2 visites i 3 grups: post-hoc del canvi entre grups", {
  an <- MASS::anorexia
  ft <- tab_paired(an, vars = list("Pes" = c("Prewt", "Postwt")), group = "Treat")
  expect_s3_class(ft, "mcs_table")
  ph <- attr(attr(ft, "posthoc"), "tests")
  expect_equal(nrow(ph), 3)
  expect_equal(unique(ph$test_name), "Dunn (Holm)")
  ft2 <- tab_paired(an, vars = list("Pes" = c("Prewt", "Postwt")), group = "Treat", posthoc = FALSE)
  expect_null(attr(ft2, "posthoc"))
})
