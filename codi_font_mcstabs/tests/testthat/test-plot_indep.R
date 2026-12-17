lung_d <- function(na = FALSE) {
  d <- survival::lung
  if (!na) d <- d[!is.na(d$ph.ecog), ]
  d$sex <- factor(d$sex, levels = 1:2, labels = c("Home", "Dona"))
  d$status <- factor(d$status, levels = 1:2, labels = c("Censurat", "Mort"))
  d$ecog_g <- factor(pmin(d$ph.ecog, 2), levels = 0:2, labels = c("0", "1", "2-3"))
  d
}

test_that("una variable retorna un ggplot amb el p de tab_indep", {
  skip_if_not_installed("survival")
  d <- lung_d()
  g <- plot_indep(d, vars = c("age" = "Edat"), group = "sex")
  expect_s3_class(g, "ggplot")
  t <- tab_indep(d, vars = "age", group = "sex")
  expect_equal(attr(g, "tests")$p, attr(t, "tests")$p)
  expect_match(g$labels$subtitle, "^p = ")
})

test_that("diverses variables: llista o quadrícula", {
  skip_if_not_installed("survival")
  d <- lung_d()
  v <- c("age", "wt.loss", "status")
  l <- plot_indep(d, vars = v, group = "ecog_g")
  expect_s3_class(l, "mcs_plots")
  expect_length(l, 3)
  expect_equal(attr(l, "tests")$p, attr(tab_indep(d, vars = v, group = "ecog_g", posthoc = FALSE), "tests")$p)
  gr <- plot_indep(d, vars = v, group = "ecog_g", combine = TRUE, ncol = 3)
  expect_s3_class(gr, "mcs_plot_grid")
  f <- tempfile(fileext = ".png"); grDevices::png(f); on.exit(unlink(f))
  expect_no_error(print(gr)); expect_no_error(print(l))
  grDevices::dev.off()
})

test_that("opcions de gràfic i errors", {
  skip_if_not_installed("survival")
  d <- lung_d()
  for (pl in c("box", "bar", "violin")) {
    expect_s3_class(plot_indep(d, vars = "age", group = "sex", plot = pl, points = TRUE), "ggplot")
  }
  g <- plot_indep(d, vars = "status", group = "sex", position = "dodge", p = FALSE)
  expect_null(g$labels$subtitle)
  expect_error(plot_indep(d, vars = "age"), "group")
  expect_error(plot_indep(d, vars = "age", group = "sex", plot = "pie"))
  expect_warning(plot_indep(lung_d(na = TRUE), vars = "age", group = "ecog_g"), "mancant")
})

test_that("grup amb nom, colors i percentatges", {
  skip_if_not_installed("survival")
  d <- lung_d()
  g <- plot_indep(d, vars = "status", group = c(sex = "Sexe"), colors = c("red", "navy"))
  expect_equal(g$labels$x, "Sexe")
  b <- ggplot2::ggplot_build(g)
  expect_true(all(c("red", "navy") %in% b$data[[1]]$fill))
  expect_true(any(grepl("%$", b$data[[2]]$label)))
  expect_error(plot_indep(d, vars = "age", group = "sex", colors = "notacolor"), "colors")
})

test_that("variable tota NA: gràfic amb missatge i avís", {
  d <- data.frame(x = NA_real_, g = rep(c("A", "B"), 5))
  expect_warning(p <- plot_indep(d, vars = "x", group = "g"), "No es pot fer el gr")
  expect_s3_class(p, "ggplot")
  expect_no_error({ pdf(NULL); print(p); dev.off() })
})
