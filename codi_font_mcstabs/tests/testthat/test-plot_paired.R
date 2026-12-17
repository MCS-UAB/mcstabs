cw <- function() ChickWeight[ChickWeight$Time %in% c(0, 10, 21), ]

test_that("format ample, 2 visites, grups: p = canvi entre grups de tab_paired", {
  skip_if_not_installed("MASS")
  a <- MASS::anorexia
  v <- list("Pes" = c("Prewt", "Postwt"))
  g <- plot_paired(a, vars = v, time = c("Abans", "Després"), group = "Treat")
  expect_s3_class(g, "ggplot")
  t <- attr(tab_paired(a, vars = v, group = "Treat"), "tests")
  expect_equal(attr(g, "tests")$p, t$p)
  expect_match(g$labels$subtitle, "^Canvi entre grups: p = ")
})

test_that("format llarg, 3 visites, opcions de gràfic", {
  d <- cw()
  for (pl in c("lines", "box")) {
    g <- plot_paired(d, vars = c(weight = "Pes"), id = "Chick", time = "Time", plot = pl)
    expect_s3_class(g, "ggplot")
  }
  g <- plot_paired(d, vars = "weight", id = "Chick", time = "Time", group = "Diet")
  expect_match(g$labels$subtitle, "^Evolució entre grups")
  f <- tempfile(fileext = ".png"); grDevices::png(f); on.exit(unlink(f))
  expect_no_error(print(g))
  grDevices::dev.off()
})

test_that("categòriques i combinació", {
  skip_if_not_installed("MASS")
  a <- MASS::anorexia
  a$guany_pre  <- factor(a$Prewt > 82, labels = c("No", "Sí"))
  a$guany_post <- factor(a$Postwt > 82, labels = c("No", "Sí"))
  v <- list("Pes > 82" = c("guany_pre", "guany_post"), "Pes" = c("Prewt", "Postwt"))
  l <- plot_paired(a, vars = v, combine = TRUE)
  expect_s3_class(l, "mcs_plot_grid")
  gc <- plot_paired(a, vars = v[1], group = "Treat")
  b <- ggplot2::ggplot_build(gc)
  expect_true(any(grepl("%$", b$data[[2]]$label)))
  expect_error(plot_paired(a, vars = v, p = "si"), "p")
  expect_error(plot_paired(a, vars = v, plot = "violin"))
  expect_error(plot_paired(cw(), vars = "weight", time = "Time"), "id")
})

test_that("visites totes NA: el gràfic es fa sense error", {
  d <- data.frame(a = NA_real_, b = NA_real_, g = rep(c("A", "B"), 5))
  expect_warning(p <- plot_paired(d, vars = list(X = c("a", "b")), group = "g"), "No es pot fer el gr")
  expect_no_error({ pdf(NULL); print(p); dev.off() })
  expect_warning(plot_paired(d, vars = list(X = c("a", "b"))), "No es pot fer el gr")
})
