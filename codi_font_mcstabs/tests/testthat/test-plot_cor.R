lung_c <- function() {
  d <- survival::lung
  d$sex <- factor(d$sex, levels = 1:2, labels = c("Home", "Dona"))
  d
}

test_that("una parella: r i p iguals a tab_cor", {
  skip_if_not_installed("survival")
  d <- lung_c()
  g <- plot_cor(d, vars = "ph.karno", with = "age")
  expect_s3_class(g, "ggplot")
  t <- attr(tab_cor(d, vars = "ph.karno", with = "age"), "tests")
  expect_equal(attr(g, "tests")$r, t$r)
  expect_match(g$labels$subtitle, "p = 0.003")
})

test_that("totes les parelles, grups, opcions i errors", {
  skip_if_not_installed("survival")
  d <- lung_c()
  l <- plot_cor(d, vars = c("age", "ph.karno", "pat.karno"))
  expect_s3_class(l, "mcs_plots")
  expect_length(l, 3)
  gr <- plot_cor(d, vars = "meal.cal", with = "age", group = "sex", line = FALSE)
  expect_s3_class(gr, "ggplot")
  expect_length(gr$layers, 1)
  cb <- plot_cor(d, vars = c("age", "ph.karno", "pat.karno"), combine = TRUE)
  f <- tempfile(fileext = ".png"); grDevices::png(f); on.exit(unlink(f))
  expect_no_error(print(cb)); expect_no_error(print(gr))
  grDevices::dev.off()
  expect_error(plot_cor(d, vars = c("age", "ph.karno"), line = "si"), "line")
})

test_that("parella sense cap dada comuna: gràfic amb missatge i avís", {
  d <- data.frame(a = c(rep(NA, 5), 1:5), b = c(1:5, rep(NA, 5)))
  expect_warning(p <- plot_cor(d, vars = c("a", "b")), "No es pot fer el gr")
  expect_no_error({ pdf(NULL); print(p); dev.off() })
})
