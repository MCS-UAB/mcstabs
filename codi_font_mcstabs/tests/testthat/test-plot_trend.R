lung_t <- function() {
  d <- survival::lung
  d$edat_g <- cut(d$age, c(0, 60, 70, Inf), right = FALSE, labels = c("<60", "60-69", "70+"))
  d$status <- factor(d$status, levels = 1:2, labels = c("Viu", "Mort"))
  d
}

test_that("p i R2 iguals a tab_trend", {
  skip_if_not_installed("survival")
  d <- lung_t()
  g <- plot_trend(d, vars = c(meal.cal = "Calories"), group = c(edat_g = "Edat"),
                  type = c(meal.cal = "skewed"))
  expect_s3_class(g, "ggplot")
  t <- attr(tab_trend(d, vars = "meal.cal", group = "edat_g", type = c(meal.cal = "skewed")), "tests")
  expect_equal(attr(g, "tests")$p, t$p)
  expect_match(g$labels$subtitle, "p tendència = 0.004")
  expect_equal(g$labels$x, "Edat")
})

test_that("categòriques, box, combinació i errors", {
  skip_if_not_installed("survival")
  d <- lung_t()
  expect_s3_class(plot_trend(d, vars = "meal.cal", group = "edat_g", plot = "box"), "ggplot")
  l <- plot_trend(d, vars = c("meal.cal", "status"), group = "edat_g", combine = TRUE)
  expect_s3_class(l, "mcs_plot_grid")
  b <- ggplot2::ggplot_build(l[["status"]])
  expect_true(any(grepl("%$", b$data[[2]]$label)))
  f <- tempfile(fileext = ".png"); grDevices::png(f); on.exit(unlink(f))
  expect_no_error(print(l))
  grDevices::dev.off()
  expect_error(plot_trend(d, vars = "age"), "group")
  expect_error(plot_trend(d, vars = "meal.cal", group = "edat_g", plot = "violin"))
})

test_that("variable tota NA: el gràfic es fa sense error", {
  d <- data.frame(x = NA_real_, g = factor(rep(c("A", "B", "C"), 4)))
  expect_warning(p <- plot_trend(d, vars = "x", group = "g"), "No es pot fer el gr")
  expect_no_error({ pdf(NULL); print(p); dev.off() })
})
