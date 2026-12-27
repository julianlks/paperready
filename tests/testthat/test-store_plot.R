base_plot = function(){
  withr::local_pdf(NULL)
  grDevices::dev.control("enable")
  plot(1:3)
  grDevices::recordPlot()
}

test_that("ggplots are stored as pdf and png", {
  skip_if_not_installed("ggplot2")
  local_project()
  p = ggplot2::ggplot(mtcars, ggplot2::aes(hp, mpg)) + ggplot2::geom_point()
  store_plot(p, "a")
  store_plot(p, "b.png")
  expect_gt(file.size("results/plots/a.pdf"), 1000)
  expect_gt(file.size("results/plots/b.png"), 1000)
})

test_that("base R plots are stored and the device is closed", {
  local_project()
  p = base_plot()
  devices = grDevices::dev.list()
  store_plot(p, "a")
  expect_gt(file.size("results/plots/a.pdf"), 1000)
  expect_equal(grDevices::dev.list(), devices)
})

test_that("export = FALSE writes no file", {
  local_project()
  p = base_plot()
  withr::local_pdf(NULL)
  store_plot(p, "a", export = FALSE)
  expect_false(dir.exists("results"))
})

test_that("wrong inputs give an error", {
  local_project()
  p = base_plot()
  expect_error(store_plot(mtcars, "a"), "recorded base R plot")
  expect_error(store_plot(p, "a.jpg"), "must end with")
  expect_error(store_plot(p, "a", width = -1), "width")
  expect_error(store_plot(p, "a", height = NA), "height")
  expect_error(store_plot(p, "a", export = 1), "export")
})

test_that("empty recorded plots give an error", {
  local_project()
  withr::local_pdf(NULL)
  grDevices::dev.control("inhibit")
  plot(1:3)
  expect_error(store_plot(grDevices::recordPlot(), "a"), "empty plot")
  expect_length(list.files(recursive = TRUE), 0)
})

test_that("an error in the plot does not damage an existing file", {
  skip_if_not_installed("ggplot2")
  local_project()
  p = ggplot2::ggplot(mtcars, ggplot2::aes(hp, mpg)) + ggplot2::geom_point()
  broken = ggplot2::ggplot(mtcars, ggplot2::aes(hp, not_there)) + ggplot2::geom_point()
  store_plot(p, "a")
  before = tools::md5sum("results/plots/a.pdf")
  devices = grDevices::dev.list()
  expect_error(store_plot(broken, "a"))
  expect_error(store_plot(broken, "b/c"))
  expect_equal(tools::md5sum("results/plots/a.pdf"), before)
  expect_false(dir.exists("results/plots/b"))
  expect_equal(grDevices::dev.list(), devices)
})

test_that("special characters are written to pdf files without a warning", {
  skip_if_not_installed("ggplot2")
  skip_if_not(capabilities("aqua") || capabilities("cairo"))
  local_project()
  p = ggplot2::ggplot(mtcars, ggplot2::aes(hp, mpg)) + ggplot2::geom_point() +
    ggplot2::labs(x = "\u20ac \u2265 \u03b2")
  expect_no_warning(store_plot(p, "a.pdf"))
  expect_gt(file.size("results/plots/a.pdf"), 1000)
})

test_that("pdf() is used if no other device is available", {
  local_project()
  local_mocked_bindings(capabilities = function(...) FALSE, .package = "base")
  p = base_plot()
  store_plot(p, "a.pdf")
  expect_gt(file.size("results/plots/a.pdf"), 1000)
})

test_that("the active plot window does not change", {
  skip_if_not_installed("ggplot2")
  local_project()
  grDevices::pdf(NULL)
  first = grDevices::dev.cur()
  grDevices::pdf(NULL)
  second = grDevices::dev.cur()
  grDevices::pdf(NULL)
  third = grDevices::dev.cur()
  withr::defer(for (device in c(first, second, third)){grDevices::dev.off(device)})
  grDevices::dev.set(second)
  store_plot(ggplot2::ggplot(), "a")
  expect_equal(grDevices::dev.cur(), second)
})

test_that("width must be finite and name must not only be an ending", {
  skip_if_not_installed("ggplot2")
  local_project()
  expect_error(store_plot(ggplot2::ggplot(), "a", width = Inf), "single positive number")
  expect_error(store_plot(ggplot2::ggplot(), "chapter1/.pdf"), "name of the file")
})
