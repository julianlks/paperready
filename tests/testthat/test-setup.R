test_that("settings are stored and reset to the default", {
  local_project()
  suppressMessages(paperready_setup("out", export = FALSE, overwrite = FALSE))
  expect_false(get_setting("export"))
  expect_equal(get_setting("dir"), "out")
  expect_false(get_setting("overwrite"))

  suppressMessages(paperready_setup("results"))
  expect_true(get_setting("export"))
  expect_equal(get_setting("dir"), "results")
  expect_true(get_setting("overwrite"))
})

test_that("messages depend on hints and settings", {
  local_project()
  expect_message(paperready_setup("out"), "default settings")
  expect_message(paperready_setup("out"), "stored in .*out")
  expect_message(paperready_setup("out", overwrite = FALSE), "overwrite = FALSE")
  expect_message(paperready_setup(export = FALSE), "Export is off")
  expect_no_message(paperready_setup("out", hints = FALSE))
})

test_that("wrong inputs give an error", {
  local_project()
  expect_error(paperready_setup(export = "yes"), "export")
  expect_error(paperready_setup("a", overwrite = NA), "overwrite")
  expect_error(paperready_setup("a", hints = 1), "hints")
  expect_error(paperready_setup(dir = 1), "character")
  expect_error(paperready_setup(dir = c("a", "b")), "length 1")
  expect_error(paperready_setup(dir = NA_character_), "NA")
  expect_error(paperready_setup(dir = ""), "empty")
  expect_error(paperready_setup(dir = "a/b"), "single folder")
  expect_error(paperready_setup(dir = ".."), "single folder")
  expect_error(paperready_setup(dir = "a\\b"), "single folder")
})

test_that("no file is written before a folder was chosen", {
  skip_if_not_installed("ggplot2")
  local_project()
  expect_error(paperready_setup(), "must be specified")

  withr::local_options(paperready.dir = NULL)
  expect_error(store_table(example_data, "a"), "folder must be chosen")
  expect_error(store_table(knitr::kable(example_data, "latex"), "a"), "folder must be chosen")
  expect_error(store_plot(ggplot2::ggplot(), "a"), "folder must be chosen")
  expect_no_error(store_table(example_data, "a", export = FALSE))

  # a setup without a folder does not keep the old folder
  suppressMessages(paperready_setup("results"))
  suppressMessages(paperready_setup(export = FALSE))
  expect_error(store_table(example_data, "a", export = TRUE), "folder must be chosen")
  expect_length(list.files(recursive = TRUE), 0)
})

test_that("the full path of the folder is shown", {
  local_project()
  expect_equal(basename(dirname(full_path("out"))), basename(getwd()))
  withr::local_dir(path.expand("~"))
  expect_equal(full_path("out"), "~/out")
})
