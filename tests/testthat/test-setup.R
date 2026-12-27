test_that("settings are stored and reset to the default", {
  local_project()
  suppressMessages(paperready_setup(export = FALSE, dir = "out", overwrite = FALSE))
  expect_false(get_setting("export"))
  expect_equal(get_setting("dir"), "out")
  expect_false(get_setting("overwrite"))

  suppressMessages(paperready_setup())
  expect_true(get_setting("export"))
  expect_equal(get_setting("dir"), "results")
  expect_true(get_setting("overwrite"))
})

test_that("messages depend on hints and settings", {
  local_project()
  expect_message(paperready_setup(), "default settings")
  expect_message(paperready_setup(dir = "out"), "dir = out")
  expect_no_message(paperready_setup(hints = FALSE))
})

test_that("wrong inputs give an error", {
  local_project()
  expect_error(paperready_setup(export = "yes"), "export")
  expect_error(paperready_setup(overwrite = NA), "overwrite")
  expect_error(paperready_setup(hints = 1), "hints")
  expect_error(paperready_setup(dir = 1), "character")
  expect_error(paperready_setup(dir = c("a", "b")), "length 1")
  expect_error(paperready_setup(dir = NA_character_), "NA")
  expect_error(paperready_setup(dir = ""), "empty")
  expect_error(paperready_setup(dir = "a/b"), "single folder")
  expect_error(paperready_setup(dir = ".."), "single folder")
  expect_error(paperready_setup(dir = "a\\b"), "single folder")
})
