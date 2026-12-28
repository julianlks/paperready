test_that("the default ending is added and the setup folder is used", {
  local_project()
  store_table(example_data, "a")
  expect_true(file.exists("results/tables/a.tex"))
  withr::local_options(paperready.dir = "out")
  store_table(example_data, "a")
  expect_true(file.exists("out/tables/a.tex"))
})

test_that("subfolders are created with a hint", {
  local_project()
  withr::local_options(paperready.hints = TRUE)
  expect_message(store_table(example_data, "one/two/a.csv"), "New subfolder")
  expect_true(file.exists("results/tables/one/two/a.csv"))
  expect_no_message(store_table(example_data, "one/two/a.csv"))
})

test_that("spaces are replaced unless rm_spaces = FALSE", {
  local_project()
  suppressMessages(store_table(example_data, "a b"))
  store_table(example_data, "c d", rm_spaces = FALSE)
  expect_true(file.exists("results/tables/a_b.tex"))
  expect_true(file.exists("results/tables/c d.tex"))
})

test_that("overwrite = FALSE keeps the file and stores versions", {
  local_project()
  store_table(example_data, "a", digits = 1)
  old = read("tables/a.tex")
  for (i in 1:3){store_table(example_data, "a", digits = 2, overwrite = FALSE)}
  expect_equal(read("tables/a.tex"), old)
  expect_length(list.files("results/tables/versions"), 3)

  store_table(example_data, "a", digits = 2)
  expect_false(read("tables/a.tex") == old)
})

test_that("wrong names give an error and write no file", {
  local_project()
  expect_error(store_table(example_data, 1), "character")
  expect_error(store_table(example_data, c("a", "b")), "length 1")
  expect_error(store_table(example_data, NA_character_), "NA")
  expect_error(store_table(example_data, ""), "empty")
  expect_error(store_table(example_data, "a.pdf"), "must end with")
  expect_error(store_table(example_data, "a/"), "name of the file")
  expect_error(store_table(example_data, "/a"), "relative path")
  expect_error(store_table(example_data, "../a"), "relative path")
  expect_error(store_table(example_data, "a\\b"), "relative path")
  expect_length(list.files(recursive = TRUE), 0)
})

test_that("the example in the error message has the right ending", {
  skip_if_not_installed("ggplot2")
  local_project()
  expect_error(store_table(example_data, "../a"), "chapter1/table1.tex", fixed = TRUE)
  expect_error(store_plot(ggplot2::ggplot(), "../a"), "chapter1/plot1.pdf", fixed = TRUE)
})

test_that("spaces at the edges are removed and all others are replaced", {
  local_project()
  cleaned = function(name) suppressMessages(check_name(name, type = "table", rm_spaces = TRUE))
  expect_equal(cleaned("modelsummary  /my model"), "modelsummary/my_model.tex")
  expect_equal(cleaned(" my chapter / my model "), "my_chapter/my_model.tex")
  expect_equal(cleaned("my model .csv "), "my_model.csv")
  expect_equal(cleaned("a/b.html"), "a/b.html")
  expect_equal(check_name(" a / b ", type = "table", rm_spaces = FALSE), " a / b .tex")
  expect_error(cleaned("  "), "empty")
  expect_error(cleaned("a / "), "name of the file")
  expect_error(cleaned(".. /a"), "relative path")
})

test_that("the message about spaces is shown every time, even with hints = FALSE", {
  local_project()
  for (i in 1:2){expect_message(store_table(example_data, "a / b c.csv"), "removed or replaced.*a/b_c")}
  expect_no_message(store_table(example_data, "a/b_c.csv"))
  expect_no_message(store_table(example_data, "b c.csv", rm_spaces = FALSE))
})

test_that("a new version is announced with its path", {
  local_project()
  withr::local_options(paperready.hints = TRUE)
  store_table(example_data, "a.csv")
  expect_message(store_table(example_data, "a.csv", overwrite = FALSE), "new version stored in.*versions/a_")
})
