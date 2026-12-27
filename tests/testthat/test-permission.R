no_setup = function(env = parent.frame()){
  withr::local_options(paperready.setup = NULL, .local_envir = env)
}

test_that("without a setup, the user is asked once per project", {
  local_project()
  no_setup()
  asked = 0
  local_mocked_bindings(can_ask = function() TRUE, ask_user = function(question){
    asked <<- asked + 1
    TRUE
  })
  store_table(example_data, "a")
  store_table(example_data, "b")
  expect_equal(asked, 1)
  expect_true(file.exists("results/tables/b.tex"))
})

test_that("no file is written if the user says no", {
  local_project()
  no_setup()
  local_mocked_bindings(can_ask = function() TRUE, ask_user = function(question) FALSE)
  expect_error(store_table(example_data, "a"), "was not created")
  expect_length(list.files(), 0)
})

test_that("scripts that cannot ask need a setup or an existing folder", {
  local_project()
  no_setup()
  local_mocked_bindings(can_ask = function() FALSE)
  expect_error(store_table(example_data, "a"), "paperready_setup")
  expect_length(list.files(), 0)
  dir.create("results")
  store_table(example_data, "a")
  expect_true(file.exists("results/tables/a.tex"))
})

test_that("a setup or a preview needs no permission", {
  local_project()
  local_mocked_bindings(can_ask = function() stop("must not be called"))
  store_table(example_data, "a")
  expect_true(file.exists("results/tables/a.tex"))
  unlink("results", recursive = TRUE)
  no_setup()
  withr::local_options(viewer = function(file) NULL)
  expect_no_error(store_table(example_data, "a", export = FALSE))
})
