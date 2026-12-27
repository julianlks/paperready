# use a temporary folder as working directory and the default settings without hints
local_project = function(env = parent.frame()){
  withr::local_dir(withr::local_tempdir(.local_envir = env), .local_envir = env)
  withr::local_options(
    paperready.export = NULL, paperready.dir = NULL, paperready.overwrite = NULL,
    paperready.hints = FALSE, paperready.setup = TRUE, .local_envir = env)
}

read = function(name){
  paste(readLines(file.path("results", name), encoding = "UTF-8"), collapse = "\n")
}

expect_in_file = function(name, text){
  expect_true(grepl(text, read(name), fixed = TRUE))
}

example_data = data.frame(
  group = c("A & B", "50%", NA),
  value = c(0.12345, -2, NA),
  n = c(10, 20, 30))
