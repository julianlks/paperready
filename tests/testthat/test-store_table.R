test_that("numbers of data frames are formatted", {
  local_project()
  store_table(example_data, "a")
  expect_in_file("tables/a.tex", "0.123 & 10\\\\")
  expect_in_file("tables/a.tex", "-2.000 & 20\\\\")

  store_table(example_data, "b", digits = NULL, leading_zero = FALSE)
  expect_in_file("tables/b.tex", "& .12345 &")

  expect_equal(format_numbers(c(-0.0001, 0.5), 3, TRUE), c("0.000", "0.500"))
  expect_equal(format_numbers(c(1e10, 2), 3, TRUE), c("10000000000", "2"))
})

test_that("special characters are escaped", {
  local_project()
  store_table(example_data, "a")
  expect_in_file("tables/a.tex", "A \\& B")
  expect_in_file("tables/a.tex", "50\\%")
  store_table(example_data, "a.html")
  expect_in_file("tables/a.html", "A &amp; B")
  store_table(data.frame(x = "$\\beta$"), "b", escape = FALSE)
  expect_in_file("tables/b.tex", "$\\beta$")
  expect_equal(escape_text("a\\b_c", "latex"), "a\\textbackslash{}b\\_c")
})

test_that("line breaks follow the alignment of the column", {
  local_project()
  store_table(data.frame(x = "one\ntwo", "a\nb" = 1, check.names = FALSE), "a")
  expect_in_file("tables/a.tex", "\\makecell[l]{one\\\\two}")
  expect_in_file("tables/a.tex", "\\makecell[r]{a\\\\b}")
})

test_that("only real row names are kept", {
  local_project()
  store_table(mtcars, "a.csv", digits = 1)
  back = utils::read.csv("results/tables/a.csv")
  expect_equal(back[[1]], rownames(mtcars))
  expect_equal(back$mpg, mtcars$mpg)

  store_table(example_data[3:2, ], "b.csv")
  expect_equal(names(utils::read.csv("results/tables/b.csv")), names(example_data))
})

test_that("kable tables are exported as they are", {
  local_project()
  k = knitr::kable(example_data, format = "latex", booktabs = TRUE, digits = 2)
  store_table(k, "a")
  expect_equal(read("tables/a.tex"), sub("^\n+", "", as.character(k)))
  store_table(knitr::kable(example_data, format = "html"), "a.html")
  expect_in_file("tables/a.html", "0.12345")

  expect_error(store_table(k, "b.html"), "format")
  expect_error(store_table(k, "b.csv"), "csv")
  expect_error(store_table(knitr::kable(example_data, format = "pipe"), "b"), "format")
})

test_that("the table environment is only removed without title and label", {
  code = c("\\begin{table}[!htbp] \\centering ", "  \\caption{} ", "  \\label{} ",
           "\\begin{tabular}{l}", "a\\\\", "\\end{tabular}", "\\end{table}")
  expect_equal(remove_table_environment(code), code[4:6])
  with_title = sub("\\caption{}", "\\caption{Title}", code, fixed = TRUE)
  expect_equal(remove_table_environment(with_title), with_title)
  with_label = sub("\\label{}", "\\label{tab:a}", code, fixed = TRUE)
  expect_equal(remove_table_environment(with_label), with_label)
})

test_that("code from other packages is exported", {
  local_project()
  store_table(c("", "\\begin{tabular}{l}", "a\\\\", "\\end{tabular}"), "a")
  expect_equal(read("tables/a.tex"), "\\begin{tabular}{l}\na\\\\\n\\end{tabular}")
  expect_error(store_table("<table><tr><td>a</td></tr></table>", "a"), "format")
})

test_that("tinytable tables (modelsummary) are exported", {
  skip_if_not_installed("tinytable")
  local_project()
  tab = tinytable::tt(data.frame(a = "x", b = "y"))
  store_table(tab, "a")
  expect_in_file("tables/a.tex", "x & y")
  expect_false(grepl("\\begin{table}", read("tables/a.tex"), fixed = TRUE))
  store_table(tab, "a.html")
  expect_in_file("tables/a.html", "<html")
  expect_error(store_table(tab, "a.csv"), "csv")
})

test_that("a hint names arguments without effect on formatted tables", {
  local_project()
  withr::local_options(paperready.hints = TRUE)
  k = knitr::kable(example_data, format = "latex")
  expect_no_message(store_table(k, "a"))
  expect_message(store_table(k, "a", digits = 1), "digits.*has no effect")
  expect_message(store_table(k, "a", digits = 1, escape = FALSE), "have no effect")
})

test_that("export = FALSE shows a preview and writes no file", {
  local_project()
  shown = NULL
  withr::local_options(viewer = function(file) shown <<- readLines(file))
  store_table(example_data, "a", export = FALSE)
  expect_true(any(grepl("0.123", shown, fixed = TRUE)))
  k = knitr::kable(example_data, format = "latex")
  expect_output(store_table(k, "a", export = FALSE), "tabular")
  expect_false(dir.exists("results"))
})

test_that("wrong inputs give an error", {
  local_project()
  expect_error(store_table(stats::lm(mpg ~ hp, mtcars), "a"), "formatted table")
  expect_error(store_table(example_data[0, ], "a"), "at least one row")
  expect_error(store_table("text", "a"), "formatted table")
  nested = data.frame(a = 1:2)
  nested$b = list(1, 2:3)
  expect_error(store_table(nested, "a"), "single value")
  for (digits in list(-1, 1.5, NA, "a", c(1, 2))){
    expect_error(store_table(example_data, "a", digits = digits), "digits")
  }
})

test_that("tables of data frames work without LaTeX packages", {
  local_project()
  store_table(data.frame(x = "one\ntwo"), "a")
  expect_in_file("tables/a.tex", "\\providecommand{\\toprule}{\\hline}")
  expect_in_file("tables/a.tex", "\\providecommand{\\makecell}")
  store_table(example_data, "b")
  expect_false(grepl("makecell", read("tables/b.tex"), fixed = TRUE))
  store_table(knitr::kable(example_data, format = "latex", booktabs = TRUE), "c")
  expect_false(grepl("providecommand", read("tables/c.tex"), fixed = TRUE))
})

test_that("a star at the beginning of a row is kept in LaTeX", {
  local_project()
  store_table(data.frame(a = c("x", "*y")), "a")
  expect_in_file("tables/a.tex", "{}*y")
})

test_that("special characters are escaped outside of formulas and commands", {
  skip_if_not_installed("tinytable")

  # text in the LaTeX file for a text in a tinytable
  escaped = function(text){
    code = formatted_table(tinytable::tt(data.frame(a = text, b = 1)), type = "tinytable", format = "latex", escape = TRUE)
    sub(" & 1 \\\\\\\\$", "", code[grep(" & 1 ", code, fixed = TRUE)])
  }

  expect_equal(escaped("gdp_growth"), "gdp\\_growth")
  expect_equal(escaped("I(x^2) 5% #1 A & B"), "I(x\\textasciicircum{}2) 5\\% \\#1 A \\& B")
  expect_equal(escaped("$\\beta_1$ of gdp_growth"), "$\\beta_1$ of gdp\\_growth")
  expect_equal(escaped("$a_1$ and $b^2$"), "$a_1$ and $b^2$")
  expect_equal(escaped("\\(a_1\\) and a_1"), "\\(a_1\\) and a\\_1")
  expect_equal(escaped("gdp\\_growth"), "gdp\\_growth")
  expect_equal(escaped("price_1 in $"), "price\\_1 in \\$")
  expect_equal(escaped("$5 and $6"), "\\$5 and \\$6")
  expect_equal(escaped("GDP ($) per capita ($)"), "GDP (\\$) per capita (\\$)")
  expect_equal(escaped("My_title \\label{tab:my_table}"), "My\\_title \\label{tab:my_table}")
  expect_equal(escaped("\\cite[p_1]{a_b} \\textbf{a_b}"), "\\cite[p_1]{a_b} \\textbf{a\\_b}")
  expect_equal(escaped(c("[x] y", "*z*")), c("{}[x] y", "{}*z*"))
})

test_that("escaping does not change numbers and formats of tinytable tables", {
  skip_if_not_installed("tinytable")
  local_project()
  tab = tinytable::tt(data.frame(a_1 = c("x_1", "y"), n = c(1.23456, NA), p = c(0.123, 0.5)))
  tab = tinytable::format_tt(tab, j = 2, digits = 2, num_fmt = "decimal")
  tab = tinytable::format_tt(tab, j = 3, fn = function(x) paste0(x * 100, "%"))
  tab = tinytable::format_tt(tab, replace = "-")
  store_table(tab, "a")
  expect_in_file("tables/a.tex", "x\\_1 & 1.23 & 12.3\\%")
  expect_in_file("tables/a.tex", "y & - & 50\\%")
})

test_that("tinytable tables are escaped in LaTeX", {
  skip_if_not_installed("tinytable")
  local_project()
  tab = tinytable::tt(data.frame("x_1" = c("gdp_growth", "$\\beta_1$")))
  store_table(tab, "a")
  expect_in_file("tables/a.tex", "x\\_1")
  expect_in_file("tables/a.tex", "gdp\\_growth")
  expect_in_file("tables/a.tex", "$\\beta_1$")
  store_table(tab, "b", escape = FALSE)
  expect_in_file("tables/b.tex", "gdp_growth")
  store_table(tab, "c.html")
  expect_in_file("tables/c.html", "gdp_growth")
})

test_that("a decimal comma in the R options does not change the file", {
  local_project()
  withr::local_options(OutDec = ",")
  store_table(data.frame(a = c(1.5, 2.25), b = c("x", "y")), "a.csv", digits = NULL)
  expect_equal(utils::read.csv(file.path("results", "tables", "a.csv"))$a, c(1.5, 2.25))
})

test_that("a clear error is shown if the file cannot be written", {
  local_project()
  dir.create(file.path("results", "tables", "a.tex"), recursive = TRUE)
  expect_error(store_table(data.frame(a = 1), "a"), "could not be stored")
})

test_that("escape only has an effect on tinytable tables in LaTeX", {
  skip_if_not_installed("tinytable")
  local_project()
  withr::local_options(paperready.hints = TRUE)
  tab = tinytable::tt(data.frame(a = "x_1"))
  suppressMessages(store_table(tab, "a"))
  expect_no_message(store_table(tab, "a", escape = FALSE))
  expect_message(store_table(tab, "a.html", escape = FALSE), "escape.*has no effect")
})

test_that("the error for .csv names the formats that fit to the table", {
  local_project()
  expect_error(store_table(knitr::kable(example_data, "latex"), "a.csv"), "Use \".tex\" instead", fixed = TRUE)
  expect_error(store_table(knitr::kable(example_data, "html"), "a.csv"), "Use \".html\" instead", fixed = TRUE)
  skip_if_not_installed("tinytable")
  expect_error(store_table(tinytable::tt(example_data), "a.csv"), "Use \".tex\" or \".html\" instead", fixed = TRUE)
})
