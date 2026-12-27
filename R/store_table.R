#' Export a table
#'
#' Saves a data frame or a finished table as LaTeX, HTML or CSV file.
#'
#' @details
#' Only data frames and tibbles are formatted, using `digits`, `leading_zero`
#' and `escape`. All other tables are already finished and exported unchanged.
#' Only `escape` also works for `.tex` files of tables from `modelsummary()`,
#' where formulas such as `$x_1$` are kept.
#'
#' Possible formats:
#'
#' * data frames and tibbles: `.tex`, `.html`, `.csv`
#' * `modelsummary()` and `tinytable::tt()`: `.tex`, `.html`
#' * `kable()`, `stargazer()` and other LaTeX or HTML code: `.tex` or `.html`,
#'   depending on how the table was created
#'
#' @section Use in LaTeX:
#' The file contains only the table. Add title and label in your document:
#'
#' ```
#' \begin{table}
#'   \centering
#'   \caption{My title}
#'   \label{tab:table1}
#'   \input{results/tables/table1.tex}
#' \end{table}
#' ```
#'
#' If a finished table already has a title or label, use only `\input{}`.
#'
#' Use `\n` for a line break in a cell of a data frame.
#'
#' LaTeX packages:
#'
#' * data frames: none required, `booktabs` and `makecell` recommended
#' * `modelsummary()`: `tabularray`, `xcolor`
#'
#' @section Versions:
#' If `overwrite = FALSE` and the file already exists, the existing file is not
#' changed. The new version gets a time stamp and is stored in a folder
#' `versions`, which is created next to the existing file:
#'
#' * existing file: `results/tables/table1.tex`
#' * new version: `results/tables/versions/table1_2026-12-27_104500.tex`
#'
#' The same applies to subfolders, e.g.
#' `results/tables/chapter1/versions/`.
#'
#' @param table A data frame or a finished table (see Details).
#' @param name Name of the file. The ending (`.tex`, `.html` or `.csv`) sets the
#'   format, without an ending the table is stored as `.tex`. Use `/` to create
#'   a subfolder within `results/tables/`, e.g. `"chapter1/table1"`.
#' @param digits Number of decimal places, or `NULL` for no rounding. Columns
#'   with whole numbers are always shown without decimal places.
#' @param leading_zero If `FALSE`, the zero in front of the decimal point is
#'   removed (`.357` instead of `0.357`).
#' @param escape If `TRUE`, special characters such as `%` and `&` are shown
#'   correctly in LaTeX and HTML. Use `FALSE` if the table contains LaTeX code,
#'   e.g. formulas.
#' @param export If `TRUE`, the file is written. If `FALSE`, the table is only
#'   shown. The default is set in [paperready_setup()].
#' @param overwrite If `TRUE`, an existing file is overwritten. If `FALSE`, a
#'   new version is stored (see below). The default is set in
#'   [paperready_setup()].
#' @param rm_spaces If `TRUE`, spaces in `name` are replaced with `_`. Spaces at
#'   the start, at the end and next to `/` are removed.
#'
#' @return No return value, called to store or show the table.
#'
#' @seealso [store_plot()], [paperready_setup()]
#'
#' @examples
#' \dontshow{old = setwd(tempdir())}
#' # choose the folder once at the top of your script
#' paperready_setup("results")
#'
#' # data frame, stored as .tex by default
#' store_table(mtcars, "cars")
#'
#' # other formats
#' store_table(mtcars, "cars.html")
#' store_table(mtcars, "cars.csv")
#'
#' # one decimal place, no leading zero
#' store_table(mtcars, "cars", digits = 1, leading_zero = FALSE)
#'
#' # in a subfolder
#' store_table(mtcars, "chapter1/cars")
#'
#' # only show a preview
#' store_table(mtcars, "cars", export = FALSE)
#'
#' # kable table
#' my_table = knitr::kable(mtcars, format = "latex", booktabs = TRUE)
#' store_table(my_table, "cars_kable")
#'
#' # regression tables
#' my_model = lm(mpg ~ hp, data = mtcars)
#' @examplesIf requireNamespace("modelsummary", quietly = TRUE)
#' # with modelsummary
#' library(modelsummary)
#' my_table = modelsummary(my_model)
#' store_table(my_table, "regression_modelsummary")
#' @examplesIf requireNamespace("stargazer", quietly = TRUE)
#' # with stargazer
#' library(stargazer)
#' my_table = stargazer(my_model)
#' store_table(my_table, "regression_stargazer")
#' @examples
#' \dontshow{setwd(old)}
#'
#' @export
store_table = function(table, name, digits = 3, leading_zero = TRUE, escape = TRUE, export = get_setting("export"), overwrite = get_setting("overwrite"), rm_spaces = TRUE){

  # check if export is TRUE or FALSE
  not_logical(variable = export, "export")

  # check if a folder was chosen
  if (identical(export, TRUE)){check_dir()}

  # check if overwrite is TRUE or FALSE
  not_logical(variable = overwrite, "overwrite")

  # check if rm_spaces is TRUE or FALSE
  not_logical(variable = rm_spaces, "rm_spaces")

  # check if leading_zero is TRUE or FALSE
  not_logical(variable = leading_zero, "leading_zero")

  # check if escape is TRUE or FALSE
  not_logical(variable = escape, "escape")

  # check if digits is a whole number or NULL
  check_digits(digits)

  # check if name is in the right format, replace spaces and add the ending
  name = check_name(name, type = "table", rm_spaces = rm_spaces)
  ext = tools::file_ext(name)

  # check if table is a data frame or a finished table (kable, tinytable from modelsummary, code from stargazer)
  type = table_type(table)
  is_finished = type != "data frame"

  if (type == "unknown"){
    table_input = deparse1(substitute(table))
    cli::cli_abort(c(
      "{.arg table} must be a data frame or a finished table.",
      "x" = "{.code {table_input}} is of class {.val {class(table)}}.",
      "i" = "Create a finished table with {.fun modelsummary}, {.fun stargazer} or {.fun kable}."))
  }

  if (is_finished){

    # check if the format of the table fits to the ending, a finished table cannot be converted
    formats_table = table_format(table, type)
    needed_format = c(tex = "latex", html = "html", csv = "csv")[[ext]]

    if (ext == "csv"){
      endings = c(latex = ".tex", html = ".html")[formats_table]
      cli::cli_abort(c(
        "A finished table cannot be exported as {.val .csv}.",
        "i" = "Use {.or {.val {endings}}} instead or pass a data frame."))
    } else if (!needed_format %in% formats_table){
      argument = if (type == "kable") "format" else "type"
      cli::cli_abort(c(
        "The format of the finished table must match the ending of {.arg name}.",
        "x" = "The table has the format {.val {formats_table}}, but {.arg name} ends with {.val .{ext}}.",
        "i" = "Create the table with {.code {argument} = \"{needed_format}\"} or change the ending."))
    }

  } else {

    # check if the table is empty
    if (nrow(table) == 0 || ncol(table) == 0){
      cli::cli_abort(c(
        "{.arg table} must have at least one row and one column.",
        "x" = "Your table has {nrow(table)} row{?s} and {ncol(table)} column{?s}."))
    }

    # check if every column has one value per cell
    nested = c()
    for (i in seq_along(table)){
      if (is.list(table[[i]]) || !is.null(dim(table[[i]]))){nested = c(nested, names(table)[i])}
    }

    if (length(nested) > 0){
      cli::cli_abort(c(
        "Every column of {.arg table} must have a single value per cell.",
        "x" = "This is not the case for {.val {nested}}."))
    }
  }

  if (is_finished){

    # hint if arguments were specified that have no effect on a finished table (escape works for tinytable in LaTeX)
    ignored = c("digits", "leading_zero", "escape")[c(!missing(digits), !missing(leading_zero), !missing(escape) && !(type == "tinytable" && ext == "tex"))]

    if (length(ignored) > 0 && identical(get_setting("hints"), TRUE)){
      cli::cli_inform(c(
        "i" = "{.arg {ignored}} {?has/have} no effect, because {.arg table} is already a {if (type == 'kable') 'kable' else 'finished'} table."))
    }

  } else {

    # use row names as first column, automatic row numbers (1, 2, 3, ...) are dropped
    row_names = attr(table, "row.names")
    table = as.data.frame(table)

    if (is.character(row_names)){
      table = cbind(row_names, table)
      names(table)[1] = ""
    }

    # check which columns are numbers and format them
    is_number = c()
    for (i in seq_along(table)){
      is_number[i] = is.numeric(table[[i]])
      if (is_number[i]){
        table[[i]] = format_numbers(table[[i]], digits = digits, leading_zero = leading_zero)
      }
    }
  }

  if (identical(export, TRUE)){

    # write the table to a temporary file first, an error must not damage an existing file
    temp_file = tempfile(fileext = paste0(".", ext))

    # csv, tex or html
    if (ext == "csv"){
      utils::write.csv(table, temp_file, row.names = FALSE, quote = which(!is_number), fileEncoding = "UTF-8")
    } else {
      if (is_finished){
        table = finished_table(table, type = type, format = needed_format, escape = escape)
      } else {
        table = build_table(table, is_number = is_number, format = c(tex = "latex", html = "html")[[ext]], escape = escape)
      }
      if (ext == "tex"){
        hint_latex_packages(type)
        # remove the empty line that kable adds at the top
        table = sub("^\n+", "", paste(table, collapse = "\n"))
        if (!is_finished){table = add_latex_commands(table)}
      } else {
        table = html_page(table, add_lines = !is_finished)
      }
      writeLines(enc2utf8(as.character(table)), temp_file, useBytes = TRUE)
    }

    # create the folders and the path (time-stamped version if overwrite = FALSE)
    path = build_path(name, type = "table", overwrite = overwrite)

    store_file(temp_file, path, type = "table")

  } else {

    # preview: finished LaTeX code in the console, everything else in the viewer
    if (is_finished && ext == "tex" && type != "tinytable"){
      cat(finished_table(table, type = type, format = "latex", escape = escape), sep = "\n")
    } else {
      if (is_finished){
        table = finished_table(table, type = type, format = "html", escape = escape)
      } else {
        table = build_table(table, is_number = is_number, format = "html", escape = escape)
      }
      show_table(table, add_lines = !is_finished)
    }
  }

  invisible(NULL)
}
