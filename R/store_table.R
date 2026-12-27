#' Export a table
#'
#' Saves a data frame or a finished table as LaTeX, HTML or CSV file. Folders,
#' file names and versions are handled automatically.
#'
#' @details
#' The type of the table is detected automatically:
#'
#' | Input | Treatment | Endings |
#' |---|---|---|
#' | data frame or tibble | formatted with horizontal lines | `.tex`, `.html`, `.csv` |
#' | [knitr::kable()], also with `kableExtra` | exported as it is | format of the kable |
#' | `modelsummary::modelsummary()` or `tinytable::tt()` | exported as it is | `.tex`, `.html` |
#' | `stargazer::stargazer()` or other LaTeX or HTML code | exported as it is | format of the code |
#'
#' Regression models cannot be passed directly. Create the table first, e.g.
#' with `modelsummary()`, and choose standard errors, stars and labels there.
#'
#' **Data frames:** numbers are rounded to `digits` decimal places, columns that
#' only contain whole numbers are shown without decimal places. Row names are
#' used as first column, automatic row numbers are dropped. Use `\n` for a line
#' break inside a cell or a column name.
#'
#' **Finished tables:** `digits`, `leading_zero` and `escape` have no effect.
#'
#' The defaults (three digits, horizontal lines only, leading zero) are
#' conventions of this package. They are inspired by the style guide of the
#' American Economic Review, but do not guarantee that a table complies with it.
#'
#' @section Use in LaTeX:
#' The files contain only the table itself, so title and label are added in the
#' LaTeX document:
#'
#' ```
#' \begin{table}
#'   \centering
#'   \caption{My title}
#'   \label{tab:my_table}
#'   \input{results/tables/my_table.tex}
#' \end{table}
#' ```
#'
#' If a finished table already has a title or a label, its `table` environment
#' is kept. Include it with `\input{}` only.
#'
#' Required LaTeX packages:
#'
#' * data frames: `booktabs`, and `makecell` for line breaks in cells
#' * `modelsummary` tables: `tabularray` and `xcolor`. If the table has a note
#'   about significance stars, also use `\usepackage[T1]{fontenc}`.
#' * kable tables: depends on the options, e.g. `booktabs`
#'
#' @section Versions:
#' If `overwrite = FALSE` and the file already exists, the existing file is not
#' changed. The new version is stored in the subfolder `versions` with a time
#' stamp, e.g. `versions/table1_2026-12-27_104500.tex`.
#'
#' @param table A data frame or a finished table (see Details).
#' @param name Name of the file. The ending (`.tex`, `.html` or `.csv`) sets the
#'   format, without an ending the table is stored as `.tex`. Use `/` to create
#'   subfolders, e.g. `"chapter1/table1"`.
#' @param digits Number of decimal places for data frames, also in CSV files.
#'   Use `NULL` to export the numbers without rounding.
#' @param leading_zero If `FALSE`, the zero in front of the decimal point is
#'   removed (`.357` instead of `0.357`).
#' @param escape If `TRUE`, special characters such as `%`, `_` and `&` are
#'   escaped, so that they are shown correctly in LaTeX and HTML. Use `FALSE` if
#'   the table contains LaTeX code, e.g. formulas.
#' @param export If `TRUE`, the file is written. If `FALSE`, the table is only
#'   shown as a preview in the viewer. The LaTeX code of kable and `stargazer`
#'   tables is shown in the console. The default is set in
#'   [paperready_setup()].
#' @param overwrite If `TRUE`, an existing file is overwritten. If `FALSE`, a
#'   new version is stored (see below). The default is set in
#'   [paperready_setup()].
#' @param rm_spaces If `TRUE`, spaces in `name` are replaced with `_`, because
#'   they often cause problems in LaTeX.
#'
#' @return `NULL`, invisibly. The function is called to write the file or to
#'   show the table.
#'
#' @seealso [store_plot()], [paperready_setup()]
#'
#' @examples
#' # files are stored in the working directory, here in a temporary folder
#' old = setwd(tempdir())
#'
#' my_table = data.frame(
#'   Variable = c("Miles per gallon", "Weight\n(1,000 lbs)"),
#'   Mean = c(mean(mtcars$mpg), mean(mtcars$wt)),
#'   N = c(32, 32)
#' )
#'
#' # stored in results/tables/summary.tex
#' store_table(my_table, "summary")
#'
#' # other formats and digits
#' store_table(my_table, "summary.html")
#' store_table(my_table, "summary.csv", digits = 1)
#'
#' # finished kable table
#' my_kable = knitr::kable(my_table, format = "latex", booktabs = TRUE)
#' store_table(my_kable, "chapter1/summary")
#'
#' \dontrun{
#' # regression table
#' my_model = lm(mpg ~ hp, data = mtcars)
#' my_table = modelsummary::modelsummary(my_model)
#' store_table(my_table, "regression")
#' }
#'
#' setwd(old)
#'
#' @export
store_table = function(table, name, digits = 3, leading_zero = TRUE, escape = TRUE, export = get_setting("export"), overwrite = get_setting("overwrite"), rm_spaces = TRUE){

  # check if export is TRUE or FALSE
  not_logical(variable = export, "export")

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
      "i" = "Finished tables can be created with {.fun kable}, {.fun modelsummary} or {.fun stargazer}.",
      "i" = "For a regression, create the table first: {.code my_table = modelsummary(my_model)}.",
      "i" = "A matrix can be converted with {.code as.data.frame()}."))
  }

  if (is_finished){

    # check if the format of the table fits to the ending, a finished table cannot be converted
    formats_table = table_format(table, type)
    needed_format = c(tex = "latex", html = "html", csv = "csv")[[ext]]

    if (ext == "csv"){
      cli::cli_abort(c(
        "A finished table cannot be exported as {.val .csv}.",
        "i" = "Pass a data frame instead."))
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

  # message user about settings
  hint_no_setup()

  if (is_finished){

    # hint if arguments were specified that have no effect on a finished table
    ignored = c("digits", "leading_zero", "escape")[c(!missing(digits), !missing(leading_zero), !missing(escape))]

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

    # create the folders and the path (time-stamped version if overwrite = FALSE)
    path = build_path(name, type = "table", overwrite = overwrite)

    # store csv, tex or html
    if (ext == "csv"){
      utils::write.csv(table, path, row.names = FALSE, quote = which(!is_number), fileEncoding = "UTF-8")
    } else {
      if (is_finished){
        table = finished_table(table, type = type, format = needed_format)
      } else {
        table = build_table(table, is_number = is_number, format = c(tex = "latex", html = "html")[[ext]], escape = escape)
      }
      if (ext == "tex"){
        hint_latex_packages(type)
        # remove the empty line that kable adds at the top
        table = sub("^\n+", "", paste(table, collapse = "\n"))
      } else {
        table = html_page(table, add_lines = !is_finished)
      }
      writeLines(enc2utf8(as.character(table)), path, useBytes = TRUE)
    }

  } else {

    # preview: finished LaTeX code in the console, everything else in the viewer
    if (is_finished && ext == "tex" && type != "tinytable"){
      cat(finished_table(table, type = type, format = "latex"), sep = "\n")
    } else {
      if (is_finished){
        table = finished_table(table, type = type, format = "html")
      } else {
        table = build_table(table, is_number = is_number, format = "html", escape = escape)
      }
      show_table(table, add_lines = !is_finished)
    }
  }

  invisible(NULL)
}
