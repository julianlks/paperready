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

  # check if table is either a data frame or a kable
  is_kable = inherits(table, "knitr_kable")

  if (!is.data.frame(table) && !is_kable){
    table_input = deparse1(substitute(table))
    cli::cli_abort(c(
      "{.arg table} must be a data frame or a kable table.",
      "x" = "{.code {table_input}} is of class {.val {class(table)}}.",
      "i" = "A matrix can be converted with {.code as.data.frame()}."))
  }

  if (is_kable){

    # check if the format of the kable fits to the ending, a kable cannot be converted
    kable_format = attr(table, "format")
    needed_format = c(tex = "latex", html = "html", csv = "csv")[[ext]]

    if (ext == "csv"){
      cli::cli_abort(c(
        "A kable table cannot be exported as {.val .csv}.",
        "i" = "Pass the data frame instead of the kable table."))
    } else if (!identical(kable_format, needed_format)){
      cli::cli_abort(c(
        "The format of the kable table must match the ending of {.arg name}.",
        "x" = "The table has the format {.val {kable_format}}, but {.arg name} ends with {.val .{ext}}.",
        "i" = "Create the table with {.code kable(..., format = \"{needed_format}\")} or change the ending."))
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

  if (is_kable){

    # hint if arguments were specified that have no effect on a kable
    ignored = c("digits", "leading_zero", "escape")[c(!missing(digits), !missing(leading_zero), !missing(escape))]

    if (length(ignored) > 0 && identical(get_setting("hints"), TRUE)){
      cli::cli_inform(c(
        "i" = "{.arg {ignored}} {?has/have} no effect, because {.arg table} is already a kable table."))
    }

    # read the number of columns from the finished table
    n_columns = count_columns(table)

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

    n_columns = ncol(table)
  }

  # warn if the table is too wide for the AEA guidelines
  if (isTRUE(n_columns > 9)){
    cli::cli_warn(c(
      "The table has {n_columns} columns.",
      "i" = "The AEA guidelines allow at most 9 columns, including the row labels."))
  }

  if (identical(export, TRUE)){

    # create the folders and the path (time-stamped version if overwrite = FALSE)
    path = build_path(name, type = "table", overwrite = overwrite)

    # store csv, tex or html
    if (ext == "csv"){
      utils::write.csv(table, path, row.names = FALSE, quote = which(!is_number), fileEncoding = "UTF-8")
    } else {
      if (!is_kable){
        table = build_table(table, is_number = is_number, format = c(tex = "latex", html = "html")[[ext]], escape = escape)
      }
      if (ext == "tex" && !is_kable){hint_latex_packages()}
      # remove the empty line that kable adds at the top
      if (ext == "tex"){table = sub("^\n+", "", as.character(table))}
      if (ext == "html"){table = html_page(table, add_lines = !is_kable)}
      writeLines(enc2utf8(as.character(table)), path, useBytes = TRUE)
    }

  } else {

    # preview: LaTeX code of a kable in the console, everything else in the viewer
    if (is_kable && ext == "tex"){
      cat(table, sep = "\n")
    } else {
      if (!is_kable){
        table = build_table(table, is_number = is_number, format = "html", escape = escape)
      }
      show_table(table, add_lines = !is_kable)
    }
  }

  invisible(NULL)
}
