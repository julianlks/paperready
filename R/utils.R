# default settings for the paperready setup (dir has no default, the user has to choose the folder)
defaults = list(
  export = TRUE, 
  overwrite = TRUE, 
  hints = TRUE)


# get the setting for one of the variables
get_setting = function(name){
  getOption(paste0("paperready.", name), default = defaults[[name]]) 
}

# error message for required logical variables
not_logical = function(variable, name, call = parent.frame()){

  if (!identical(variable, TRUE) && !identical(variable, FALSE)){
  if (is.null(variable)){variable = "NULL"}
  cli::cli_abort(c(
    "{.arg {name}} must be {.code TRUE} or {.code FALSE}.",
    "x" = "You supplied {.val {variable}}."), 
    call = call)
  }
}  

# full path of the results folder for messages, the home folder is shortened to ~
full_path = function(dir){

  path = file.path(getwd(), dir)
  home = gsub("\\", "/", path.expand("~"), fixed = TRUE)

  if (startsWith(path, paste0(home, "/"))){path = paste0("~", substring(path, nchar(home) + 1))}

  path
}

# check if a folder was chosen in the setup, files must not be written without it
check_dir = function(call = parent.frame()){

  if (is.null(get_setting("dir"))){
    cli::cli_abort(c(
      "A folder must be chosen before files can be written.",
      "i" = "Choose any folder name at the top of your script, e.g. {.code paperready_setup(\"results\")}.",
      "i" = "Use {.code export = FALSE} for a preview without files."),
      call = call)
  }
}

# inform user once which LaTeX packages the exported tables need or should use (depends on the type of the table)
hint_latex_packages = function(type){

  if (identical(get_setting("hints"), TRUE)){
    if (type == "data frame"){
      cli::cli_inform(c(
        "i" = "For better spacing and lines in LaTeX, add {.code \\usepackage{{booktabs}}} and {.code \\usepackage{{makecell}}} to your document (optional)."),
        .frequency = "once", .frequency_id = "paperready_latex_packages")
    } else if (type == "tinytable"){
      cli::cli_inform(c(
        "i" = "To use tables from {.fun modelsummary} in LaTeX, add {.code \\usepackage{{tabularray}}} and {.code \\usepackage{{xcolor}}} to your document."),
        .frequency = "once", .frequency_id = "paperready_latex_tabularray")
    }
  }
}

# check if width and height settings are acceptable
check_numeric = function(variable, name, call = parent.frame()){

  if (!(is.numeric(variable) && length(variable) == 1 && is.finite(variable) && variable > 0)){
    cli::cli_abort(c(
      "{.arg {name}} must be a single positive number.",
      "x" = "You supplied {.val {variable}}."),
      call = call)
  }
}

# draw base R plot or ggplot 
draw_plot = function(plot){
  if (inherits(plot, "ggplot")){
    print(plot)
  } else{
    grDevices::replayPlot(plot)
  }
}

# open a pdf file for a plot
# pdf() cannot write characters such as the euro sign or Greek letters, quartz() (macOS) and cairo_pdf() can
open_pdf = function(file, width, height){

  devices = length(grDevices::dev.list())

  # a warning or an error only means that the device is not available
  if (isTRUE(capabilities("aqua"))){
    quartz = getExportedValue("grDevices", "quartz")
    suppressWarnings(try(quartz(file = file, type = "pdf", width = width, height = height), silent = TRUE))
  } else if (isTRUE(capabilities("cairo"))){
    suppressWarnings(try(grDevices::cairo_pdf(file, width = width, height = height), silent = TRUE))
  }

  # use pdf() if no device was opened
  if (length(grDevices::dev.list()) == devices){
    grDevices::pdf(file, width = width, height = height)
  }
}

# draw the plot in a temporary pdf or png file and return its path
draw_file = function(plot, width, height, ending){

  file = tempfile(fileext = ending)

  # plot window that is active now, it must be active again afterwards
  active = grDevices::dev.cur()

  if (ending == ".pdf"){
    open_pdf(file, width = width, height = height)
  } else {
    grDevices::png(file, width = width, height = height, res = 300, units = "in")
  }
  on.exit({
    grDevices::dev.off()
    if (active > 1){grDevices::dev.set(active)}
  })

  draw_plot(plot)

  file
}

# allowed file formats, the first one is used if name has no ending
formats = list(
  plot = c(".pdf", ".png"),
  table = c(".tex", ".html", ".csv"))

# check if name is in the right format, returns the name with ending and without spaces (type is "plot" or "table")
check_name = function(name, type, rm_spaces, call = parent.frame()){

  allowed = formats[[type]]

  # remove spaces at the edges (start, end, next to / and before the ending), replace all others with _
  original = name
  if (is.character(name) && identical(rm_spaces, TRUE)){
    name = gsub("^ +| +$", "", name)
    name = gsub(" */ *", "/", name)
    name = sub(" +([.][[:alnum:]]+)$", "\\1", name)
    name = gsub(" ", "_", name, fixed = TRUE)
  }

  # check if name is character (no NA_character_) of length 1, not empty, in right format, and is only stored in subfolders
  if (!is.character(name)){
    cli::cli_abort(c(
    "{.arg name} must be a character string.",
    "x" = "You supplied an object of class {.val {class(name)}}."),
    call = call)
  } else if (length(name) != 1){
    cli::cli_abort(c(
    "{.arg name} must have length 1.",
    "x" = "Your input has length {.val {length(name)}}."),
    call = call)
  } else if (is.na(name)){
    cli::cli_abort(c(
    "{.arg name} must not be {.code NA}.",
    "i" = "Please choose a non empty string."),
    call = call)
  } else if (name == ""){
    cli::cli_abort(c(
    "{.arg name} must not be empty."),
    call = call)
  } else if (endsWith(name, "/") || basename(name) %in% allowed){
    cli::cli_abort(c(
    "{.arg name} must end with the name of the file.",
    "x" = "You supplied {.val {name}}.",
    "i" = "For example: {.val {type}1{allowed[1]}}."),
    call = call)
  } else if (!tools::file_ext(name) %in% c(sub(".", "", allowed, fixed = TRUE), "")){
    cli::cli_abort(c(
    "{.arg name} must end with {.or {.val {allowed}}}.",
    "x" = "The name of your {type} ended with {.val .{tools::file_ext(name)}}.",
    "i" = "If no format is given, the {type} is exported as {.val {allowed[1]}}."),
    call = call)
  } else if (startsWith(name, "/") || grepl("..", name, fixed = TRUE) || grepl("\\", name, fixed = TRUE)){
    folder = paste(c(get_setting("dir"), paste0(type, "s")), collapse = "/")
    cli::cli_abort(c(
    "{.arg name} must be a relative path inside the {type}s folder.",
    "x" = "You supplied {.val {name}}.",
    "i" = "Use {.val /} to create subfolders within {.path {folder}}, e.g. {.val chapter1/{type}1{allowed[1]}}."),
    call = call)
  }

  # inform user if spaces were removed or replaced
  if (name != original){
    cli::cli_inform(c(
      "!" = "Spaces in {.arg name} were removed or replaced with _: {.val {name}}.",
      "i" = "If spaces should be kept, choose {.code rm_spaces = FALSE}."),
      .frequency = "once", .frequency_id = "remove_spaces")
  }

  # add the default ending if none was specified
  if (tools::file_ext(name) == ""){name = paste0(name, allowed[1])}

  name
}

# create the folders and return the path of the file (type is "plot" or "table")
build_path = function(name, type, overwrite){

  # the path of the folder following dir/plots or dir/tables (. if no subfolder was created)
  subfolder = dirname(name)

  # the whole path of the folder
  target = file.path(get_setting("dir"), paste0(type, "s"), subfolder)

  # hint if a new subfolder is created
  if (subfolder != "." && !dir.exists(target) && identical(get_setting("hints"), TRUE)){
    cli::cli_inform(c(
      "i" = "New subfolder created: {.path {target}}.",
      "i" = "If this was not intended, remove {.val /} from {.arg name}."))
  }

  # create the dirs
  dir.create(target, recursive = TRUE, showWarnings = FALSE)

  path = file.path(get_setting("dir"), paste0(type, "s"), name)

  # if overwrite = FALSE and the file exists, store a time-stamped version
  if (identical(overwrite, FALSE) && file.exists(path)){

    wd_versions = file.path(dirname(path), "versions")
    dir.create(wd_versions, recursive = TRUE, showWarnings = FALSE)

    file_name = tools::file_path_sans_ext(basename(path))
    ext = tools::file_ext(path)
    stamp = format(Sys.time(), "%Y-%m-%d_%H%M%S")
    path = file.path(wd_versions, paste0(file_name, "_", stamp, ".", ext))

    # if a version already exists, add counter
    counter = 2
    while (file.exists(path)){
      path = file.path(wd_versions, paste0(file_name, "_", stamp, "_", counter, ".", ext))
      counter = counter + 1
    }

    if (identical(get_setting("hints"), TRUE)){
      cli::cli_inform(c(
        "i" = "A file with this name already exists and {.code overwrite = FALSE}.",
        "i" = "The new version is stored in {.path {path}}."))
    }
  }

  path
}

# copy the finished temporary file to its final path
store_file = function(temp_file, path, type, call = parent.frame()){

  copied = suppressWarnings(file.copy(temp_file, path, overwrite = TRUE))

  if (!copied || dir.exists(path)){
    cli::cli_abort(c(
      "The {type} could not be stored in {.path {path}}.",
      "i" = "Check if the file is open in another program and if you are allowed to write in this folder."),
      call = call)
  }
}

# check if digits is a single whole number (0 is allowed) or NULL (no rounding)
check_digits = function(digits, call = parent.frame()){

  if (!is.null(digits) && !(is.numeric(digits) && length(digits) == 1 && is.finite(digits) && digits >= 0 && digits == round(digits))){
    cli::cli_abort(c(
      "{.arg digits} must be a single whole number (0 or larger) or {.code NULL}.",
      "x" = "You supplied {.val {digits}}.",
      "i" = "Use {.code digits = NULL} to export the numbers without rounding."),
      call = call)
  }
}

# turn numbers into text with a fixed number of digits, columns with only whole numbers get no digits
# digits = NULL keeps the numbers as they are
format_numbers = function(column, digits, leading_zero){

  if (is.null(digits)){

    # one by one, otherwise all numbers would get the same number of digits
    text = c()
    for (i in seq_along(column)){
      text[i] = format(column[i], digits = 15, scientific = FALSE, decimal.mark = ".")
    }

  } else {

    if (all(column == round(column), na.rm = TRUE)){
      digits = 0
    }

    # + 0 turns -0 into 0
    text = sprintf(paste0("%.", digits, "f"), round(column, digits) + 0)
  }

  # 0.357 becomes .357
  if (identical(leading_zero, FALSE)){
    text = sub("^(-?)0\\.", "\\1.", text)
  }

  text
}

# put a \ in front of special LaTeX characters or replace special HTML characters
escape_text = function(text, format){

  if (format == "latex"){
    text = gsub("\\", "\\textbackslash", text, fixed = TRUE)
    text = gsub("([#$%&_{}])", "\\\\\\1", text)
    text = gsub("\\textbackslash", "\\textbackslash{}", text, fixed = TRUE)
    text = gsub("^", "\\textasciicircum{}", text, fixed = TRUE)
    text = gsub("~", "\\textasciitilde{}", text, fixed = TRUE)
  } else {
    text = gsub("&", "&amp;", text, fixed = TRUE)
    text = gsub("<", "&lt;", text, fixed = TRUE)
    text = gsub(">", "&gt;", text, fixed = TRUE)
  }

  text
}

# undo the escaping of special LaTeX characters
unescape_text = function(text){

  text = gsub("\\\\([#$%&_{}])", "\\1", text)
  text = gsub("\\textasciicircum{}", "^", text, fixed = TRUE)
  text = gsub("\\textasciitilde{}", "~", text, fixed = TRUE)
  gsub("\\textbackslash{}", "\\", text, fixed = TRUE)
}

# tinytable escapes everything, bring back formulas ($...$ or \(...\)), LaTeX commands and characters that were already escaped
restore_latex = function(code){

  # "$5 and $6" and "GDP ($)" are no formulas, a formula ends before the next cell (&)
  keep = paste(
    "\\\\textbackslash\\{\\}\\\\[#$%&_{}]",
    "\\\\\\$(?![\\s)])(?:[^$&]|\\\\&)*?(?<!\\s)\\\\\\$(?!\\d)",
    "\\\\textbackslash\\{\\}\\(.*?\\\\textbackslash\\{\\}\\)",
    "\\\\textbackslash\\{\\}(?:label|ref|eqref|pageref|autoref|cref|Cref|cite[a-z]*|url|href|includegraphics)(?:\\[[^]]*\\])?\\\\\\{.*?\\\\\\}",
    sep = "|")

  for (i in seq_along(code)){

    # odd parts are normal text, even parts are formulas or commands
    parts = regmatches(code[i], gregexpr(keep, code[i], perl = TRUE), invert = NA)[[1]]

    for (j in seq_along(parts)){
      if (j %% 2 == 0){
        parts[j] = unescape_text(parts[j])
      } else {
        # other commands, e.g. \textbf{...}
        parts[j] = gsub("\\\\([{}])", "\\1", parts[j])
        parts[j] = gsub("\\textbackslash{}", "\\", parts[j], fixed = TRUE)
      }
    }

    code[i] = paste(parts, collapse = "")
  }

  # LaTeX would read a [ or * at the beginning of a row as an option and not as text
  sub("^([[*])", "{}\\1", code)
}

# turn \n into a line break inside the cell (align is "l" or "r")
break_lines = function(text, format, align){

  if (format == "latex"){
    kableExtra::linebreak(text, align = align)
  } else {
    gsub("\n", "<br>", text, fixed = TRUE)
  }
}

# build the LaTeX or HTML table (format is "latex" or "html"), numbers are right-aligned and text is left-aligned
build_table = function(table, is_number, format, escape){

  header = names(table)
  align = ifelse(is_number, "r", "l")

  # escape first, otherwise the commands for the line breaks would be escaped as well
  for (i in seq_along(table)){
    table[[i]] = as.character(table[[i]])
    if (identical(escape, TRUE)){table[[i]] = escape_text(table[[i]], format)}
    table[[i]] = break_lines(table[[i]], format, align = align[i])
  }

  # a * at the beginning of a row would be dropped by LaTeX
  if (format == "latex"){table[[1]] = sub("^\\*", "{}*", table[[1]])}

  if (identical(escape, TRUE)){header = escape_text(header, format)}
  for (i in seq_along(header)){
    header[i] = break_lines(header[i], format, align = align[i])
  }

  knitr::kable(table, format = format, booktabs = TRUE, escape = FALSE, row.names = FALSE,
               col.names = header, align = align, linesep = "")
}

# type of the table: "data frame", "kable", "tinytable" (modelsummary), "code" (LaTeX or HTML code, e.g. stargazer) or "unknown"
table_type = function(table){
  if (is.data.frame(table)){
    "data frame"
  } else if (inherits(table, "knitr_kable")){
    "kable"
  } else if (inherits(table, "tinytable")){
    "tinytable"
  } else if (is.character(table) && any(grepl("\\\\begin\\{(tabular|longtable|tblr|talltblr|longtblr)|<table", table))){
    "code"
  } else {
    "unknown"
  }
}

# format of a finished table: "latex" or "html" (a tinytable can be exported as both)
table_format = function(table, type){
  if (type == "kable"){
    attr(table, "format")
  } else if (type == "tinytable"){
    c("latex", "html")
  } else if (any(grepl("<table", table, fixed = TRUE))){
    "html"
  } else {
    "latex"
  }
}

# LaTeX or HTML code of a finished table
finished_table = function(table, type, format, escape){

  # modelsummary does not escape names such as gdp_growth, they would give an error in LaTeX
  escape_names = type == "tinytable" && format == "latex" && identical(escape, TRUE)

  if (escape_names){table = tinytable::format_tt(table, escape = TRUE)}
  if (type == "tinytable"){table = tinytable::save_tt(table, output = format)}

  code = unlist(strsplit(enc2utf8(as.character(table)), "\n", fixed = TRUE))

  if (escape_names){code = restore_latex(code)}

  if (format == "latex"){code = remove_table_environment(code)}

  code
}

# remove \begin{table} and \end{table}, so that title and label can be added in the LaTeX document
# if the table already has a title or label, nothing is changed
remove_table_environment = function(code){

  has_title = any(grepl("\\\\(caption|label)\\{[^}]|caption=\\{", code))
  n_tables = sum(grepl("\\begin{table}", code, fixed = TRUE))

  if (!has_title && n_tables == 1){
    environment = grepl("^\\s*\\\\(begin|end)\\{table\\}", code)
    centering = grepl("^\\s*\\\\centering\\s*$", code)
    empty_title = grepl("^\\s*\\\\(caption|label)\\{\\}\\s*$", code)
    code = code[!environment & !centering & !empty_title]
  }

  code
}

# define the LaTeX commands of booktabs and makecell in case the packages are not loaded
# \providecommand has no effect if the packages are loaded
add_latex_commands = function(code){

  commands = c(
    "\\providecommand{\\toprule}{\\hline}",
    "\\providecommand{\\midrule}{\\hline}",
    "\\providecommand{\\bottomrule}{\\hline}")

  if (grepl("\\makecell", code, fixed = TRUE)){
    commands = c(commands, "\\providecommand{\\makecell}[2][c]{\\begin{tabular}[c]{@{}#1@{}}#2\\end{tabular}}")
  }

  paste(c(commands, code), collapse = "\n")
}

# complete HTML page around the table, needed for umlauts (and for the horizontal lines if add_lines = TRUE)
html_page = function(table, add_lines){

  # some finished tables are already a complete page
  if (any(grepl("<html", table, fixed = TRUE))){return(as.character(table))}

  style = c()
  if (identical(add_lines, TRUE)){
    style = c(
      "<style>",
      "table {border-collapse: collapse; border-top: 2px solid; border-bottom: 2px solid;}",
      "thead {border-bottom: 1px solid;}",
      "th, td {padding: 4px 12px;}",
      "</style>")
  }

  c("<!DOCTYPE html>",
    "<html>",
    "<head>",
    "<meta charset=\"utf-8\">",
    style,
    "</head>",
    "<body>",
    as.character(table),
    "</body>",
    "</html>")
}

# show a HTML table in the viewer (or in the browser if there is no viewer)
show_table = function(table, add_lines){

  file = tempfile(fileext = ".html")
  writeLines(enc2utf8(html_page(table, add_lines)), file, useBytes = TRUE)

  viewer = getOption("viewer")
  if (is.function(viewer)){
    viewer(file)
  } else if (interactive()){
    utils::browseURL(file)
  }

  invisible(NULL)
}
