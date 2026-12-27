store_plot = function(plot, name, width = 7, height = width / 1.618, export = get_setting("export"), overwrite = get_setting("overwrite"), rm_spaces = TRUE){

  # check if export is TRUE or FALSE
  not_logical(variable = export, "export")
  
  # check if overwrite is TRUE or FALSE 
  not_logical(variable = overwrite, "overwrite")

  # check if rm_spaces is TRUE or FALSE
  not_logical(variable = rm_spaces, "rm_spaces")
  
  # check if name is character (no NA_character_) of length 1, not empty, in right format, and is only stored in subfolders
  if (!is.character(name)){
    cli::cli_abort(c(
    "{.arg name} must be a character string.",
    "x" = "You supplied an object of class {.val {class(name)}}."))
  } else if (length(name) != 1){
    cli::cli_abort(c(
    "{.arg name} must have length 1.",
    "x" = "Your input has length {.val {length(name)}}."))
  } else if (is.na(name)){
    cli::cli_abort(c(
    "{.arg name} must not be {.code NA}.",
    "i" = "Please choose a non empty string."))
  } else if (name == ""){
    cli::cli_abort(c(
    "{.arg name} must not be empty."))
  } else if(!tools::file_ext(name) %in% c("pdf", "png", "")){
    cli::cli_abort(c(
    "{.arg name} must end with either {.val .png} or {.val .pdf}.",
    "x" = "The name of your plot ended with {.val .{tools::file_ext(name)}}.",
    "i" = "If no format is given, the plot is exported as {.val .pdf}."))
  } else if (startsWith(name, "/") || grepl("..", name, fixed = TRUE) || grepl("\\", name, fixed = TRUE)){
    show_dir = get_setting("dir")
    cli::cli_abort(c(
    "{.arg name} must be a relative path inside the plots folder.",
    "x" = "You supplied {.val {name}}.",
    "i" = "Use {.val /} to create subfolders within {.path {show_dir}/plots} i.e. {.val chapter1/fig1}."))
  }

  # replace spaces with _
  if (grepl(" ", name, fixed = TRUE) && identical(rm_spaces, TRUE)){
    name = gsub(" ", "_", name, fixed = TRUE)
    cli::cli_inform(c(
      "!" = "Spaces in {.arg name} were replaced with _: {.val {name}}.",
      "i" = "If spaces should be kept, choose {.code rm_spaces = FALSE}."), 
      .frequency = "once", .frequency_id = "remove_spaces")
    }

  # check if plot is either ggplot or base R
  if (!inherits(plot, "ggplot") && !inherits(plot, "recordedplot")){
    plot_input = deparse1(substitute(plot))
    cli::cli_abort(c(
      "{.arg plot} must be a ggplot or a recorded base R plot.",
      "x" = "{.code {plot_input}} is of class {.val {class(plot)}}.",
      "i" = "For a ggplot, save it first: {.code my_plot = ggplot(...)}.",
      "i" = "For a base R plot, draw it first, then save it: {.code my_plot = recordPlot()}.",
      "i" = "Then pass it: {.code store_plot(my_plot, ...)}."))
  }

  # check if width is numeric and acceptable
  check_numeric(variable = width, name = "width")

  #check if height is numeric and acceptable
  check_numeric(variable = height, name = "height")

  # message user about settings 
  hint_no_setup()

  if (identical(export, TRUE)){

    # the path of the folder following dir/plots (. if no subfolder was created)
    subfolder = dirname(name)
    
    #the whole path of the folder 
    target = file.path(get_setting("dir"), "plots", subfolder)

    # hint if a new subfolder is created
    if (subfolder != "." && !dir.exists(target) && identical(get_setting("hints"), TRUE)){
      cli::cli_inform(c(
        "i" = "New subfolder created: {.path {target}}.",
        "i" = "If this was not intended, remove {.val /} from {.arg name}."))
    }

    # create the dirs
    dir.create(target, recursive = TRUE, showWarnings = FALSE)

    if(!endsWith(name, ".pdf") && !endsWith(name, ".png")){name = paste0(name, ".pdf")}

    # construct the path with the ending whenever .pdf was not specified 
    path = file.path(get_setting("dir"), "plots", name)

    # if overwrite = FALSE and the file exists, store a time-stamped version
    if (identical(overwrite, FALSE) && file.exists(path)){

      wd_versions = file.path(dirname(path), "versions")
      dir.create(wd_versions, recursive = TRUE, showWarnings = FALSE)

      plot_name = tools::file_path_sans_ext(basename(path))
      ext = tools::file_ext(path)
      stamp = format(Sys.time(), "%Y-%m-%d_%H%M%S")
      path = file.path(wd_versions, paste0(plot_name, "_", stamp, ".", ext))

      # if a version already exists, add counter 
      counter = 2
      while (file.exists(path)){
        path = file.path(wd_versions, paste0(plot_name, "_", stamp, "_", counter, ".", ext))
        counter = counter + 1
      }

      if (identical(get_setting("hints"), TRUE)){
        cli::cli_inform(c(
          "i" = "A file with this name already exists and {.code overwrite = FALSE}.",
          "i" = "The new version is stored in {.path {path}}."))
      }
    }

    # store pdf or png
    if(endsWith(path, ".pdf")){
      grDevices::pdf(path, width = width, height = height)
      on.exit(grDevices::dev.off())
    } else {
      grDevices::png(path, width = width, height = height, res = 300, units = "in")
      on.exit(grDevices::dev.off())
    }

    # store either ggplot or base R plot 
    
    draw_plot(plot)
  } else{
    draw_plot(plot)
  }
}    