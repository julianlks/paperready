# default settings for the paperready setup
defaults = list(
  export = TRUE, 
  dir = "results", 
  style = "aea", 
  overwrite = TRUE, 
  hints = TRUE)


# get the setting for one of the variables
get_setting = function(name){
  getOption(paste0("paperready.", name), default = defaults[[name]]) 
}

# error message for required logical variables
not_logical = function(variable, name, call = parent.frame()){

  if (!identical(variable, TRUE) && !identical(variable, FALSE)){
  cli::cli_abort(c(
    "{.arg {name}} must be {.code TRUE} or {.code FALSE}.",
    "x" = "You supplied {.val {variable}}."), 
    call = call)
  }
}  

# check if the setup chunk ran 
setup_done = function(){
  isTRUE(getOption("paperready.setup"))
}

# inform user whenever no setup chunk ran and hints are TRUE
hint_no_setup = function(){
  
  if(identical(get_setting("hints"), TRUE) && identical(setup_done(), FALSE)){

    cli::cli_inform(c(
      "i" = "No setup chunk found.",
      "i" = "Using default settings, unless otherwise stated in {.fun store_plot} or {.fun store_table}.",
      "i" = "Unless {.code export = FALSE}, exported files are stored in {.path results} with subfolders for tables and plots."),
      .frequency = "once", .frequency_id = "paperready_no_setup")
  }
}

# check if width and height settings are acceptable
check_numeric = function(variable, name, call = parent.frame()){

  if (!(is.numeric(variable) && length(variable) == 1 && !is.na(variable) && variable > 0)){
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

# check if name is in the right format 
check_name = function(name, rm_spaces, call = parent.frame()){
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
  } else if(!tools::file_ext(name) %in% c("pdf", "png", "")){
    cli::cli_abort(c(
    "{.arg name} must end with either {.val .png} or {.val .pdf}.",
    "x" = "The name of your plot ended with {.val .{tools::file_ext(name)}}.",
    "i" = "If no format is given, the plot is exported as {.val .pdf}."), 
    call = call)
  } else if (startsWith(name, "/") || grepl("..", name, fixed = TRUE) || grepl("\\", name, fixed = TRUE)){
    show_dir = get_setting("dir")
    cli::cli_abort(c(
    "{.arg name} must be a relative path inside the plots folder.",
    "x" = "You supplied {.val {name}}.",
    "i" = "Use {.val /} to create subfolders within {.path {show_dir}/plots} i.e. {.val chapter1/fig1}."), 
    call = call)
  }

  # replace spaces with _
  if (grepl(" ", name, fixed = TRUE) && identical(rm_spaces, TRUE)){
    name = gsub(" ", "_", name, fixed = TRUE)
    cli::cli_inform(c(
      "!" = "Spaces in {.arg name} were replaced with _: {.val {name}}.",
      "i" = "If spaces should be kept, choose {.code rm_spaces = FALSE}."), 
      .frequency = "once", .frequency_id = "remove_spaces")
    }
}
