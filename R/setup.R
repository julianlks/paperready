paperready_setup = function(export = TRUE, dir = "results", style = "aea", overwrite = TRUE, hints = TRUE){
  
  # check if export is TRUE or FALSE
  not_logical(variable = export, name = "export") 

  # check if dir is character (not NA_character_) of length 1 and not empty
  if (!is.character(dir)){
    cli::cli_abort(c(
    "{.arg dir} must be a character string.",
    "x" = "You supplied an object of class {.val {class(dir)}}."))
  } else if (length(dir) != 1){
    cli::cli_abort(c(
    "{.arg dir} must have length 1.",
    "x" = "Your input has length {.val {length(dir)}}."))
  } else if (is.na(dir)){
    cli::cli_abort(c(
    "{.arg dir} must not be {.code NA}.",
    "i" = "Please choose a non empty string."))
  } else if (dir == ""){
    cli::cli_abort(c(
    "{.arg dir} must not be empty."))
  } else if (grepl("/", dir, fixed = TRUE) || grepl("\\", dir, fixed = TRUE)){
    cli::cli_abort(c(
    "{.arg dir} must be a single folder name without subfolders.",
    "x" = "You supplied {.val {dir}}.",
    "i" = "To use subfolders, add them to {.arg name} in {.fun store_plot} or {.fun store_table}."))
  }

  # check if style is aea
  if (!identical(style, "aea")){
    cli::cli_abort(c(
    "{.arg style} currently only supports {.val aea}, the guidelines of the American Economic Association.",
    "x" = "You supplied {.val {style}}."))
  }

  # check if overwrite is TRUE or FALSE
  not_logical(variable = overwrite, name = "overwrite")

  #check if hints is TRUE or FALSE
  not_logical(variable = hints, name = "hints")
  
  options(
    paperready.export = export,
    paperready.dir = dir,
    paperready.style = style,
    paperready.overwrite = overwrite,
    paperready.hints = hints,
    
    # check if the setup ran
    paperready.setup = TRUE
  )
  
  if (identical(hints, TRUE)){

    # current settings 
    settings = list(export = export, dir = dir, style = style,
                    overwrite = overwrite, hints = hints)

    # collect all settings that differ from the default
    setup_changes = list()

    for (name in names(defaults)){
      if (!identical(settings[[name]], defaults[[name]])){
        setup_changes[[name]] = settings[[name]]
      }
    }

    # message if all settings correspond to default
    if (length(setup_changes) == 0){
      cli::cli_inform(c(
        "i" = "Using default settings.",
        "i" = "Results are stored in {.path {dir}} with subfolders for tables and plots.",
        "i" = "Existing files are overwritten. Use {.code overwrite = FALSE} to keep them."))
    
    # message whenever settings differ from default, conditional on export settings 
    } else {
      
      changed = paste0(names(setup_changes), " = ", unlist(setup_changes))

      if (identical(export, TRUE)){
        export_info = "Results are stored in {.path {dir}} with subfolders for tables and plots."
      } else {
        export_info = "Export is off. Plots and tables are only shown as a preview, no files are written."
      }

      cli::cli_inform(c(
        "i" = "Custom settings: {.code {changed}}. All other settings are default.",
        "i" = export_info))
    }
  }
}