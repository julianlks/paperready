#' Set the options for the whole session
#'
#' Sets the global options that [store_plot()] and [store_table()] use for the
#' rest of the R session. Calling the function is optional: without it, the
#' defaults below are used. The best place is the top of your (main) script.
#'
#' @details
#' Every call sets all options. Arguments that are not specified are reset to
#' their default, so the last call always describes the current settings.
#'
#' `export` and `overwrite` can also be specified in a single call of
#' [store_plot()] or [store_table()]. The argument there takes precedence over
#' the setup.
#'
#' @section Folders:
#' Files are stored in the current working directory (see [getwd()]):
#'
#' * plots in `<dir>/plots/`
#' * tables in `<dir>/tables/`
#'
#' Missing folders are created automatically. Without a setup, you are asked once
#' before the folder `results` is created. Scripts that cannot ask, e.g. when
#' rendering a document, need a setup or an existing folder `results`.
#'
#' @param export If `TRUE`, files are written. If `FALSE`, plots and tables are
#'   only shown as a preview.
#' @param dir Name of the folder for all results. It must be a single folder
#'   name. Use `name` in [store_plot()] or [store_table()] to create subfolders.
#' @param overwrite If `TRUE`, existing files are overwritten without a message.
#'   If `FALSE`, the existing file is kept and the new version is stored with a
#'   time stamp in a folder `versions` next to it, e.g. in
#'   `results/plots/versions/` for a file in `results/plots/`.
#' @param hints If `TRUE`, helpful information is shown in the console. Errors
#'   and automatic changes, e.g. replaced spaces in a file name, are always
#'   shown.
#'
#' @return No return value, called to set the options.
#'
#' @seealso [store_plot()], [store_table()]
#'
#' @examples
#' # use the default settings
#' # (export = TRUE, dir = "results", overwrite = TRUE, hints = TRUE)
#' paperready_setup()
#'
#' # only show previews while working on the analysis
#' paperready_setup(export = FALSE)
#'
#' # keep existing files and use another folder
#' paperready_setup(dir = "output", overwrite = FALSE)
#'
#' # back to the default settings
#' paperready_setup()
#'
#' @export
paperready_setup = function(export = TRUE, dir = "results", overwrite = TRUE, hints = TRUE){
  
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
  } else if (grepl("/", dir, fixed = TRUE) || grepl("\\", dir, fixed = TRUE) || dir == ".."){
    cli::cli_abort(c(
    "{.arg dir} must be a single folder name without subfolders.",
    "x" = "You supplied {.val {dir}}.",
    "i" = "To use subfolders, add them to {.arg name} in {.fun store_plot} or {.fun store_table}."))
  }

  # check if overwrite is TRUE or FALSE
  not_logical(variable = overwrite, name = "overwrite")

  #check if hints is TRUE or FALSE
  not_logical(variable = hints, name = "hints")
  
  options(
    paperready.export = export,
    paperready.dir = dir,
    paperready.overwrite = overwrite,
    paperready.hints = hints,
    
    # check if the setup ran
    paperready.setup = TRUE
  )
  
  if (identical(hints, TRUE)){

    # current settings 
    settings = list(export = export, dir = dir,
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

  invisible(NULL)
}
