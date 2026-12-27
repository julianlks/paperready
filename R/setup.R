#' Set the folder and the options for the whole session
#'
#' Sets the folder and the global options that [store_plot()] and
#' [store_table()] use for the rest of the R session. Call it once at the top of
#' your (main) script, files are only written after a folder was chosen.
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
#' Missing folders are created automatically.
#'
#' @param dir Name of the folder for all results. It must be a single folder
#'   name and is only optional if `export = FALSE`. Use `name` in
#'   [store_plot()] or [store_table()] to create subfolders.
#' @param export If `TRUE`, files are written. If `FALSE`, plots and tables are
#'   only shown as a preview.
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
#' # store all results in the folder "results"
#' paperready_setup("results")
#'
#' # keep existing files
#' paperready_setup("results", overwrite = FALSE)
#'
#' # only show previews while working on the analysis
#' paperready_setup(export = FALSE)
#'
#' @export
paperready_setup = function(dir, export = TRUE, overwrite = TRUE, hints = TRUE){
  
  # check if export is TRUE or FALSE
  not_logical(variable = export, name = "export") 

  # dir is only optional if no files are written
  if (missing(dir) && identical(export, TRUE)){
    cli::cli_abort(c(
    "{.arg dir} must be specified.",
    "i" = "Choose any folder name, e.g. {.code paperready_setup(\"results\")}."))
  }

  # check if dir is character (not NA_character_) of length 1 and not empty
  if (missing(dir)){
    dir = NULL
  } else if (!is.character(dir)){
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
    paperready.dir = dir,
    paperready.export = export,
    paperready.overwrite = overwrite,
    paperready.hints = hints
  )
  
  if (identical(hints, TRUE)){

    # current settings 
    settings = list(export = export, overwrite = overwrite, hints = hints)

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
        "i" = "Results are stored in {.path {full_path(dir)}} with subfolders for tables and plots.",
        "i" = "Existing files are overwritten. Use {.code overwrite = FALSE} to keep them."))
    
    # message whenever settings differ from default, conditional on export settings 
    } else {
      
      changed = paste0(names(setup_changes), " = ", unlist(setup_changes))

      if (identical(export, TRUE)){
        export_info = "Results are stored in {.path {full_path(dir)}} with subfolders for tables and plots."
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
