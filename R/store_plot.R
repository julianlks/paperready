#' Export a plot
#'
#' Saves a ggplot or a base R plot as PDF or PNG. Folders, file names and
#' versions are handled automatically.
#'
#' @details
#' **ggplot:** save the plot as an object and pass it.
#'
#' **Base R plots:** draw the plot first, save it with
#' [grDevices::recordPlot()] and pass the result (see the examples). Recorded
#' plots only work in the R session in which they were created.
#' Scripts that are run with `Rscript` do not record plots by default. Add
#' `pdf(NULL); dev.control("enable")` before drawing the plot.
#'
#' The file format follows from the ending of `name`: `.pdf` (default) or
#' `.png`. PDF files are vector graphics and can be scaled without loss of
#' quality.
#'
#' The default width of 7 inches and the golden ratio for the height are
#' conventions of this package and can be changed in every call.
#'
#' @section Versions:
#' If `overwrite = FALSE` and the file already exists, the existing file is not
#' changed. The new version gets a time stamp and is stored in a folder
#' `versions`, which is created next to the existing file:
#'
#' * existing file: `results/plots/figure1.pdf`
#' * new version: `results/plots/versions/figure1_2026-12-27_104500.pdf`
#'
#' The same applies to subfolders, e.g.
#' `results/plots/chapter1/versions/`.
#'
#' @param plot A ggplot or a base R plot recorded with
#'   [grDevices::recordPlot()].
#' @param name Name of the file. The ending (`.pdf` or `.png`) sets the format,
#'   without an ending the plot is stored as PDF. Use `/` to create subfolders,
#'   e.g. `"chapter1/figure1"`.
#' @param width,height Size of the plot in inches.
#' @param export If `TRUE`, the file is written. If `FALSE`, the plot is only
#'   shown. The default is set in [paperready_setup()].
#' @param overwrite If `TRUE`, an existing file is overwritten. If `FALSE`, a
#'   new version is stored (see below). The default is set in
#'   [paperready_setup()].
#' @param rm_spaces If `TRUE`, spaces in `name` are replaced with `_`, because
#'   they often cause problems in LaTeX.
#'
#' @return `NULL`, invisibly. The function is called to write the file or to
#'   show the plot.
#'
#' @seealso [store_table()], [paperready_setup()]
#'
#' @examples
#' \dontrun{
#' # ggplot
#' library(ggplot2)
#' my_plot = ggplot(mtcars, aes(hp, mpg)) + geom_point()
#' store_plot(my_plot, "figure1")
#'
#' # base R plot: draw it, record it, store it
#' plot(mtcars$hp, mtcars$mpg)
#' my_plot = recordPlot()
#' store_plot(my_plot, "figure2")
#'
#' # PNG in a subfolder
#' store_plot(my_plot, "chapter1/figure2.png")
#'
#' # other size
#' store_plot(my_plot, "figure2", width = 5, height = 5)
#'
#' # only show the plot
#' store_plot(my_plot, "figure2", export = FALSE)
#' }
#'
#' @export
store_plot = function(plot, name, width = 7, height = width / 1.618, export = get_setting("export"), overwrite = get_setting("overwrite"), rm_spaces = TRUE){

  # check if export is TRUE or FALSE
  not_logical(variable = export, "export")
  
  # check if overwrite is TRUE or FALSE 
  not_logical(variable = overwrite, "overwrite")

  # check if rm_spaces is TRUE or FALSE
  not_logical(variable = rm_spaces, "rm_spaces")
  
  # check if name is in the right format, replace spaces and add the ending
  name = check_name(name, type = "plot", rm_spaces = rm_spaces)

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

  # check if the recorded plot is empty (happens if R does not record plots, e.g. in scripts run with Rscript)
  if (inherits(plot, "recordedplot") && length(plot[[1]]) == 0){
    cli::cli_abort(c(
      "{.arg plot} must not be an empty plot.",
      "i" = "Draw the plot first, then call {.code my_plot = recordPlot()}.",
      "i" = "If the script is run with {.code Rscript}, add {.code pdf(NULL); dev.control(\"enable\")} before drawing the plot."))
  }

  # check if width is numeric and acceptable
  check_numeric(variable = width, name = "width")

  #check if height is numeric and acceptable
  check_numeric(variable = height, name = "height")

  # message user about settings 
  hint_no_setup()

  if (identical(export, TRUE)){

    # create the folders and the path (time-stamped version if overwrite = FALSE)
    path = build_path(name, type = "plot", overwrite = overwrite)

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

  invisible(NULL)
}
