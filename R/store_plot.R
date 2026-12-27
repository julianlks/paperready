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
}    