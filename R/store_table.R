store_table = function(table, name, width = 7, height = width / 1.618, export = get_setting("export"), overwrite = get_setting("overwrite"), rm_spaces = TRUE){

  # check if export is TRUE or FALSE
  not_logical(variable = export, "export")
  
  # check if overwrite is TRUE or FALSE 
  not_logical(variable = overwrite, "overwrite")

  # check if rm_spaces is TRUE or FALSE
  not_logical(variable = rm_spaces, "rm_spaces")
  
  # check if name is in the right format 
  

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