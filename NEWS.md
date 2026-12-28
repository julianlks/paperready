# paperready 0.1.0

First release.

* `paperready_setup()` sets the folder and the options for the whole session.
* `store_plot()` exports ggplots and base R plots as PDF or PNG.
* `store_table()` exports data frames and tables from `modelsummary()`,
  `stargazer()` and `kable()` as LaTeX, HTML or CSV.
* With `overwrite = FALSE`, existing files are kept and new versions are stored
  with a time stamp.
