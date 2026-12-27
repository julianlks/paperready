# paperready

**A consistent export framework for plots and tables in R.**

- **Define once:** one setup for all plots and tables of your project.
- **Keep every version:** a built-in version system stores new results next to the old ones, with a time stamp.
- **Stay flexible:** adjust format, size, digits, subfolder or versions for every single plot or table.

## Installation

```r
install.packages("pak")
pak::pak("julianlks/paperready")
```

## How it works

```r
library(paperready)

# define once, at the top of your script
paperready_setup(
  export = TRUE,      # FALSE: only show previews, write no files
  overwrite = FALSE,  # FALSE: keep old versions, TRUE: replace files
  dir = "results"     # main folder, with subfolders for plots and tables
)

# every export follows these settings
store_plot(my_plot, "figure1.pdf")
store_table(my_table, "table1.tex")
```

Plots and tables are sorted into their own folders:

```
results/
├── plots/
│   └── figure1.pdf
└── tables/
    └── table1.tex
```

The setup is optional. Without it, the default settings are used and you are asked once before the folder `results` is created.

### Versions

The integrated version system keeps your old results. When you run the script again, existing files are not changed. Each new version is stored with a time stamp in the folder `versions`, right next to the original:

```
results/
├── plots/
│   ├── figure1.pdf
│   └── versions/
│       └── figure1_2026-12-27_104500.pdf
└── tables/
    ├── table1.tex
    └── versions/
        └── table1_2026-12-27_104500.tex
```

Turn it on with `overwrite = FALSE`. By default (`overwrite = TRUE`), existing files are replaced, so your paper always shows the latest results.

### Previews

With `export = FALSE`, plots and tables are only shown and no files are written. Change one line instead of every export.

## Example

```r
library(ggplot2)

my_plot = ggplot(mtcars, aes(hp, mpg)) + geom_point()

my_table = data.frame(
  Cylinders = c(4, 6, 8),
  Cars = c(11, 7, 14),
  MPG = c(26.664, 19.743, 15.100)
)
```

**Simple:** the setup takes care of everything.

```r
store_plot(my_plot, "figure1.pdf")
store_table(my_table, "table1.tex")
```

| `figure1.pdf` | `table1.tex` |
|:---:|:---:|
| <img src="man/figures/README-plot.png" alt="Scatter plot of horsepower and miles per gallon" width="400"> | <img src="man/figures/README-table.png" alt="Table with the number of cars and the average MPG by cylinders" width="350"> |

**Flexible:** adjust every single plot or table.

```r
# subfolders
store_plot(my_plot, "chapter1/figure1.pdf")
store_table(my_table, "chapter1/table1.tex")

# other formats
store_plot(my_plot, "figure1.png")
store_table(my_table, "table1.html")
store_table(my_table, "table1.csv")

# replace this file, even if the setup keeps old versions
store_table(my_table, "table1.tex", overwrite = TRUE)

# size of the plot in inches
store_plot(my_plot, "figure2.pdf", width = 5, height = 5)

# decimal places and leading zero
store_table(my_table, "table2.tex", digits = 1, leading_zero = FALSE)
```

## What you can export

| Input | Formats |
|---|---|
| ggplot and base R plots | `.pdf`, `.png` |
| data frames and tibbles | `.tex`, `.html`, `.csv` |
| `modelsummary()` tables | `.tex`, `.html` |
| `kable()` and `stargazer()` tables | `.tex` or `.html`, depending on how the table was created |

## Use in LaTeX

```latex
\begin{table}
  \centering
  \caption{My title}
  \input{results/tables/table1.tex}
\end{table}
```

Data frames need no LaTeX packages, `booktabs` and `makecell` are recommended. Tables from `modelsummary()` need `tabularray` and `xcolor`.

## Help

See `?paperready_setup`, `?store_plot` and `?store_table` for all options. Found a bug or missing something? Please open an [issue](https://github.com/julianlks/paperready/issues).

## Citation

If you found this package helpful, citing it is appreciated:

> Bach, J. (2026). *paperready: A Consistent Export Framework for Plots and Tables*. R package. https://github.com/julianlks/paperready

```bibtex
@Manual{bach2026paperready,
  title  = {paperready: A Consistent Export Framework for Plots and Tables},
  author = {Bach, Julian},
  year   = {2026},
  note   = {R package},
  url    = {https://github.com/julianlks/paperready}
}
```

## License

MIT
