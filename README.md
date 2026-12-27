# paperready

**A consistent export framework for plots and tables in R.**

Define your settings once. Every plot and table follows them: same folders, same formats, and old versions are kept if you want.

## Installation

```r
install.packages("pak")
pak::pak("julianlks/paperready")
```

## How it works

```r
library(paperready)

# define once, at the top of your script
paperready_setup(dir = "results", overwrite = FALSE)

# every export follows these settings
store_plot(my_plot, "figure1")
store_table(my_table, "table1")
```

After running the script a second time:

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

- **One setup:** folder, versions and previews are set in one place for the whole script.
- **Versions:** with `overwrite = FALSE`, existing files are never changed. New versions are stored with a time stamp in `versions/`.
- **Previews:** with `export = FALSE`, plots and tables are only shown and no files are written. Change one line instead of every export.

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
store_plot(my_plot, "figure1")
store_table(my_table, "table1")
```

| `figure1.pdf` | `table1.tex` |
|:---:|:---:|
| <img src="man/figures/README-plot.png" alt="Scatter plot of horsepower and miles per gallon" width="400"> | <img src="man/figures/README-table.png" alt="Table with the number of cars and the average MPG by cylinders" width="350"> |

**Flexible:** change anything for a single export.

```r
# other format and size, in a subfolder
store_plot(my_plot, "chapter1/figure1.png", width = 5, height = 5)

# HTML with one decimal place
store_table(my_table, "table1.html", digits = 1)

# overwrite this file, whatever the setup says
store_table(my_table, "table1", overwrite = TRUE)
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
