# paperready

Export plots and tables from R for your paper. One command each, always in the right folder.

```r
store_plot(my_plot, "figure1")    # results/plots/figure1.pdf
store_table(my_table, "table1")   # results/tables/table1.tex
```

No `pdf()` and `dev.off()`, no `dir.create()`, no `save_kable()`.

## Installation

```r
# install.packages("pak")
pak::pak("julianlks/paperready")
```

## Example

```r
library(paperready)
library(ggplot2)

my_plot = ggplot(mtcars, aes(hp, mpg)) + geom_point()
store_plot(my_plot, "figure1")

store_table(head(mtcars[, 1:4]), "table1", digits = 1)
```

| `figure1.pdf` | `table1.tex` |
|:---:|:---:|
| <img src="man/figures/README-plot.png" alt="Scatter plot of horsepower and miles per gallon" width="400"> | <img src="man/figures/README-table.png" alt="Table with six cars and four variables, with horizontal lines only" width="400"> |

Use the table in your LaTeX document:

```latex
\begin{table}
  \centering
  \caption{My title}
  \input{results/tables/table1.tex}
\end{table}
```

## What you can export

| Input | Formats |
|---|---|
| ggplot and base R plots | `.pdf`, `.png` |
| data frames and tibbles | `.tex`, `.html`, `.csv` |
| `modelsummary()` tables | `.tex`, `.html` |
| `kable()` and `stargazer()` tables | `.tex` or `.html`, depending on how the table was created |

The ending of the name sets the format:

```r
store_plot(my_plot, "figure1.png")
store_table(my_table, "table1.html")
```

Use `/` to create a subfolder:

```r
store_plot(my_plot, "chapter1/figure1")   # results/plots/chapter1/figure1.pdf
```

Regression tables are exported as you created them:

```r
library(modelsummary)

my_model = lm(mpg ~ hp, data = mtcars)
my_table = modelsummary(my_model)
store_table(my_table, "regression")
```

## One setup for the whole project

Optional, at the top of your script:

```r
paperready_setup(
  export = TRUE,      # FALSE: only show previews, write no files
  dir = "results",    # folder for all results
  overwrite = TRUE,   # FALSE: keep existing files and store new versions
  hints = TRUE        # FALSE: no hints in the console
)
```

With `overwrite = FALSE`, nothing gets lost:

```
results/
├── plots/
│   ├── figure1.pdf
│   └── versions/
│       └── figure1_2026-12-27_104500.pdf
└── tables/
    └── table1.tex
```

## Help

See `?store_plot`, `?store_table` and `?paperready_setup` for all options. Found a bug or missing something? Please open an [issue](https://github.com/julianlks/paperready/issues).

## Citation

If you found this package helpful, citing it is appreciated:

```r
citation("paperready")
```

## License

MIT
