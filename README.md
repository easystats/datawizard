
# `datawizard`: Easy Data Wrangling and Statistical Transformations <img src='man/figures/logo.png' align="right" height="139" />

[![DOI](https://joss.theoj.org/papers/10.21105/joss.04684/status.svg)](https://doi.org/10.21105/joss.04684)
[![downloads](https://cranlogs.r-pkg.org/badges/datawizard)](https://cran.r-project.org/package=datawizard)
[![total](https://cranlogs.r-pkg.org/badges/grand-total/datawizard)](https://cranlogs.r-pkg.org/)

<!-- ***:sparkles: Hockety pockety wockety wack, prepare this data forth and back*** -->

<!-- ***Hockety pockety wockety wock, messy data is in shock*** -->

<!-- ***Hockety pockety wockety woss, you can cite i-it from JOSS*** <sup>(soon)</sup> -->

<!-- ***Hockety pockety wockety wass, datawizard saves your ass! :sparkles:*** -->

`{datawizard}` is a lightweight package to easily manipulate, clean,
transform, and prepare your data for analysis. It is part of the
[easystats ecosystem](https://easystats.github.io/easystats/), a suite
of R packages to deal with your entire statistical analysis, from
cleaning the data to reporting the results.

It covers two aspects of data preparation:

- **Data manipulation**: `{datawizard}` offers a very similar set of
  functions to that of the *tidyverse* packages, such as a `{dplyr}` and
  `{tidyr}`, to select, filter and reshape data, with a few key
  differences. 1) All data manipulation functions start with the prefix
  `data_*` (which makes them easy to identify). 2) Although most
  functions can be used exactly as their *tidyverse* equivalents, they
  are also string-friendly (which makes them easy to program with and
  use inside functions). Finally, `{datawizard}` is super lightweight
  (no dependencies, similar to
  [poorman](https://github.com/nathaneastwood/poorman)), which makes it
  awesome for developers to use in their packages.

- **Statistical transformations**: `{datawizard}` also has powerful
  functions to easily apply common data
  [transformations](https://easystats.github.io/datawizard/reference/index.html#statistical-transformations),
  including standardization, normalization, rescaling,
  rank-transformation, scale reversing, recoding, binning, etc.

</br>

<img src='https://media.giphy.com/media/VcizxCUIgaKpa/giphy.gif' width="300"/>

</br>

# Installation

[![CRAN_Status_Badge](https://www.r-pkg.org/badges/version/datawizard)](https://cran.r-project.org/package=datawizard)
[![datawizard status
badge](https://easystats.r-universe.dev/badges/datawizard)](https://easystats.r-universe.dev)
[![codecov](https://codecov.io/gh/easystats/datawizard/branch/main/graph/badge.svg)](https://app.codecov.io/gh/easystats/datawizard)
[![R-CMD-check](https://github.com/easystats/datawizard/actions/workflows/R-CMD-check-main.yaml/badge.svg?branch=main)](https://github.com/easystats/datawizard/actions/workflows/R-CMD-check-main.yaml)

| Type | Source | Command |
|----|----|----|
| Release | CRAN | `install.packages("datawizard")` |
| Development | r-universe | `install.packages("datawizard", repos = "https://easystats.r-universe.dev")` |

> **Tip**
>
> **Instead of `library(datawizard)`, use `library(easystats)`.** **This
> will make all features of the easystats-ecosystem available.**
>
> **To stay updated, use `easystats::install_latest()`.**

# Citation

To cite the package, run the following command:

``` r
citation("datawizard")
To cite package 'datawizard' in publications use:

  Patil et al., (2022). datawizard: An R Package for Easy Data
  Preparation and Statistical Transformations. Journal of Open Source
  Software, 7(78), 4684, https://doi.org/10.21105/joss.04684

A BibTeX entry for LaTeX users is

  @Article{,
    title = {{datawizard}: An {R} Package for Easy Data Preparation and Statistical Transformations},
    author = {Indrajeet Patil and Dominique Makowski and Mattan S. Ben-Shachar and Brenton M. Wiernik and Etienne Bacher and Daniel Lüdecke},
    journal = {Journal of Open Source Software},
    year = {2022},
    volume = {7},
    number = {78},
    pages = {4684},
    doi = {10.21105/joss.04684},
  }
```

# Features

[![Documentation](https://img.shields.io/badge/documentation-datawizard-orange.svg?colorB=E91E63)](https://easystats.github.io/datawizard/)
[![Blog](https://img.shields.io/badge/blog-easystats-orange.svg?colorB=FF9800)](https://easystats.github.io/blog/posts/)
[![Features](https://img.shields.io/badge/features-datawizard-orange.svg?colorB=2196F3)](https://easystats.github.io/datawizard/reference/index.html)

Most courses and tutorials about statistical modeling assume that you are working with a clean and tidy dataset. In practice, a major part of statistical modeling is preparing the data: cleaning up values, creating new columns, reshaping the dataset, and transforming variables. `{datawizard}` provides tools for these tasks. The [JOSS paper](https://doi.org/10.21105/joss.04684) gives an overview. The [reference page](https://easystats.github.io/datawizard/reference/index.html) lists all functions, and the [vignettes](https://easystats.github.io/datawizard/articles/index.html) show worked examples, including a [translation of common *tidyverse* workflows](https://easystats.github.io/datawizard/articles/tidyverse_translation.html).

| Data wrangling | Data transformation and properties |
|:---|:---|
| Select and remove: `data_select()`, `data_remove()`, `data_extract()`, `extract_column_names()` | Standardize and center: `standardize()`, `center()` |
| Filter: `data_filter()`, `data_match()` | Rescale and normalize: `rescale()`, `normalize()`, `reverse()` |
| Reorder and rename: `data_relocate()`, `data_rename()`, `data_arrange()` | Rank-transform and winsorize: `ranktransform()`, `winsorize()` |
| Merge and join: `data_merge()`, `data_join()` | Recode and bin: `recode_values()`, `categorize()` |
| Reshape: `data_to_long()`, `data_to_wide()`, `data_rotate()` | Convert and replace: `to_numeric()`, `to_factor()`, `convert_na_to()` |
| Empty rows and columns: `remove_empty()`, `empty_rows()` | Describe: `describe_distribution()`, `data_tabulate()`, `smoothness()` |

## Example


``` r
iris |>
  data_filter(Species %in% c("versicolor", "virginica")) |>
  data_select(starts_with("Sepal")) |>
  standardize() |>
  head()
#>    Sepal.Length Sepal.Width
#> 51    1.1134002    0.985722
#> 52    0.2081968    0.985722
#> 53    0.9625330    0.685197
#> 54   -1.1496083   -1.719003
#> 55    0.3590640   -0.216378
#> 56   -0.8478739   -0.216378
```

## Function design and pipe-workflow

The design of the `{datawizard}` functions follows a design principle
that makes it easy for user to understand and remember how functions
work:

1.  the first argument is the data
2.  for methods that work on data frames, two arguments are following to
    `select` and `exclude` variables
3.  the following arguments are arguments related to the specific tasks
    of the functions

Most important, functions that accept data frames usually have this as
their first argument, and also return a (modified) data frame again.
Thus, `{datawizard}` integrates smoothly into a “pipe-workflow”.

``` r
iris |>
  # all rows where Species is "versicolor" or "virginica"
  data_filter(Species %in% c("versicolor", "virginica")) |>
  # select only columns with "." in names (i.e. drop Species)
  data_select(contains("\\.")) |>
  # move columns that ends with "Length" to start of data frame
  data_relocate(ends_with("Length")) |>
  # remove fourth column
  data_remove(4) |>
  head()
#>    Sepal.Length Petal.Length Sepal.Width
#> 51          7.0          4.7         3.2
#> 52          6.4          4.5         3.2
#> 53          6.9          4.9         3.1
#> 54          5.5          4.0         2.3
#> 55          6.5          4.6         2.8
#> 56          5.7          4.5         2.8
```

Plotting functions are available through the [**see** package](https://easystats.github.io/see/articles/datawizard.html).

# Contributing and Support

In case you want to file an issue or contribute in another way to the
package, please follow [this
guide](https://easystats.github.io/datawizard/CONTRIBUTING.html). For
questions about the functionality, you may either contact us via email
or also file an issue.

# Code of Conduct

Please note that this project is released with a [Contributor Code of
Conduct](https://easystats.github.io/datawizard/CODE_OF_CONDUCT.html).
By participating in this project you agree to abide by its terms.
