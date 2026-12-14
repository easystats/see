# Plotting Functions for the 'effectsize' Package

This vignette can be referred to by citing the package:

\
[`citation`](https://rdrr.io/r/utils/citation.html)`(``"see"``)`\
`#> To cite package 'see' in publications use:`\
`#> `\
`#>   Lüdecke et al., (2021). see: An R Package for Visualizing Statistical`\
`#>   Models. Journal of Open Source Software, 6(64), 3393.`\
`#>   https://doi.org/10.21105/joss.03393`\
`#> `\
`#> A BibTeX entry for LaTeX users is`\
`#> `\
`#>   @Article{,`\
`#>     title = {{see}: An {R} Package for Visualizing Statistical Models},`\
`#>     author = {Daniel Lüdecke and Indrajeet Patil and Mattan S. Ben-Shachar and Brenton M. Wiernik and Philip Waggoner and Dominique Makowski},`\
`#>     journal = {Journal of Open Source Software},`\
`#>     year = {2021},`\
`#>     volume = {6},`\
`#>     number = {64},`\
`#>     pages = {3393},`\
`#>     doi = {10.21105/joss.03393},`\
`#>   }`

## Introduction

The *effectsize* package in *easystats* provides utilities to work with
indices of effect size and standardized parameters, allowing computation
and conversion of indices such as Cohen’s *d*, *r*, odds-ratios, etc.

For more, see: <https://easystats.github.io/effectsize/>

## Setup

\
[`library`](https://rdrr.io/r/base/library.html)`(`[`effectsize`](https://easystats.github.io/effectsize/)`)`\
[`library`](https://rdrr.io/r/base/library.html)`(`[`see`](https://easystats.github.io/see/)`)`\
[`data`](https://rdrr.io/r/utils/data.html)`(``mtcars``)`\
[`data`](https://rdrr.io/r/utils/data.html)`(``iris``)`

## Effect size tables

*([related function
documentation](https://easystats.github.io/effectsize/reference/eta_squared.html))*

\
[`aov`](https://rdrr.io/r/stats/aov.html)`(``mpg`` ``~`` `[`factor`](https://rdrr.io/r/base/factor.html)`(``am``)`` ``*`` `[`factor`](https://rdrr.io/r/base/factor.html)`(``cyl``)``, data ``=`` ``mtcars``)`` ``|>`\
`  `[`eta_squared`](https://easystats.github.io/effectsize/reference/eta_squared.html)`(``)`` ``|>`\
`  `[`plot`](https://rdrr.io/r/graphics/plot.default.html)`(``)`

![Dot plot of partial eta squared with confidence intervals for the
three terms of an ANOVA of mpg on am, cyl and their interaction, with a
vertical reference line at
zero.](effectsize_files/figure-html/unnamed-chunk-3-1.png)

\
\
\
[`t_to_d`](https://easystats.github.io/effectsize/reference/t_to_r.html)`(``t ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``1``, ``-``1.3``, ``-``3``, ``2.3``)``, df_error ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``40``, ``35``, ``40``, ``85``)``)`` ``|>`\
`  `[`plot`](https://rdrr.io/r/graphics/plot.default.html)`(``)`

![Dot plot of Cohen's d with confidence intervals for four effect sizes
converted from t values, labeled 1 to 4, with a vertical reference line
at zero.](effectsize_files/figure-html/unnamed-chunk-3-2.png)

## Equivalence tests

*([related function
documentation](https://easystats.github.io/effectsize/reference/equivalence_test.effectsize_table.html))*

\
[`aov`](https://rdrr.io/r/stats/aov.html)`(``mpg`` ``~`` `[`factor`](https://rdrr.io/r/base/factor.html)`(``am``)`` ``*`` `[`factor`](https://rdrr.io/r/base/factor.html)`(``cyl``)``, data ``=`` ``mtcars``)`` ``|>`\
`  `[`eta_squared`](https://easystats.github.io/effectsize/reference/eta_squared.html)`(``)`` ``|>`\
`  `[`equivalence_test`](https://easystats.github.io/bayestestR/reference/equivalence_test.html)`(``range ``=`` ``0.3``)`` ``|>`\
`  `[`plot`](https://rdrr.io/r/graphics/plot.default.html)`(``)`

![Dot plot of partial eta squared with confidence intervals for the
three ANOVA terms, colored by equivalence test result, with dashed lines
marking the ROPE limits and a solid line at
zero.](effectsize_files/figure-html/unnamed-chunk-4-1.png)

\
\
\
[`t_to_d`](https://easystats.github.io/effectsize/reference/t_to_r.html)`(``t ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``1``, ``-``1.3``, ``-``3``, ``2.3``)``, df_error ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``40``, ``35``, ``40``, ``85``)``)`` ``|>`\
`  `[`equivalence_test`](https://easystats.github.io/bayestestR/reference/equivalence_test.html)`(``range ``=`` ``1``)`` ``|>`\
`  `[`plot`](https://rdrr.io/r/graphics/plot.default.html)`(``)`

![Dot plot of Cohen's d with confidence intervals for four effect sizes,
colored by equivalence test result, with dashed lines at the ROPE limits
of -1 and 1.](effectsize_files/figure-html/unnamed-chunk-4-2.png)
