# Vector methods for `mdate` objects

`mdate` and `mduration` objects are built on the
[vctrs](https://vctrs.r-lib.org) package. They therefore subset,
replace, concatenate, repeat, and deduplicate like ordinary vectors, and
keep their class in `data.frame`s, tibbles, and `dplyr` or `tidyr`
pipelines (e.g. `bind_rows()`, `unnest()`).

Character strings, `Date`, and `POSIXct` values combine with `mdate`
objects and are converted to `mdate`. A replacement value that cannot be
read as a date raises an error, instead of a silent `NA`. An `mdate`
converts to a character vector without loss, but conversion to an exact
class, such as `Date`, needs an explicit resolution, see
[`as.Date()`](https://rdrr.io/r/base/as.Date.html).

## Usage

``` r
# S3 method for class 'mdate.mdate'
vec_ptype2(x, y, ...)

# S3 method for class 'mdate.mdate'
vec_cast(x, to, ...)
```

## Arguments

- x, y:

  Vectors to combine or convert.

- ...:

  Passed on to other methods.

- to:

  The type to convert to.

## Value

An `mdate` object, except where the method converts to another type.

## Details

[`unique()`](https://rdrr.io/r/base/unique.html) and
[`duplicated()`](https://rdrr.io/r/base/duplicated.html) compare the
annotated strings, not the sets of dates they expand to, so two values
that could refer to the same date but are written differently (e.g.
`"2012-01"` and `"2012-01-01..2012-01-31"`) are treated as distinct.

## Examples

``` r
d <- as_messydate(c("2012-01-01", "2012-02-01", "2012-03-01"))
d[2]
#>  'mdate' chr "2012-02-01"
d[2] <- "2012-02-02"
c(d, as_messydate("2012-04-01"))
#>  'mdate' chr [1:4] "2012-01-01" "2012-02-02" "2012-03-01" "2012-04-01"
c(d, as.Date("2012-05-01"))
#>  'mdate' chr [1:4] "2012-01-01" "2012-02-02" "2012-03-01" "2012-05-01"
rep(d, 2)
#>  'mdate' chr [1:6] "2012-01-01" "2012-02-02" "2012-03-01" "2012-01-01" ...
unique(as_messydate(c("2012-01-01", "2012-01-01", "2012-02-01")))
#>  'mdate' chr [1:2] "2012-01-01" "2012-02-01"
data.frame(event = c("a", "b", "c"), date = d)
#>   event       date
#> 1     a 2012-01-01
#> 2     b 2012-02-02
#> 3     c 2012-03-01
```
