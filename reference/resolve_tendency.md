# Resolves messy dates into a central tendency

These functions resolve messydates by their central tendency. While the
functions [`mean()`](https://rdrr.io/r/base/mean.html),
[`median()`](https://rdrr.io/r/stats/median.html), and `modal()` expand
*all* elements of the vector into one combined set of dates and
summarise it to a single value (matching the usual behaviour of these
generics), the `v*()` versions resolve each element separately and so
return a vector of the same length as the input.

## Usage

``` r
# S3 method for class 'mdate'
median(..., na.rm = TRUE, uncertain = "keep", approx_range = 0)

vmedian(..., na.rm = TRUE)

# S3 method for class 'mdate'
vmedian(..., na.rm = TRUE, uncertain = "keep", approx_range = 0)

# S3 method for class 'mdate'
mean(..., trim = 0, na.rm = TRUE, uncertain = "keep", approx_range = 0)

vmean(..., na.rm = TRUE)

# S3 method for class 'mdate'
vmean(..., trim = 0, na.rm = TRUE, uncertain = "keep", approx_range = 0)

modal(..., na.rm = TRUE)

# S3 method for class 'mdate'
modal(..., na.rm = TRUE, uncertain = "keep", approx_range = 0)

vmodal(..., na.rm = TRUE)

# S3 method for class 'mdate'
vmodal(..., na.rm = TRUE, uncertain = "keep", approx_range = 0)
```

## Arguments

- ...:

  a mdate object

- na.rm:

  Should NAs be removed? FALSE by default. As in base R, with
  `na.rm = FALSE` one `NA` makes the result of
  [`min()`](https://rdrr.io/r/base/Extremes.html) or
  [`max()`](https://rdrr.io/r/base/Extremes.html) `NA`.

- uncertain:

  What to do with uncertain values (`?` or `%`), which the source itself
  doubts. `"keep"` (the default) resolves them as other values. `"drop"`
  gives `NA` for them in the element-wise `v*()` functions, and leaves
  them out of the functions that resolve the whole vector, such as
  [`min()`](https://rdrr.io/r/base/Extremes.html). For random draws, see
  `uncertain_p` in
  [`vrandom()`](https://globalgov.github.io/messydates/reference/resolve_probabilistically.md).

- approx_range:

  Range to widen approximate values (`~` or `%`) by, in units of the
  component that each mark covers, as in
  [`compatible_dates()`](https://globalgov.github.io/messydates/reference/convert_expand.md).
  0 (the default) ignores the marks. With a positive value,
  [`vmin()`](https://globalgov.github.io/messydates/reference/resolve_extrema.md)
  and
  [`vmax()`](https://globalgov.github.io/messydates/reference/resolve_extrema.md)
  give the first and last dates of the widened support, the same dates
  that
  [`compatible_dates()`](https://globalgov.github.io/messydates/reference/convert_expand.md)
  gives with the same `approx_range`, and that
  [`vrandom()`](https://globalgov.github.io/messydates/reference/resolve_probabilistically.md)
  can draw.

- trim:

  the fraction (0 to 0.5) of observations to be trimmed from each end of
  x before the mean is computed. Values of trim outside that range are
  taken as the nearest endpoint.

## Value

An `mdate` of precise dates or date-times. The `v*()` functions give one
value for each element of `x`, with `NA` for a missing value and for the
empty set, [`{}`](https://rdrr.io/r/base/Paren.html). The other
functions give one value for the whole vector.

## Details

All of these functions work by calling
[`compatible_dates()`](https://globalgov.github.io/messydates/reference/convert_expand.md)
to enumerate the dates or date-times consistent with each messy value,
then summarising that expanded set. For
[`median()`](https://rdrr.io/r/stats/median.html) and
[`mean()`](https://rdrr.io/r/base/mean.html), an even number of expanded
values is resolved by averaging the two middle values (via `POSIXct`
when a time of day is present, or `Date` otherwise); an odd number
simply returns the middle value.

Both kinds of set are expanded to their members and summarised the same
way, but the result means different things for each. For a
[`{}`](https://rdrr.io/r/base/Paren.html) ("all members of") set, which
records that something happened on several dates, the central tendency
describes where those occurrences sit. For a `[]` ("one member of") set,
which records that something happened on exactly one of those dates but
not which, the central tendency is a point estimate of that single
unknown date, as it is for a range or an unspecified component.

[`median()`](https://rdrr.io/r/stats/median.html) and `vmedian()` do not
average two middle values across the BCE/CE boundary or between two BCE
dates: they give the earlier of the two.
[`mean()`](https://rdrr.io/r/base/mean.html) and `vmean()` average dates
before the common era by day, and drop the time of day where a date
before the common era is present.

## Approximate values

With `approx_range` above 0, an approximate value (`~` or `%`) widens by
`approx_range` as in
[`compatible_dates()`](https://globalgov.github.io/messydates/reference/convert_expand.md),
and its dates get the trapezoidal weights that
[`vrandom()`](https://globalgov.github.io/messydates/reference/resolve_probabilistically.md)
draws from: a weight of 1 across the dates that the value names, falling
linearly to 0 over the widening.
[`mean()`](https://rdrr.io/r/base/mean.html), `vmean()`,
[`median()`](https://rdrr.io/r/stats/median.html) and `vmedian()` then
give the weighted mean and median. The dates with the highest weight are
always those that the value names, so `modal()` and `vmodal()` give the
same result with any `approx_range`.

## Examples

``` r
d <- as_messydate(c("2008-03-25", "?2012-02-27", "2001-01?", "2001~",
  "2001-01-01..2001-02-02", "{2001-01-01,2001-02-02}",
  "{2001-01,2001-02-02}", "2008-XX-31", "-0050-01-01"))
d
#>  'mdate' chr [1:9] "2008-03-25" "?2012-02-27" "2001-01?" "~2001" ...
# the time of day is honoured when averaging precise date-times
r <- as_messydate(c("2012-06-01 09:00", "2012-06-01 17:00"))
median(r)
#>  'mdate' chr "2012-06-01 13:00:00"
mean(r)
#>  'mdate' chr "2012-06-01 13:00:00"
median(d)
#>  'mdate' chr "2001-05-20"
vmedian(d)
#>  'mdate' chr [1:9] "2008-03-25" "2012-02-27" "2001-01-16" "2001-07-02" ...
mean(d)
#>  'mdate' chr "1997-04-30"
vmean(d)
#>  'mdate' chr [1:9] "2008-03-25" "2012-02-27" "2001-01-16" "2001-07-02" ...
modal(d)
#>  'mdate' chr "2001-01-01"
vmodal(d)
#>  'mdate' chr [1:9] "2008-03-25" "2012-02-27" "2001-01-01" "2001-01-01" ...
```
