# Logical statements on messy dates

These functions provide various logical statements about messy date
objects.

## Usage

``` r
is_messydate(x)

date_is_intersecting(x, y, within = 0, approx_range = 0)

date_is_subset(x, y, approx_range = 0)

date_is_similar(x, y)

date_is_precise(x)

date_is_uncertain(x)

date_is_approximate(x)

date_is_open(x)

date_is_bce(x)

date_is_empty(x)
```

## Arguments

- x, y:

  `mdate` or other class objects

- within:

  A tolerance in days, 0 or more. Two dates intersect within `within`
  days if one of the days of `x` and one of the days of `y` are at most
  `within` days apart. The tolerance applies to every date, after any
  widening by `approx_range`. A time of day is ignored, and dates before
  the common era give `NA` when `within` is above 0.

- approx_range:

  Range to widen approximate values (`~` or `%`) by before the test, as
  in
  [`compatible_dates()`](https://globalgov.github.io/messydates/reference/convert_expand.md).
  0 (the default) ignores the marks.

## Value

A logical vector the same length as the `mdate` passed.

## Functions

- `is_messydate()`: tests whether the object inherits the `mdate` class.
  If more rigorous validation is required, see
  [`validate_messydate()`](https://globalgov.github.io/messydates/reference/class_mdate.md).

- `date_is_intersecting()`: tests whether each date in `x` can share a
  day with the matching date in `y`, or, with `within`, can fall within
  `within` days of it. It is `TRUE` exactly when
  [`date_by_intersecting()`](https://globalgov.github.io/messydates/reference/operate_within.md)
  is above 0. `x` and `y` are recycled to a common length, as in base R.
  The empty set, [`{}`](https://rdrr.io/r/base/Paren.html), shares no
  day with any date.

- `date_is_subset()`: tests whether all the dates of each value in `x`
  are also in the matching value in `y`. `x` and `y` are recycled to a
  common length, as in base R. The empty set,
  [`{}`](https://rdrr.io/r/base/Paren.html), is a subset of every date.

- `date_is_similar()`: tests whether two dates contain similar
  components. This can be useful for identifying dates that may be typos
  of one another.

- `date_is_precise()`: tests whether a date (or date-time) is precise,
  i.e. a full "yyyy-mm-dd", optionally with a time of day (down to the
  hour, minute, or second) and time zone. Non-precise dates contain
  markers that they are approximate (i.e. ~), unreliable (i.e. ?), are
  incomplete (e.g. year or year-month only, or a date with an
  unspecified `X` component), or are date ranges and sets.

- `date_is_uncertain()`: tests whether a date is uncertain (i.e.
  contains ?).

- `date_is_approximate()`: tests whether a date is approximate (i.e.
  contains ~).

- `date_is_open()`: tests whether a date is an open range, that is, "on
  or before" a date (e.g. `..2012-06-02`) or "on or after" a date (e.g.
  `2012-06-02..`). An open member of a set also makes the set open.

- `date_is_bce()`: tests whether one or more messy dates are found
  before the common era, i.e. carry a negative (astronomical) year. Note
  that astronomical year zero (`"0000"`, historically 1 BCE) is not
  sign-negative and so returns `FALSE`; it is handled natively as a
  non-negative year throughout, which R's proleptic Gregorian `Date`
  supports directly.

- `date_is_empty()`: tests whether a messy date is the empty set,
  written [`{}`](https://rdrr.io/r/base/Paren.html). The empty set names
  no dates. It is the result, for example, of an intersection of two
  dates that do not overlap. ISO 8601-2:2019 requires a set to have at
  least one member, so [`{}`](https://rdrr.io/r/base/Paren.html) is a
  messydates extension to the standard. A missing value (`NA`) is not
  the empty set: `NA` is a date that is not known, and
  [`{}`](https://rdrr.io/r/base/Paren.html) is known to contain no date.

## Examples

``` r
is_messydate(as_messydate("2012-01-01"))
#> [1] TRUE
is_messydate(as.Date("2012-01-01"))
#> [1] FALSE
date_is_intersecting(as_messydate(c("2012-01", "2012-01")),
  as_messydate(c("2012-01-01..2012-02-22", "2012-02-01..2012-02-22")))
#> [1]  TRUE FALSE
# two records of an event can match if their dates are within a day
date_is_intersecting(as_messydate("2012-01-31"), as_messydate("2012-02-01"),
  within = 1)
#> [1] TRUE
date_is_subset(as_messydate(c("2012-01-01", "2012-01-01..2012-01-03",
  "2012-01-01")), as_messydate(c("2012-01", "2012-01", "2012-02")))
#> [1]  TRUE  TRUE FALSE
date_is_similar(as_messydate("2012-06-02"), as_messydate("2012-02-06"))
#> [1] TRUE
date_is_similar(as_messydate("2012-06-22"), as_messydate("2012-02-06"))
#> [1] FALSE
date_is_precise(as_messydate(c("2012-06-02", "2012-06")))
#> [1]  TRUE FALSE
date_is_precise(as_messydate(c("2012-06-02 14:30:00", "2012-06-02 ~14")))
#> [1]  TRUE FALSE
date_is_uncertain(as_messydate(c("2012-06-02", "2012-06-02?")))
#> [1] FALSE  TRUE
date_is_approximate(as_messydate(c("2012-06-02~", "2012-06-02")))
#> [1]  TRUE FALSE
date_is_open(as_messydate(c("..2012-06-02", "2012-06-02..", "2012-06-02")))
#> [1]  TRUE  TRUE FALSE
date_is_bce(as_messydate(c("2012-06-02", "-2012-06-02")))
#> [1] FALSE  TRUE
date_is_empty(as_messydate(c("{}", "2012-06-02", NA)))
#> [1]  TRUE FALSE    NA
```
