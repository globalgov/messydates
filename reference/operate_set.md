# Set operations for messy dates

`%intersect%` and `%union%` combine two messy dates element by element.
Each element is taken as the set of days that it can be (see
[`compatible_dates()`](https://globalgov.github.io/messydates/reference/convert_expand.md)),
and the result is an `mdate` in the shortest notation for the days in
the intersection or the union. For example, the intersection of
`"2012-01-01..2012-01-05"` and `"2012-01-03..2012-01-08"` is
`"2012-01-03..2012-01-05"`.

- The two vectors are recycled to a common length, as for the
  `date_is_*()` predicates.

- An intersection with no days gives the empty set,
  [`{}`](https://rdrr.io/r/base/Paren.html).

- A missing value on either side gives `NA`.

- If either element is uncertain (`?`) or approximate (`~`), the result
  carries the same mark on the whole date, because the result is no more
  certain than its inputs.

- Days that are not consecutive give a set,
  [`{}`](https://rdrr.io/r/base/Paren.html). A `[]` set ("one member
  of") gives a [`{}`](https://rdrr.io/r/base/Paren.html) set, because
  the result lists the days that remain, not one choice among them.

## Usage

``` r
e1 %intersect% e2

# S3 method for class 'mdate'
e1 %intersect% e2

e1 %union% e2

# S3 method for class 'mdate'
e1 %union% e2
```

## Arguments

- e1, e2:

  `mdate` objects, or objects that
  [`as_messydate()`](https://globalgov.github.io/messydates/reference/coerce_to.md)
  can read.

## Value

An `mdate` vector with the common length of `e1` and `e2`.

## Details

Both kinds of set expand to the same members. For a
[`{}`](https://rdrr.io/r/base/Paren.html) set the result lists the dates
that are shared with (or covered by) the other operand. For a `[]` set
it lists the *candidates* that remain possible, so an empty intersection
rules the other operand out rather than showing no overlap. The
operators work on days, so a time of day is dropped.

## Functions

- ` %intersect% `: Find intersection of sets of messy dates

- ` %union% `: Find union of sets of messy dates

## Examples

``` r
as_messydate("2012-01-01..2012-01-20") %intersect% as_messydate("2012-01")
#>  'mdate' chr "2012-01-01..2012-01-20"
as_messydate("2012-01-01..2012-01-20") %union% as_messydate("2012-01")
#>  'mdate' chr "2012-01"
```
