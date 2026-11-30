# Functions that have been renamed, superseded, or are no longer working

**\[deprecated\]** Generally these functions have been superseded or
renamed. Upon using them, a message is provided directing the user to
the new function. However, at this stage of package development, we
generally clear older defunct functions at each minor release, and so
you are strongly encouraged to use the new functions/names/syntax
wherever possible and update your scripts accordingly.

## Usage

``` r
as_approximate(x, component = NULL)

as_uncertain(x, component = NULL)

is_precise(x)

is_uncertain(x)

is_approximate(x)

is_bce(x)

is_similar(x, y)

approximate(x, component = NULL)

uncertain(x, component = NULL)

on_or_before(x)

on_or_after(x)

is_intersecting(x, y)

is_subset(x, y)

expand(x, approx_range = 0, by = "day")

contract(x, collapse = TRUE)

md_problems(x)
```

## Arguments

- x, y:

  `mdate` objects.

- component:

  The component to tag. See
  [parse_tag](https://globalgov.github.io/messydates/reference/parse_tag.md).

- approx_range:

  See
  [convert_expand](https://globalgov.github.io/messydates/reference/convert_expand.md).

- by:

  Granularity of enumeration, "day" by default.

- collapse:

  Should a range that covers a whole month or year become that month or
  year? `TRUE` by default.

## Functions

- `as_approximate()`: Deprecated on 2026-07-09. Removed in messydates
  1.3.0.

- `as_uncertain()`: Deprecated on 2026-07-09. Removed in messydates
  1.3.0.

- `is_precise()`: Deprecated in messydates 1.2.0. Removed in 1.4.0. Use
  [`date_is_precise()`](https://globalgov.github.io/messydates/reference/operate_statements.md).

- `is_uncertain()`: Deprecated in messydates 1.2.0. Removed in 1.4.0.
  Use
  [`date_is_uncertain()`](https://globalgov.github.io/messydates/reference/operate_statements.md).

- `is_approximate()`: Deprecated in messydates 1.2.0. Removed in 1.4.0.
  Use
  [`date_is_approximate()`](https://globalgov.github.io/messydates/reference/operate_statements.md).

- `is_bce()`: Deprecated in messydates 1.2.0. Removed in 1.4.0. Use
  [`date_is_bce()`](https://globalgov.github.io/messydates/reference/operate_statements.md).

- `is_similar()`: Deprecated in messydates 1.2.0. Removed in 1.4.0. Use
  [`date_is_similar()`](https://globalgov.github.io/messydates/reference/operate_statements.md).

- `approximate()`: Deprecated in messydates 1.2.0. Removed in 1.4.0. Use
  [`tag_approximate()`](https://globalgov.github.io/messydates/reference/parse_tag.md).

- `uncertain()`: Deprecated in messydates 1.2.0. Removed in 1.4.0. Use
  [`tag_uncertain()`](https://globalgov.github.io/messydates/reference/parse_tag.md).

- `on_or_before()`: Deprecated in messydates 1.2.0. Removed in 1.4.0.
  Use
  [`tag_before()`](https://globalgov.github.io/messydates/reference/parse_tag.md).

- `on_or_after()`: Deprecated in messydates 1.2.0. Removed in 1.4.0. Use
  [`tag_after()`](https://globalgov.github.io/messydates/reference/parse_tag.md).

- `is_intersecting()`: Deprecated in messydates 1.2.0. Removed in 1.4.0.
  Use
  [`date_is_intersecting()`](https://globalgov.github.io/messydates/reference/operate_statements.md),
  which is element-wise.

- `is_subset()`: Deprecated in messydates 1.2.0. Removed in 1.4.0. Use
  [`date_is_subset()`](https://globalgov.github.io/messydates/reference/operate_statements.md),
  which is element-wise.

- `expand()`: Deprecated in messydates 1.2.0. Removed in 1.4.0. Use
  [`compatible_dates()`](https://globalgov.github.io/messydates/reference/convert_expand.md).
  The argument `by` is not in
  [`compatible_dates()`](https://globalgov.github.io/messydates/reference/convert_expand.md).
  To make a sequence of times, use
  [`seq()`](https://rdrr.io/r/base/seq.html).

- `contract()`: Deprecated in messydates 1.2.0. Removed in 1.4.0. Use
  [`as_messydate()`](https://globalgov.github.io/messydates/reference/coerce_to.md)
  on a list of dates, or `as_messydate(compatible_dates(x))` for an
  `mdate`.

- `md_problems()`: Deprecated in messydates 1.2.0. Removed in 1.4.0. Use
  [`parse_problems()`](https://globalgov.github.io/messydates/reference/parse_problems.md).
