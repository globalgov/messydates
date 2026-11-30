# Package index

## Retain

Read imprecise dates into the `mdate` class, and keep their imprecision.

### Make

These functions make messy dates from text, numbers, and other date
classes:

- [`as_messydate()`](https://globalgov.github.io/messydates/reference/coerce_to.md)
  [`mdate()`](https://globalgov.github.io/messydates/reference/coerce_to.md)
  :

  Coercion from common date classes to `mdate`

### Check

This function reports which values could not be read, and why:

- [`parse_problems()`](https://globalgov.github.io/messydates/reference/parse_problems.md)
  : Diagnose unparseable dates

### Mark

These functions add or remove ISO 8601-2 notation, such as approximate,
uncertain, unspecified, or open:

- [`tag_approximate()`](https://globalgov.github.io/messydates/reference/parse_tag.md)
  [`tag_uncertain()`](https://globalgov.github.io/messydates/reference/parse_tag.md)
  [`tag_unspecified()`](https://globalgov.github.io/messydates/reference/parse_tag.md)
  [`tag_before()`](https://globalgov.github.io/messydates/reference/parse_tag.md)
  [`tag_after()`](https://globalgov.github.io/messydates/reference/parse_tag.md)
  [`untag()`](https://globalgov.github.io/messydates/reference/parse_tag.md)
  : Tag dates as approximate, uncertain, unspecified, or open

## Reason

Work with the compatible set of each date, without resolving it.

### Ask

These predicates give `TRUE` or `FALSE` for each date (`date_is_*()`):

- [`is_messydate()`](https://globalgov.github.io/messydates/reference/operate_statements.md)
  [`date_is_intersecting()`](https://globalgov.github.io/messydates/reference/operate_statements.md)
  [`date_is_subset()`](https://globalgov.github.io/messydates/reference/operate_statements.md)
  [`date_is_similar()`](https://globalgov.github.io/messydates/reference/operate_statements.md)
  [`date_is_precise()`](https://globalgov.github.io/messydates/reference/operate_statements.md)
  [`date_is_uncertain()`](https://globalgov.github.io/messydates/reference/operate_statements.md)
  [`date_is_approximate()`](https://globalgov.github.io/messydates/reference/operate_statements.md)
  [`date_is_open()`](https://globalgov.github.io/messydates/reference/operate_statements.md)
  [`date_is_bce()`](https://globalgov.github.io/messydates/reference/operate_statements.md)
  [`date_is_empty()`](https://globalgov.github.io/messydates/reference/operate_statements.md)
  : Logical statements on messy dates

### Measure

These functions and operators give a number for each date
(`date_by_*()`):

- [`date_by_intersecting()`](https://globalgov.github.io/messydates/reference/operate_within.md)
  : Proportion of day pairs within a tolerance
- [`` `%l%` ``](https://globalgov.github.io/messydates/reference/operate_proportional.md)
  [`` `%g%` ``](https://globalgov.github.io/messydates/reference/operate_proportional.md)
  [`` `%ge%` ``](https://globalgov.github.io/messydates/reference/operate_proportional.md)
  [`` `%le%` ``](https://globalgov.github.io/messydates/reference/operate_proportional.md)
  [`` `%><%` ``](https://globalgov.github.io/messydates/reference/operate_proportional.md)
  [`` `%>=<%` ``](https://globalgov.github.io/messydates/reference/operate_proportional.md)
  : Proportion of messy dates meeting logical test

### Compare and combine

These operators compare, combine, and shift messy dates:

- [`` `<`( ``*`<mdate>`*`)`](https://globalgov.github.io/messydates/reference/operate_inequalities.md)
  [`` `>`( ``*`<mdate>`*`)`](https://globalgov.github.io/messydates/reference/operate_inequalities.md)
  [`` `<=`( ``*`<mdate>`*`)`](https://globalgov.github.io/messydates/reference/operate_inequalities.md)
  [`` `>=`( ``*`<mdate>`*`)`](https://globalgov.github.io/messydates/reference/operate_inequalities.md)
  : Logical operations on messy dates
- [`` `%intersect%` ``](https://globalgov.github.io/messydates/reference/operate_set.md)
  [`` `%union%` ``](https://globalgov.github.io/messydates/reference/operate_set.md)
  : Set operations for messy dates
- [`` `+`( ``*`<mdate>`*`)`](https://globalgov.github.io/messydates/reference/operate_arithmetic.md)
  [`` `-`( ``*`<mdate>`*`)`](https://globalgov.github.io/messydates/reference/operate_arithmetic.md)
  : Arithmetic operations for messydates
- [`seq(`*`<mdate>`*`)`](https://globalgov.github.io/messydates/reference/convert_sequence.md)
  : Sequence method for messydates

### Describe

These functions list, extract, and draw what a messy date can be:

- [`compatible_dates()`](https://globalgov.github.io/messydates/reference/convert_expand.md)
  : The compatible dates of messy dates
- [`year(`*`<mdate>`*`)`](https://globalgov.github.io/messydates/reference/component_extract.md)
  [`month(`*`<mdate>`*`)`](https://globalgov.github.io/messydates/reference/component_extract.md)
  [`mday(`*`<mdate>`*`)`](https://globalgov.github.io/messydates/reference/component_extract.md)
  [`hour(`*`<mdate>`*`)`](https://globalgov.github.io/messydates/reference/component_extract.md)
  [`minute(`*`<mdate>`*`)`](https://globalgov.github.io/messydates/reference/component_extract.md)
  [`second(`*`<mdate>`*`)`](https://globalgov.github.io/messydates/reference/component_extract.md)
  [`tz(`*`<mdate>`*`)`](https://globalgov.github.io/messydates/reference/component_extract.md)
  [`precision()`](https://globalgov.github.io/messydates/reference/component_extract.md)
  : Extracting components from messy dates
- [`plot(`*`<mdate>`*`)`](https://globalgov.github.io/messydates/reference/plot_mdate.md)
  : Plot messy dates

## Resolve

Choose one date from each compatible set, by a rule that you state.

### Resolve

These functions resolve messy dates to their extremes, central tendency,
or a random draw:

- [`vmin()`](https://globalgov.github.io/messydates/reference/resolve_extrema.md)
  [`min(`*`<mdate>`*`)`](https://globalgov.github.io/messydates/reference/resolve_extrema.md)
  [`range(`*`<mdate>`*`)`](https://globalgov.github.io/messydates/reference/resolve_extrema.md)
  [`vmax()`](https://globalgov.github.io/messydates/reference/resolve_extrema.md)
  [`max(`*`<mdate>`*`)`](https://globalgov.github.io/messydates/reference/resolve_extrema.md)
  : Resolves messy dates into an extrema
- [`median(`*`<mdate>`*`)`](https://globalgov.github.io/messydates/reference/resolve_tendency.md)
  [`vmedian()`](https://globalgov.github.io/messydates/reference/resolve_tendency.md)
  [`mean(`*`<mdate>`*`)`](https://globalgov.github.io/messydates/reference/resolve_tendency.md)
  [`vmean()`](https://globalgov.github.io/messydates/reference/resolve_tendency.md)
  [`modal()`](https://globalgov.github.io/messydates/reference/resolve_tendency.md)
  [`vmodal()`](https://globalgov.github.io/messydates/reference/resolve_tendency.md)
  : Resolves messy dates into a central tendency
- [`random()`](https://globalgov.github.io/messydates/reference/resolve_probabilistically.md)
  [`vrandom()`](https://globalgov.github.io/messydates/reference/resolve_probabilistically.md)
  : Resolves messy dates by a random draw

### Convert

These methods convert messy dates to `Date`, `POSIXct`, and `POSIXlt`,
with a resolution rule:

- [`as.Date(`*`<mdate>`*`)`](https://globalgov.github.io/messydates/reference/coerce_from.md)
  [`as.POSIXct(`*`<mdate>`*`)`](https://globalgov.github.io/messydates/reference/coerce_from.md)
  [`as.POSIXlt(`*`<mdate>`*`)`](https://globalgov.github.io/messydates/reference/coerce_from.md)
  [`as.data.frame(`*`<mdate>`*`)`](https://globalgov.github.io/messydates/reference/coerce_from.md)
  [`as.double(`*`<mdate>`*`)`](https://globalgov.github.io/messydates/reference/coerce_from.md)
  [`as_datetime(`*`<mdate>`*`)`](https://globalgov.github.io/messydates/reference/coerce_from.md)
  :

  Coercion from `mdate` to common date classes

## Class and data

The `mdate` and `mduration` classes, and example data.

### Classes

- [`new_messydate()`](https://globalgov.github.io/messydates/reference/class_mdate.md)
  [`validate_messydate()`](https://globalgov.github.io/messydates/reference/class_mdate.md)
  [`make_messydate()`](https://globalgov.github.io/messydates/reference/class_mdate.md)
  [`print(`*`<mdate>`*`)`](https://globalgov.github.io/messydates/reference/class_mdate.md)
  [`format(`*`<mdate>`*`)`](https://globalgov.github.io/messydates/reference/class_mdate.md)
  : A flexible date class for messy dates

- [`new_messyduration()`](https://globalgov.github.io/messydates/reference/class_mduration.md)
  [`validate_messyduration()`](https://globalgov.github.io/messydates/reference/class_mduration.md)
  [`make_messyduration()`](https://globalgov.github.io/messydates/reference/class_mduration.md)
  [`print(`*`<mduration>`*`)`](https://globalgov.github.io/messydates/reference/class_mduration.md)
  : A flexible duration class for messy durations

- [`vec_ptype2(`*`<mdate.mdate>`*`)`](https://globalgov.github.io/messydates/reference/class_methods.md)
  [`vec_cast(`*`<mdate.mdate>`*`)`](https://globalgov.github.io/messydates/reference/class_methods.md)
  :

  Vector methods for `mdate` objects

### Data

- [`battles`](https://globalgov.github.io/messydates/reference/battles.md)
  : Dates of battles in 2001
