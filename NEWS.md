
# cld (development version)

## New features

* Validate that p-values are numeric and within `[0, 1]`. Choose how missing
  p-values are handled with `na_action`: error by default, omit with a warning,
  or explicitly treat them as not significant.
* Detect incomplete comparison sets. Warn by default, optionally error, or
  explicitly use `incomplete = "one_vs_all"` or `incomplete = "partial"`.
  Printed CLDs identify one-vs-all or partial comparison scope.
* Accept either triangle of a pairwise p-value matrix and reject matrices with
  conflicting values for the same pair.
* Collapse duplicate pairwise comparisons with matching p-values and reject
  contradictory duplicates.
* Align shared letters to the same position in `as_cld()` output, treating each
  character in `cld` as one letter and preserving a supplied `spaced_cld`.
* Preserve missing letters as `NA` in generated `spaced_cld` values and handle
  empty inputs without warnings.
* Support `DescTools::ConoverTest()` and `DescTools::DunnTest()` results with
  `out.list = FALSE`. For a two-group Conover result, supply `group_names` because
  DescTools does not retain the group names.
* Accept `group_names` to resolve DescTools comparison labels containing
  hyphens, and use the Dunn result's p-value matrix when available.

## Bug fixes and behavior changes

* Preserve group names containing hyphens using unique temporary identifiers
  when groups are available separately. This is now silent by default; set
  `quiet_hyphen_warning = FALSE` to show an informational message.
* Preserve spaces and other characters in DescTools group names by default.
  Reject ambiguous comparison labels and cleaning options that merge groups.
* Correctly handle DescTools list results with a single pairwise comparison.

## Documentation

* Convert package vignettes from R Markdown to Quarto while retaining their
  existing content.

# cld 0.0.1

* Initial version
