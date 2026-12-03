
# cld (development version)

## New features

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

# cld 0.0.1

* Initial version
