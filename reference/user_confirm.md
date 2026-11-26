# User confirmation

This function asks the user a binary question in an interactive R
session. Note that the question is not asked in a non-interactive
session, in which case the default decision is returned.

## Usage

``` r
user_confirm(question = "Question?", default = FALSE)
```

## Arguments

- question:

  \[`character(1)`\]  
  The binary question to ask. It should end with a question mark.

- default:

  \[`logical(1)`\]  
  The default decision, which applies if the user confirms without an
  answer and in non-interactive sessions.

## Value

Either `TRUE` or `FALSE`.

## See also

Other package helpers:
[`Dictionary`](http://loelschlaeger.de/oeli/reference/Dictionary.md),
[`Storage`](http://loelschlaeger.de/oeli/reference/Storage.md),
[`check_missing()`](http://loelschlaeger.de/oeli/reference/check_missing.md),
[`find_namespace_calls()`](http://loelschlaeger.de/oeli/reference/find_namespace_calls.md),
[`find_pkg_functions()`](http://loelschlaeger.de/oeli/reference/find_pkg_functions.md),
[`identical_structure()`](http://loelschlaeger.de/oeli/reference/identical_structure.md),
[`input_check_response()`](http://loelschlaeger.de/oeli/reference/input_check_response.md),
[`match_arg()`](http://loelschlaeger.de/oeli/reference/match_arg.md),
[`package_logo()`](http://loelschlaeger.de/oeli/reference/package_logo.md),
[`print_data.frame()`](http://loelschlaeger.de/oeli/reference/print_data.frame.md),
[`print_matrix()`](http://loelschlaeger.de/oeli/reference/print_matrix.md),
[`system_information()`](http://loelschlaeger.de/oeli/reference/system_information.md),
[`unexpected_error()`](http://loelschlaeger.de/oeli/reference/unexpected_error.md)

## Examples

``` r
if (interactive()) {
  user_confirm("Do you like this function?", default = TRUE)
}
```
