#' Print (abbreviated) \code{matrix}
#'
#' @description
#' This function prints a (possibly abbreviated) \code{matrix}.
#'
#' @references
#' This function is a modified version of `pprint()` from the `{ramify}`
#' package.
#'
#' @param x \[`atomic()` | `matrix`\]\cr
#' The object to be printed.
#'
#' @param rowdots \[`integer(1)`\]\cr
#' The row number which is replaced by \code{...} (together with all following
#' rows except for the last one). All rows are printed if this would hide only
#' a single row.
#'
#' @param coldots \[`integer(1)`\]\cr
#' The column number which is replaced by \code{...} (together with all
#' following columns except for the last one). All columns are printed if this
#' would hide only a single column.
#'
#' If \code{x} is a vector, its elements from position \code{coldots} on are
#' replaced by \code{...} (except for the last one).
#'
#' @param digits \[`integer(1)`\]\cr
#' The number of printed decimal places if input \code{x} is \code{numeric}.
#'
#' @param label \[`character(1)`\]\cr
#' A label for \code{x}, which is printed in front.
#'
#' @param simplify \[`logical(1)`\]\cr
#' Print a matrix on a single line?
#'
#' @param details \[`logical(1)`\]\cr
#' Print the type and dimension of \code{x}?
#'
#' @return
#' Invisibly returns \code{x}.
#'
#' @export
#' @keywords packaging
#' @family package helpers
#'
#' @examples
#' print_matrix(x = 1, label = "single numeric")
#' print_matrix(x = LETTERS[1:26], label = "letters")
#' print_matrix(x = 1:3, coldots = 2)
#' print_matrix(x = matrix(rnorm(99), ncol = 1), label = "single column matrix")
#' print_matrix(x = matrix(1:100, nrow = 1), label = "single row matrix")
#' print_matrix(x = matrix(LETTERS[1:24], ncol = 6), label = "big matrix")
#' print_matrix(x = diag(5), coldots = 2, rowdots = 2, simplify = TRUE)

print_matrix <- function(
    x, rowdots = 4, coldots = 4, digits = 2, label = NULL, simplify = FALSE,
    details = !simplify
  ) {
  input_check_response(
    check = checkmate::check_atomic(x),
    var_name = "x"
  )
  checkmate::assert_int(rowdots, lower = 1)
  checkmate::assert_int(coldots, lower = 1)
  checkmate::assert_int(digits)
  checkmate::assert_flag(details)
  checkmate::assert_flag(simplify)
  if (!is.null(label)) {
    label <- as.character(label)
    stopifnot(length(label) == 1)
  }
  input <- x
  if (is.numeric(x)) x <- round(x, digits)
  if (!is.null(label)) cat(label, ": ")
  if (length(x) == 1) {
    cat(x)
  } else if (!is.matrix(x)) {
    if (details) {
      cat(typeof(input), "vector of length", length(x), "\n")
    }
    if (length(x) > coldots) {
      x <- c(x[seq_len(coldots - 1)], "...", x[length(x)])
    }
    cat(x)
  } else {
    if (details) {
      cat(
        paste(dim(x), collapse = " x "), "matrix of",
        paste0(typeof(input), "s"), "\n"
      )
    }
    row_labs <- if (is.null(rownames(x))) {
      paste0("[", seq_len(nrow(x)), ",]")
    } else {
      rownames(x)
    }
    col_labs <- if (is.null(colnames(x))) {
      paste0("[,", seq_len(ncol(x)), "]")
    } else {
      colnames(x)
    }

    ### rows and columns to print (NA marks the dots)
    rows <- seq_len(nrow(x))
    if (nrow(x) > rowdots + 1) {
      rows <- c(seq_len(rowdots - 1), NA, nrow(x))
    }
    cols <- seq_len(ncol(x))
    if (ncol(x) > coldots + 1) {
      cols <- c(seq_len(coldots - 1), NA, ncol(x))
    }
    row_labs <- row_labs[rows]
    row_labs[is.na(rows)] <- "..."
    col_labs <- col_labs[cols]
    col_labs[is.na(cols)] <- "..."
    res <- x
    if (nrow(x) > 2 || ncol(x) > 2) {
      res <- matrix(as.character(x), nrow(x), ncol(x))[rows, cols, drop = FALSE]
      res[is.na(rows), ] <- "..."
      res[, is.na(cols)] <- "..."
    }
    if (simplify) {
      res <- apply(res, 1, paste, collapse = " ")
      cat(paste("[", paste(res, collapse = "; "), "]"))
    } else {
      prmatrix(
        res, rowlab = row_labs, collab = col_labs, quote = FALSE, right = TRUE
      )
    }
  }
  return(invisible(input))
}
