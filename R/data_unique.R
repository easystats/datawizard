#' @title Keep only one row from all with duplicated IDs
#'
#' @description From all rows with at least one duplicated ID,
#' keep only one. Methods for selecting the duplicated row are
#' either the first duplicate, the last duplicate, or the "best"
#' duplicate (default), based on the duplicate with the smallest
#' number of `NA`. In case of ties, it picks the first
#' duplicate, as it is the one most likely to be valid and
#' authentic, given practice effects.
#'
#' Contrarily to `dplyr::distinct()`, `data_unique()` keeps all columns.
#'
#' @param keep The method to be used for duplicate selection, either "best"
#'   (the default), "first", or "last".
#' @inheritParams extract_column_names
#'
#' @return A data frame, containing only the chosen duplicates.
#' @seealso [data_duplicated()]
#' @examples
#' df1 <- data.frame(
#'   id = c(1, 2, 3, 1, 3),
#'   item1 = c(NA, 1, 1, 2, 3),
#'   item2 = c(NA, 1, 1, 2, 3),
#'   item3 = c(NA, 1, 1, 2, 3)
#' )
#'
#' data_unique(df1, select = "id")
#' @export
data_unique <- function(
  data,
  select = NULL,
  keep = "best",
  exclude = NULL,
  ignore_case = FALSE,
  regex = FALSE,
  verbose = TRUE
) {
  UseMethod("data_unique")
}


#' @export
data_unique.data.frame <- function(
  data,
  select = NULL,
  keep = "best",
  exclude = NULL,
  ignore_case = FALSE,
  regex = FALSE,
  verbose = TRUE
) {
  select <- .select_nse(
    select,
    data,
    exclude = exclude,
    ignore_case = ignore_case,
    regex = regex,
    verbose = verbose
  )

  ids <- .row_ids(data[select])
  first_rows <- which(!duplicated(ids))

  # if no duplicates, return the original data
  if (length(first_rows) == nrow(data)) {
    return(data)
  }

  # count number of duplicates
  dups.n <- nrow(data) - length(first_rows)

  rows <- seq_len(nrow(data))
  if (keep == "best") {
    # start with the rows that have the fewest missing values
    rows <- order(rowSums(is.na(data)))
  } else if (keep == "last") {
    rows <- rev(rows)
  }

  # the first of these rows for each ID, in the order of the IDs in the data
  out <- data[rows[match(ids[first_rows], ids[rows])], , drop = FALSE]

  # automatic row names count the first rows of the IDs
  if (!insight::object_has_rownames(data) && !inherits(data, "tbl_df")) {
    rownames(out) <- first_rows
  }

  if (verbose) {
    dup.msg <- sprintf(
      "(%s duplicates removed, with method '%s')",
      dups.n,
      keep
    )
    dup.msg <- paste0(dup.msg, ifelse(dups.n != 69, "", " 69... nice"))
    insight::format_alert(dup.msg)
  }

  out
}


#' @export
data_unique.grouped_df <- function(
  data,
  select = NULL,
  keep = "best",
  exclude = NULL,
  ignore_case = FALSE,
  regex = FALSE,
  verbose = TRUE
) {
  select <- .select_nse(
    select,
    data,
    exclude = exclude,
    ignore_case = ignore_case,
    regex = regex,
    verbose = verbose
  )

  grps <- attr(data, "groups", exact = TRUE)
  grps <- grps[[".rows"]]

  data2 <- as.data.frame(data_ungroup(data))

  out <- lapply(grps, function(x) {
    data_unique.data.frame(
      data2[x, ],
      select = select,
      keep = keep,
      verbose = verbose
    )
  })

  # the groups have fewer rows now
  n_rows <- vapply(out, nrow, integer(1))
  groups <- attr(data, "groups", exact = TRUE)
  groups[[".rows"]][] <- unname(split(
    seq_len(sum(n_rows)),
    factor(rep(seq_along(n_rows), n_rows), levels = seq_along(n_rows))
  ))

  out <- do.call(rbind, out)

  if (!insight::object_has_rownames(data)) {
    rownames(out) <- NULL
  }

  class(out) <- class(data)
  attr(out, "groups") <- groups

  out
}


# helper -----------------------------------------------------------------------

# One ID per combination of values in the columns. The values are replaced by
# integer codes, because pasting the values themselves is ambiguous, e.g.
# `paste("a_b", "c", sep = "_")` equals `paste("a", "b_c", sep = "_")`.
.row_ids <- function(data) {
  if (!ncol(data)) {
    insight::format_error("No columns selected.")
  }
  codes <- lapply(data, function(i) {
    i <- as.character(i)
    match(i, unique(i))
  })
  do.call(paste, c(unname(codes), sep = "_"))
}
