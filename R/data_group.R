#' @title Create a grouped data frame
#' @name data_group
#'
#' @description This function is comparable to `dplyr::group_by()`, but just
#' following the **datawizard** function design. `data_ungroup()` removes the
#' grouping information from a grouped data frame.
#'
#' @param data A data frame
#' @inheritParams extract_column_names
#'
#' @return A grouped data frame, i.e. a data frame with additional information
#' about the grouping structure saved as attributes.
#'
#' @examplesIf requireNamespace("poorman")
#' data(efc)
#' suppressPackageStartupMessages(library(poorman, quietly = TRUE))
#'
#' # total mean
#' efc %>%
#'   summarize(mean_hours = mean(c12hour, na.rm = TRUE))
#'
#' # mean by educational level
#' efc %>%
#'   data_group(c172code) %>%
#'   summarize(mean_hours = mean(c12hour, na.rm = TRUE))
#' @export
data_group <- function(
  data,
  select = NULL,
  exclude = NULL,
  ignore_case = FALSE,
  regex = FALSE,
  verbose = TRUE,
  ...
) {
  # variables for grouping
  select <- .select_nse(
    select,
    data,
    exclude,
    ignore_case = ignore_case,
    regex = regex,
    verbose = verbose
  )
  my_grid <- as.data.frame(data)[select]
  # one ID for each combination of values. Values are replaced by integer codes,
  # because pasted values can be ambiguous
  ids <- do.call(
    paste,
    unname(lapply(my_grid, function(i) match(i, unique(i))))
  )

  # create grid with all combinations of values that occur in the data
  my_grid <- my_grid[!duplicated(ids), , drop = FALSE]
  rownames(my_grid) <- NULL
  # character values are sorted by their first appearance
  my_grid[] <- lapply(my_grid, function(i) {
    if (is.character(i)) {
      i <- factor(i, levels = unique(i))
    }
    i
  })
  # sort grid
  sorted <- do.call(order, unname(as.list(my_grid)))
  my_grid <- my_grid[sorted, , drop = FALSE]

  # row numbers for each combination
  my_grid[[".rows"]] <- unname(split(
    seq_along(ids),
    factor(ids, levels = unique(ids)[sorted])
  ))
  attr(my_grid, ".drop") <- TRUE

  attr(data, "groups") <- my_grid
  class(data) <- unique(c("grouped_df", "data.frame"), class(data))

  data
}


#' @rdname data_group
#' @export
data_ungroup <- function(data, verbose = TRUE, ...) {
  attr(data, "groups") <- NULL
  class(data) <- unique(setdiff(class(data), "grouped_df"))

  data
}
