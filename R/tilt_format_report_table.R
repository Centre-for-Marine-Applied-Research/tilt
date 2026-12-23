#' Formats tables for typst summary report
#'
#' @param report_table Table to include in the summary report.
#'
#' @param transpose Logical argument indicating whether to transpose
#'   \code{report_table} before applying the format. Use the default \code{TRUE}
#'   for the deployment table. Set to \code{FALSE} for the document history
#'   table.
#'
#' @return Returns a data frame that will render nicely in the typst report.
#'   Every cell is converted to text inside square brackets and separated with
#'   ",", as expected by the typst table function.
#'
#' @importFrom dplyr across everything mutate select
#'
#' @export
#'
#' @examples
#' path <- system.file("extdata", package = "tilt")
#' metadata <- tilt_read_tracking(path, file = "tilt_tracking_example.xlsx")
#'
#' report_table <- tilt_write_report_table(metadata)
#' tilt_format_report_table(report_table)
#'
#' # a table that should not be transposed (e.g., document history)
#' doc_history <- data.frame(
#'   Version = 1,
#'   Date = "2025-01-10",
#'   Notes = "First version"
#' )
#' tilt_format_report_table(doc_history, transpose = FALSE)

tilt_format_report_table <- function(report_table, transpose = TRUE) {
  if (isTRUE(transpose)) {
    # transpose table and make the column names the first column
    report_table <- report_table %>%
      t() %>%
      data.frame()

    report_table$col1 <- rownames(report_table)
    report_table <- report_table %>%
      dplyr::select(col1, col2 = 1)
  }

  report_table %>%
    mutate(
      across(.cols = everything(), .fns = ~ as.character(.x)),
      across(.cols = everything(), .fns = ~ paste0("[", .x, "],"))
    ) %>%
    t()
}
