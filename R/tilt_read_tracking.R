#' Read tilt meter deployment metadata
#'
#' @param path File path to the folder with the metadata file. Default is the
#'   metadata_tracking folder on the CMAR R drive.
#'
#' @param file Name of the metadata file, including file extension. Must be a
#'   ".xlsx" file. Default is "tilt_meter_deployment_tracking.xlsx".
#'
#' @param sheet Name of the sheet to read in.
#'
#' @return Returns a data frame of the metadata tracking sheet.
#'
#' @importFrom dplyr across any_of mutate
#' @importFrom readxl read_excel
#' @importFrom sensorstrings ss_convert_coords_from_ddm_to_dd
#' @importFrom stringr str_remove
#' @importFrom tidyr separate
#'
#' @export
#'
#' @examples
#' path <- system.file("extdata", package = "tilt")
#'
#' tracking <- tilt_read_tracking(path, file = "tilt_tracking_example.xlsx")

tilt_read_tracking <- function(path = NULL, file = NULL, sheet = NULL) {
  if (is.null(path)) {
    path <- "R:/tracking_sheets/metadata_tracking"
  }

  if (is.null(file)) {
    file <- "tilt_meter_deployment_tracking.xlsx"
  }

  if (is.null(sheet)) {
    sheet <- "tracker"
  }

  read_excel(
    path = paste0(path, "/", file),
    sheet = sheet
  ) |>
    ss_convert_coords_from_ddm_to_dd() |>
    mutate(
      deployment_time_utc = format(deployment_time_utc, "%H:%M:%S"),
      retrieval_time_utc = format(retrieval_time_utc, "%H:%M:%S")
    )
  # separate(
  #   deployment_time_utc,
  #   into = c(NA, "deployment_time_utc"),
  #   sep = " "
  # ) |>
  # separate(
  #   retrieval_time_utc,
  #   into = c(NA, "retrieval_time_utc"),
  #   sep = " "
  # )
}
