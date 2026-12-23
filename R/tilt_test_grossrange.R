#' Apply grossrange test to tilt meter variables
#'
#' @details After the gross range flags are assigned, the direction flag
#'   (\code{grossrange_flag_sea_water_to_direction_degree}) is raised from 1
#'   (Pass) to 3 (Suspect/Of Interest) wherever current speed is at or below 5
#'   cm/s (0.05 m/s), because the tilt meter cannot resolve direction reliably
#'   at low speed. A direction that already failed (flag 4) keeps flag 4. Where
#'   speed is \code{NA}, the direction flag is not changed.
#'
#'   Speed is read from \code{sea_water_speed_cm_s} or, if that column is not in
#'   \code{dat}, from \code{sea_water_speed_m_s}. If both are present,
#'   \code{sea_water_speed_cm_s} is used. If \code{dat} has a direction column
#'   but no speed column, the function stops. If \code{dat} has no direction
#'   column, this step is skipped.
#'
#' @param dat Data frame of tilt meter variables in wide format.
#'
#' @param tilt_grossrange_table Data frame with at least 5 columns:
#'   \code{variable}: entries must match the names of the variables being tested
#'   in \code{dat}; \code{sensor_min}: minimum acceptable value;
#'   \code{sensor_max}: maximum accepted value ; \code{user_min}: minimum
#'   reasonable value; \code{user_max}: maximum reasonable value.
#'
#' @param sensor_type Character string indicating which sensor collected the
#'   data. Options are "TCM-1" or "TCM-4". Required when
#'   \code{tilt_grossrange_table} is \code{NULL}; ignored when
#'   \code{tilt_grossrange_table} is supplied.
#'
#' @return Returns \code{dat} with an additional grossrange_flag column for each
#'   tilt meter variable.
#'
#' @importFrom dplyr filter join_by left_join mutate select
#' @importFrom stringr str_remove_all
#' @importFrom tidyr pivot_wider
#'
#' @export
#'
#' @examples
#' path <- system.file("extdata", package = "tilt")
#' files <- list.files(path, pattern = "csv")
#' dat <- tilt_read_data(path, files)
#'
#' dat_qc <- tilt_test_grossrange(dat, sensor_type = "TCM-4")
#'
#' # direction is flagged 3 when speed is 5 cm/s or less
#' table(dat_qc$grossrange_flag_sea_water_to_direction_degree)
#'
#' # user-defined thresholds (sensor_type is not needed)
#' my_table <- data.frame(
#'   variable = c("sea_water_speed_cm_s", "temperature_degree_c"),
#'   sensor_min = c(0, -5),
#'   sensor_max = c(75, 35),
#'   user_min = c(0, 0),
#'   user_max = c(30, 20)
#' )
#' dat_user <- tilt_test_grossrange(dat, tilt_grossrange_table = my_table)
#'

tilt_test_grossrange <- function(
  dat,
  sensor_type,
  tilt_grossrange_table = NULL
) {
  message("applying grossrange test")

  #import default thresholds from internal data file -----------------------
  if (is.null(tilt_grossrange_table)) {
    if (missing(sensor_type) || length(sensor_type) != 1) {
      stop(
        "sensor_type must be one of \"TCM-1\" or \"TCM-4\" ",
        "when tilt_grossrange_table is not supplied"
      )
    }
    sensor_type <- match.arg(sensor_type, c("TCM-1", "TCM-4"))

    tilt_grossrange_table <- tilt_thresholds %>%
      filter(qc_test == "grossrange", sensor_type == !!sensor_type) %>%
      select(-c(qc_test, sensor_type, notes)) %>%
      pivot_wider(values_from = "threshold_value", names_from = "threshold")
  }

  dat <- dat %>%
    tilt_pivot_longer() %>%
    left_join(tilt_grossrange_table, by = join_by(variable)) %>%
    mutate(
      grossrange_flag = case_when(
        value > sensor_max | value < sensor_min ~ 4,
        (value <= sensor_max & value > user_max) |
          (value >= sensor_min & value < user_min) ~ 3,
        value <= user_max & value >= user_min ~ 1,
        TRUE ~ 2
      ),
      grossrange_flag = ordered(grossrange_flag, levels = 1:4)
    ) %>%
    select(-c(sensor_max, sensor_min, user_max, user_min)) %>%
    pivot_wider(
      names_from = variable,
      values_from = c(value, grossrange_flag),
      names_sort = TRUE
    )

  colnames(dat) <- str_remove_all(colnames(dat), "value_")

  # low-speed direction rule ------------------------------------
  dir_flag_col <- "grossrange_flag_sea_water_to_direction_degree"

  if (dir_flag_col %in% colnames(dat)) {
    # speed column and matching threshold (5 cm/s = 0.05 m/s)
    if ("sea_water_speed_cm_s" %in% colnames(dat)) {
      speed <- dat$sea_water_speed_cm_s
      min_speed <- 5

      if ("sea_water_speed_m_s" %in% colnames(dat)) {
        message(
          "dat has sea_water_speed_cm_s and sea_water_speed_m_s; ",
          "using sea_water_speed_cm_s for the low-speed direction rule"
        )
      }
    } else if ("sea_water_speed_m_s" %in% colnames(dat)) {
      speed <- dat$sea_water_speed_m_s
      min_speed <- 0.05
    } else {
      stop(
        "dat has sea_water_to_direction_degree but no speed column. ",
        "Add sea_water_speed_cm_s or sea_water_speed_m_s."
      )
    }

    # raise to at least 3 at low speed; keep 4; leave NA speed alone
    low_speed <- !is.na(speed) & speed <= min_speed
    dir_flag <- as.integer(dat[[dir_flag_col]])

    dat[[dir_flag_col]] <- ordered(
      if_else(low_speed & dir_flag == 1L, 3L, dir_flag),
      levels = 1:4
    )
  }

  dat
}
