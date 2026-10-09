#' Create metaboTypeR Configuration
#'
#' @param lights_on Hour lights turn on (0-23)
#' @param lights_off Hour lights turn off (0-23)
#' @param rer_min Minimum acceptable RER
#' @param rer_max Maximum acceptable RER
#' @param max_food_event Maximum food event (g)
#' @param max_water_event Maximum water event (g)
#' @param max_bodymass Maximum body mass (g)
#' @param bodymass_deviation Allowed local deviation
#' @param min_ped_event Minimum movement event
#' @param min_all_event Minimum cage movement event
#' @param max_ped_event Maximum movement event
#' @param max_all_event Maximum cage movement event
#' @param experiment_length_hours Maximum experiment duration
#'
#' @return A metabo_config object.
#'
#' @export

metabo_config <- function(

  lights_on,
  lights_off,

  rer_min = 0.6,
  rer_max = 1.2,

  max_food_event = 1,
  max_water_event = 1,

  max_bodymass = 50,
  bodymass_deviation = 0.05,

  min_ped_event = 0.1,
  min_all_event = 0.15,

  max_ped_event = 200,
  max_all_event = 300,

  experiment_length_hours = 312

) {

  cfg <- list(

    lights_on = lights_on,
    lights_off = lights_off,

    rer_min = rer_min,
    rer_max = rer_max,

    max_food_event = max_food_event,
    max_water_event = max_water_event,

    max_bodymass = max_bodymass,
    bodymass_deviation = bodymass_deviation,

    min_ped_event = min_ped_event,
    min_all_event = min_all_event,

    max_ped_event = max_ped_event,
    max_all_event = max_all_event,

    experiment_length_hours =
      experiment_length_hours

  )

  class(cfg) <- "metabo_config"

  cfg

}

validate_config <- function(config) {

  if (
    !inherits(
      config,
      "metabo_config"
    )
  ) {
    stop(
      "Must provide a metabo_config object.",
      call. = FALSE
    )
  }

  invisible(TRUE)

}
