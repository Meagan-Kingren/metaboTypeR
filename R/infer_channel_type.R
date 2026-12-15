#' Infer Channel Metadata
#'
#' Determine biological category and display
#' properties for Promethion channels.
#'
#' @param variable Variable name.
#'
#' @return List containing channel metadata.
#'
#' @export

infer_channel_type <- function(
    variable
) {

  metadata <- list(

    type = "other",

    units = NULL,

    label = variable,

    preferred_plot = "trajectory"

  )

  energy_vars <- c(

    "kcal_hr_M",

    "Tot_EE",
    "Avg_EE",

    "QR_EE_30",
    "QA_EE_15",

    "R_EE_30",
    "A_EE_15"

  )

  feeding_vars <- c(

    "FoodInA_M",
    "Food_QC"

  )

  hydration_vars <- c(

    "WaterInA_M",
    "Water_QC"

  )

  activity_vars <- c(

    "PedMeters_M",
    "PedMeters_QC",

    "AllMeters_M",
    "AllMeters_QC",

    "PedSpeed_Mnz",

    "Still_pct",
    "Sleep_pct"

  )

  substrate_vars <- c(

    "RER_M",
    "RER_QC",

    "VO2_M",
    "VCO2_M"

  )

  bodymass_vars <- c(

    "BodyMass_Mnz",
    "BodyMass_QC"

  )

  if(variable %in% energy_vars) {

    metadata$type <- "energy"

    metadata$units <- "kcal"

    metadata$label <- "Energy Expenditure"

    metadata$preferred_plot <- "trajectory"

  }

  if(variable %in% feeding_vars) {

    metadata$type <- "feeding"

    metadata$units <- "g"

    metadata$label <- "Food Intake"

    metadata$preferred_plot <- "trajectory"

  }

  if(variable %in% hydration_vars) {

    metadata$type <- "hydration"

    metadata$units <- "mL"

    metadata$label <- "Water Intake"

    metadata$preferred_plot <- "trajectory"

  }

  if(variable %in% activity_vars) {

    metadata$type <- "activity"

    metadata$units <- "counts"

    metadata$label <- "Activity"

    metadata$preferred_plot <- "trajectory"

  }

  if(variable %in% substrate_vars) {

    metadata$type <- "substrate"

    metadata$units <- NULL

    metadata$label <- "Substrate Utilization"

    metadata$preferred_plot <- "rhythm"

  }

  if(variable %in% bodymass_vars) {

    metadata$type <- "body_mass"

    metadata$units <- "g"

    metadata$label <- "Body Mass"

    metadata$preferred_plot <- "adaptation"

  }

  metadata

}
