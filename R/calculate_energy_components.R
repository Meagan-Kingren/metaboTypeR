calculate_energy_components <- function(
    data
) {

  data |>

    dplyr::group_by(

      subject.id,

      group,

      injury,

      housing_temp,

      sex

    ) |>

    dplyr::summarise(

      TEE =

        mean(
          Tot_EE,
          na.rm = TRUE
        ),

      REE =

        mean(
          QR_EE_30,
          na.rm = TRUE
        ),

      AEE =

        mean(
          QA_EE_15,
          na.rm = TRUE
        ),

      Rest_RER =

        mean(
          QR_RER_30,
          na.rm = TRUE
        ),

      Active_RER =

        mean(
          QA_RER_15,
          na.rm = TRUE
        ),

      Rest_Duration =

        mean(
          Rdur_hrs,
          na.rm = TRUE
        ),

      Active_Duration =

        mean(
          Adur_hrs,
          na.rm = TRUE
        ),

      .groups = "drop"

    )

}
