#' metaboTypeR Plot Theme
#'
#' @return ggplot theme.
#'
#' @export

theme_metabo <- function() {

  ggplot2::theme_bw() +

    ggplot2::theme(

      plot.title =

        ggplot2::element_text(
          face = "bold",
          size = 14
        ),

      plot.subtitle =

        ggplot2::element_text(
          size = 11
        ),

      axis.title =

        ggplot2::element_text(
          face = "bold"
        ),

      panel.grid.minor =

        ggplot2::element_blank(),

      panel.grid.major.y =

        ggplot2::element_blank()

    )

}
