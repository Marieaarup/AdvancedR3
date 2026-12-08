
#' Discriptive table
#'
#' @param data
#'
#' @returns "A data.frame/tibble"

create_table_descriptive_stats <- function(data) {
  data |>
    dplyr::select(tidyselect::where(is.numeric)) |>
    tidyr::pivot_longer(tidyr::everything()) |>
    dplyr::group_by(name) |>
    dplyr::summarise(across(value, list(
      mean = mean,
      sd = sd
    )))
}
