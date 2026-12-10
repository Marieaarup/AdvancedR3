#' Calculate descriptive statistics of each variable.
#'
#' @param data The CV risk dataset.
#'
#' @return A data.frame/tibble.
#'
create_table_descriptive_stats <- function(data) {
  data |>
    dplyr::select(tidyselect::where(is.numeric)) |>
    tidyr::pivot_longer(tidyselect::everything()) |>
    dplyr::group_by(name) |>
    dplyr::summarise(dplyr::across(value, list(mean = mean, sd = sd))) |>
    dplyr::mutate(
      name = name |>
        stringr::str_replace_all("_", " ")
    ) |>
    # Round all number columns to one digit.
    dplyr::mutate(dplyr::across(
      tidyselect::where(is.numeric),
      \(x) round(x, digits = 1)
    )) |>
    # Join the mean and SD columns into one so it looks like, e.g. `2.3 (0.2)`.
    dplyr::mutate(MeanSD = glue::glue("{value_mean} ({value_sd})")) |>
    # Rename the columns so that they will look how you want them to look in
    # the table.
    dplyr::select(Variable = name, `Mean SD` = MeanSD)
}

#' Function for plotting counts
#'
#' @param data cv_risk
#'
#' @returns "A plot object"
create_plot_counts <- function(data) {
  data |>
    dplyr::select(tidyselect::where(is.logical)) |>
    tidyr::pivot_longer(tidyselect::everything()) |>
    dplyr::mutate(
      name = snakecase::to_sentence_case(name)
    ) |>
    ggplot2::ggplot(ggplot2::aes(x = value, fill = value)) +
    ggplot2::geom_bar() +
    ggplot2::facet_wrap(ggplot2::vars(name)) +
    ggplot2::scale_fill_viridis_d() +
    ggplot2::theme_classic() +
    ggplot2::labs(
      y = "Counts",
      x = "Category"
    ) +
    ggplot2::theme(
      legend.position = "none"
    )
}

#' General model for binomial logistic regression
#'
#' @param data transformed_data
#' @param model outcome_death ~ score2_10y
#'
#' @returns logistic regression results

fit_model <- function(data, model) {
  fitted_model <- stats::glm(
    formula = model,
    data = data,
    family = stats::binomial(link = logit)
  )

  fitted_model |>
    broom::tidy(exponentiate = TRUE) |>
    dplyr::mutate(
      model = deparse(model, width.cutoff = 200), .before = everything()
    )
}

#' Fit all models to a given data frame
#'
#' @param data The data frame to fit the model
#'
#' @returns A data frame with results from all models

fit_all_models <- function(data) {
  list(
    outcome_death ~ score2_10y,
    outcome_death ~ ascvd_pce_10y,
    outcome_death ~ score2_10y + gender + age + alcohol_use + smoking,
    outcome_death ~ ascvd_pce_10y + gender + age + alcohol_use + smoking,
    outcome_any_cv_event ~ score2_10y,
    outcome_any_cv_event ~ ascvd_pce_10y,
    outcome_any_cv_event ~ score2_10y + gender + age + alcohol_use + smoking,
    outcome_any_cv_event ~ ascvd_pce_10y + gender + age + alcohol_use + smoking
  ) |>
    purrr::map(\(model) fit_model(data, model = model)) |>
    purrr::list_rbind() |>
    dplyr::mutate(
      outcome = stringr::word(model, 1),
      predictor = stringr::word(model, 3),
      .before = tidyselect::everything()
    )
}
