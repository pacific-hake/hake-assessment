#' Workup At-Sea and PacFIN lengths and weights
#'
#' @param atsea.ages An R object with NORPAC ages. The default value is `NULL`,
#'   where the object will be read from a saved object within a directory called
#'   extractedData.
#' @param ncatch An R object of NORPAC catches.
#'   The default value is loaded from the disk using [get_local()].
#'   Otherwise, the R object is typically stored in the `hakedata` environment.
#' @param years A vector of years that you want plotted. The default is to plot
#'   the most recent five years.
#'
#' @return Four figures are saved to the disk. Figures are of length and weight
#' distributions for the at-sea and shoreside sectors.
#' @export
#' @import ggplot2
#' @author Kelli F. Johnson
#'
plot_raw_age <- function(
  atsea.ages = get_local("nages.Rdat"),
  page = get_local("page.Rdat"),
  years = as.numeric(format(Sys.time(), "%Y")) - 0:4,
  xlim_weight = c(0, 3),
  xlim_length = c(0, 70)
) {
  gg <- ggplot(
    dplyr::filter(atsea.ages, Year %in% years),
    aes(group = factor(.data[["Year"]]), na.rm = TRUE)
  ) +
    ylab("At-Sea") +
    labs(col = "Year") +
    plot_theme() +
    theme(legend.position = c(0.85, 0.55)) +
    scale_color_manual(values = plot_colour(n = length(years)))
  g1 <- gg +
    geom_line(
      stat = "density",
      aes(
        x = .data[["LENGTH"]],
        y = after_stat(scaled),
        col = factor(.data[["Year"]])
      )
    ) +
    xlim(xlim_length) +
    xlab("Length (cm)")
  g2 <- gg +
    geom_line(
      stat = "density",
      aes(
        x = .data[["WEIGHT"]],
        y = after_stat(scaled),
        col = factor(.data[["Year"]])
      )
    ) +
    xlim(xlim_weight) +
    xlab("Weight (kg)")

  gg <- ggplot(
    page[page$SAMPLE_YEAR %in% years, ],
    aes(group = factor(.data[["SAMPLE_YEAR"]]), na.rm = TRUE)
  ) +
    ylab("Shoreside") +
    labs(col = "Year") +
    plot_theme() +
    theme(legend.position = c(0.85, 0.55)) +
    scale_color_manual(values = plot_colour(n = length(years)))
  g3 <- gg +
    geom_line(
      stat = "density",
      aes(
        x = .data[["FISH_LENGTH"]] / 10,
        y = after_stat(scaled),
        col = factor(.data[["SAMPLE_YEAR"]])
      )
    ) +
    xlim(xlim_length) +
    xlab("Length (cm)")
  g4 <- gg +
    geom_line(
      stat = "density",
      aes(
        x = .data[["FISH_WEIGHT"]] / 1000,
        y = after_stat(scaled),
        col = factor(.data[["SAMPLE_YEAR"]])
      )
    ) +
    xlim(xlim_weight) +
    xlab("Weight (kg)")

  ignore <- mapply(
    ggplot2::ggsave,
    filename = file.path(
      hakedata_wd(),
      "Figures",
      c(
        "raw_length_AtSea.png",
        "raw_weight_AtSea.png",
        "raw_length_shore.png",
        "raw_weight_shore.png"
      )
    ),
    plot = list(g1, g2, g3, g4),
    MoreArgs = list(width = 7, height = 2.5)
  )

  years <- as.numeric(format(Sys.time(), "%Y")) - 0:10
  shoreside <- page |>
    dplyr::rename_all(tolower) |>
    dplyr::filter(sample_year %in% years) |>
    dplyr::mutate(
      year = sample_year,
      weight = fish_weight / 1000,
      length = fish_length / 10,
      survey_abbrev = "Shoreside",
      usability_code = 0,
      species_common_name = "pacific hake",
      specimen_id = dplyr::row_number()
    ) |>
    tibble::as_tibble()
  lengths_raw_ss <- gfplot::tidy_lengths_raw(
    shoreside,
    survey = c("Shoreside"),
    bin_size = 2,
    year_range = years,
    remove_unsexed = FALSE
  )
  weights_raw_ss <- gfplot::tidy_lengths_raw(
    shoreside |> dplyr::select(-length) |> dplyr::rename(length = weight),
    survey = c("Shoreside"),
    bin_size = 0.1,
    year_range = years,
    remove_unsexed = FALSE
  ) |>
    dplyr::rename(weight_bin = length_bin)
  at_sea <- atsea.ages |>
    dplyr::rename_all(tolower) |>
    dplyr::mutate(
      survey_abbrev = "At-Sea",
      usability_code = 0,
      species_common_name = "pacific hake",
      specimen_id = dplyr::row_number()
    ) |>
    tibble::as_tibble()
  lengths_raw_at_sea <- gfplot::tidy_lengths_raw(
    at_sea,
    survey = c("At-Sea"),
    bin_size = 2,
    year_range = years,
    remove_unsexed = FALSE
  )
  weights_raw_at_sea <- gfplot::tidy_lengths_raw(
    at_sea |> dplyr::select(-length) |> dplyr::rename(length = weight),
    survey = c("At-Sea"),
    bin_size = 0.1,
    year_range = years,
    remove_unsexed = FALSE
  ) |>
    dplyr::rename(weight_bin = length_bin)

  l1 <- plot_weights_lengths(
    lengths_raw_at_sea,
    type = "length",
    include_sex = FALSE,
    bin_width = 2,
    x_breaks = seq(xlim_length[1], xlim_length[2], 10),
    label_font_size = 4,
    unit_str = "cm"
  ) +
    ggplot2::geom_vline(
      xintercept = seq(xlim_length[1], xlim_length[2], 10),
      linetype = "dashed",
      linewidth = 0.1
    ) +
    ggplot2::coord_cartesian(xlim = c(xlim_length[1], xlim_length[2]))

  l2 <- plot_weights_lengths(
    lengths_raw_ss,
    type = "length",
    include_sex = FALSE,
    bin_width = 2,
    x_breaks = seq(xlim_length[1], xlim_length[2], 10),
    label_font_size = 4,
    unit_str = "cm"
  ) +
    ggplot2::geom_vline(
      xintercept = seq(xlim_length[1], xlim_length[2], 10),
      linetype = "dashed",
      linewidth = 0.1
    ) +
    ggplot2::coord_cartesian(xlim = c(xlim_length[1], xlim_length[2]))

  w1 <- plot_weights_lengths(
    weights_raw_at_sea,
    type = "weight",
    include_sex = FALSE,
    bin_width = 0.075,
    x_breaks = seq(0, 2.0, 0.5),
    label_font_size = 4,
    unit_str = "kg"
  ) +
    geom_vline(
      xintercept = seq(0, 2, 0.5),
      linetype = "dashed",
      linewidth = 0.1
    )
  w2 <- plot_weights_lengths(
    weights_raw_ss,
    type = "weight",
    include_sex = FALSE,
    bin_width = 0.075,
    x_breaks = seq(0, 2.0, 0.5),
    label_font_size = 4,
    unit_str = "kg"
  ) +
    ggplot2::geom_vline(
      xintercept = seq(0, 2, 0.5),
      linetype = "dashed",
      linewidth = 0.1
    )

  ignore <- mapply(
    ggplot2::ggsave,
    filename = file.path(
      hakedata_wd(),
      "Figures",
      c(
        "raw_bar_length_AtSea.png",
        "raw_bar_weight_AtSea.png",
        "raw_bar_length_shore.png",
        "raw_bar_weight_shore.png"
      )
    ),
    plot = list(l1, w1, l2, w2)
  )
}
