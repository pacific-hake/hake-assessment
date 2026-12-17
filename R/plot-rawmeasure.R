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
  g3 <- gg +
    geom_line(
      stat = "density",
      aes(
        x = .data[["AGE"]],
        y = after_stat(scaled),
        col = factor(.data[["Year"]])
      )
    ) +
    xlim(c(0, 20)) +
    xlab("Age (years)")

  page_cleaned <- pacfintools::cleanPacFIN(
    Pdata = page,
    # the older code kept S (special) samples as well (n = 285)
    keep_sample_type = c("M", "C"),
    keep_sample_method = "R",
    keep_age_method = c("B", "BB", "S", "M", "U", ""),
    # The older code also kept HKL (n = 133) and NET (n = 1)
    keep_gears = c("TWL", "MID"),
    clean = TRUE,
    verbose = FALSE
  )

  gg <- ggplot(
    page_cleaned[page_cleaned$year %in% years, ],
    aes(group = factor(.data[["year"]]), na.rm = TRUE)
  ) +
    ylab("Shoreside") +
    labs(col = "Year") +
    plot_theme() +
    theme(legend.position = c(0.90, 0.55)) +
    scale_color_manual(values = plot_colour(n = length(years)))
  g4 <- gg +
    geom_line(
      stat = "density",
      aes(
        x = .data[["lengthcm"]],
        y = after_stat(scaled),
        col = factor(.data[["year"]])
      )
    ) +
    xlim(xlim_length) +
    xlab("Length (cm)")
  g5 <- gg +
    geom_line(
      stat = "density",
      aes(
        x = .data[["weightkg"]],
        y = after_stat(scaled),
        col = factor(.data[["year"]])
      )
    ) +
    xlim(xlim_weight) +
    xlab("Weight (kg)")
  g6 <- gg +
    geom_line(
      stat = "density",
      aes(
        x = .data[["Age"]],
        y = after_stat(scaled),
        col = factor(.data[["year"]])
      )
    ) +
    xlim(c(0, 20)) +
    xlab("Age (years)")

  ignore <- mapply(
    ggplot2::ggsave,
    filename = file.path(
      hakedata_wd(),
      "Figures",
      c(
        "raw_length_AtSea.png",
        "raw_weight_AtSea.png",
        "raw_age_AtSea.png",
        "raw_length_shore.png",
        "raw_weight_shore.png",
        "raw_age_shore.png"
      )
    ),
    bg = "white",
    plot = list(g1, g2, g3, g4, g5, g6),
    MoreArgs = list(width = 7, height = 2.5)
  )
}
