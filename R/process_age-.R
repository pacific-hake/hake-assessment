#' Process age data from the Pacific Hake U.S. at-sea fishery
#'
#' @param atsea_ages An R object with NORPAC ages. The default value is `NULL`,
#'   where the object will be read from a saved object within a directory called
#'   extractedData.
#' @param processed_ncatch An R object of NORPAC catches that have been prcessed using the
#'   process_catch_norpac() function.
#' @param years A vector of integers specifying the years of data that you wish
#'   to process. Typically all years prior to 2008 are left static despite
#'   updates to the data.
#' @param ages A vector of ages to be included in the composition data.
#' The default is to include ages from one to fifteen.
#' @param files File paths to the exported csv files. Must have lower case
#'   `"cp"` or `"ms"` in the file name so the correct vessel type is chosen.
#' @param write A logical specifying if the data should be written to the disk.
#'   The default is `TRUE`.
#' @return A list object with summary information regrading the composition
#' data. Multiple files are saved to the disk as well. These saved files
#' include summary information in ...report.txt files and comps.csv files.
#' @export
#' @author Kelli F. Johnson
#'
process_age_sea <- function(
  processed_ncatch,
  atsea_ages = get_local(file = "nages.Rdat"),
  years = 1991:hake::get_data_yr(),
  ages = 1:15,
  files = fs::path(
    hakedata_wd(),
    glue::glue("us-{c('cp', 'ms')}-age-proportions.csv")
  ),
  write = TRUE
) {
  # Output raw ages
  raw_ages <- dplyr::filter(
    atsea_ages,
    Year %in% years,
    !is.na(AGE)
  ) |>
    dplyr::left_join(
      y = processed_ncatch |>
        dplyr::select(HAULJOIN, HAUL, vesseltype),
      by = c(HAUL_JOIN = "HAULJOIN", HAUL_OFFLOAD = "HAUL")
    ) |>
    dplyr::mutate(
      AGE = ifelse(AGE > 15, 15, AGE),
      AGE = ifelse(AGE == 0, 1, AGE)
    ) |>
    dplyr::rename(year = Year) |>
    dplyr::group_by(year, AGE, vesseltype) |>
    dplyr::count() |>
    tidyr::pivot_wider(
      names_from = AGE,
      values_from = n,
      names_sort = TRUE
    ) |>
    dplyr::mutate(dplyr::across(
      dplyr::everything(),
      .fns = \(x) tidyr::replace_na(x, 0)
    )) |>
    tidyr::nest(gg = -"vesseltype") |>
    dplyr::mutate(
      lower_name = tolower(vesseltype),
      name = fs::path(
        dirname(files)[1],
        glue::glue("us-{lower_name}-age-raw.csv")
      ),
      purrr::walk2(
        .x = gg,
        .y = name,
        .f = \(x, y) utils::write.csv(x, y, row.names = FALSE, quote = FALSE)
      )
    )

  samples <- atsea_ages |>
    dplyr::filter(Year %in% hake::get_data_yr()) |>
    dplyr::group_by(Year, Month) |>
    dplyr::summarise(
      num_age = sum(!is.na(AGE)),
      num_length = sum(!is.na(LENGTH)),
      num_weight = sum(!is.na(WEIGHT))
    ) |>
    dplyr::rename(month = Month) |>
    utils::write.csv(
      file = fs::path(hakedata_wd(), "us-atsea-sample-summary.csv"),
      row.names = FALSE,
      quote = FALSE
    )

  processed <- purrr::map(
    .x = ifelse(test = grepl("ms", files), yes = 2, no = 1),
    .f = ~ process_atsea_year(
      atsea_ages = atsea_ages |> dplyr::filter(Year %in% years, !is.na(AGE)),
      processed_ncatch = processed_ncatch,
      ages = 1:15,
      vessel_type = .x,
      max_expansion = 0.95
    ) |>
      tidyr::pivot_wider(
        id_cols = year,
        names_from = age,
        values_from = comp,
        unused_fn = max
      ) |>
      dplyr::relocate(`num_fish`, `num_samples`, .after = year) |>
      dplyr::arrange(year)
  )
  purrr::walk2(
    .x = processed,
    .y = files,
    .f = ~ utils::write.csv(
      x = .x,
      file = .y,
      quote = FALSE,
      row.names = FALSE
    )
  )
  return(processed)
}

#' Workup shoreside composition data
#'
#' Provide composition data from the U.S. Shoreside
#' hake fishery. Written by Allan Hicks in 2016 and
#' revised in 2017 by Ian G. Taylor.
#'
#' @param page PacFIN biological data from the comprehensive database.
#' @param pcatch PacFIN catch data from the FT table.
#' @param ages Vector of ages to keep.
#' @param years A vector of integers specifying the years of data that you wish
#'   to process.
#'
#' @export
#' @author Kelli F. Johnson
#' @return dataframe of age proportions by year
#'
process_age_shore <- function(
  page = get_local("page.Rdat"),
  pcatch = get_local("pcatch.Rdat"),
  years = 1991:hake::get_data_yr(),
  ages = 1:15
) {
  catch_state <- pcatch |>
    dplyr::summarise(
      .by = c(AGENCY_CODE, year),
      catch = sum(RMT)
    )
  catch <- pacfintools::formatCatch(
    catch = catch_state,
    strat = "AGENCY_CODE",
    valuename = "catch"
  )

  data <- pacfintools::cleanPacFIN(
    Pdata = page,
    # the older code kept S (special) samples as well (n = 285)
    keep_sample_type = c("M", "C"),
    keep_sample_method = "R",
    keep_age_method = c("B", "BB", "S", "M", "U", ""),
    # The older code also kept HKL (n = 133) and NET (n = 1)
    keep_gears = c("TWL", "MID"),
    clean = TRUE,
    verbose = FALSE
  ) |>
    dplyr::mutate(
      stratification = AGENCY_CODE,
      fleet = "shoreside"
    ) |>
    dplyr::filter(year %in% years)
  # The cleaning is primarily removing records from area 4a (Sound and Straights)
  # This ends up removing all data prior to 1990 since all records are from
  # Washington state and are from PSMFC_CATCH_AREA_CODE 4A.

  samples <- data |>
    dplyr::filter(year %in% hake::get_data_yr()) |>
    dplyr::group_by(year, SAMPLE_MONTH) |>
    dplyr::summarise(
      num_age = sum(!is.na(Age)),
      num_length = sum(!is.na(lengthcm)),
      num_weight = sum(!is.na(weightkg))
    ) |>
    dplyr::rename(Year = year, month = SAMPLE_MONTH) |>
    utils::write.csv(
      file = fs::path(hakedata_wd(), "us-ss-sample-summary.csv"),
      row.names = FALSE,
      quote = FALSE
    )

  raw_ages <- data |>
    dplyr::filter(!is.na(Age)) |>
    dplyr::group_by(year, Age) |>
    dplyr::mutate(
      Age = sprintf("%02d", ifelse(Age > 15, 15, Age))
    ) |>
    dplyr::arrange(Age) |>
    dplyr::count() |>
    tidyr::pivot_wider(
      names_from = Age,
      values_from = n,
      names_sort = TRUE
    ) |>
    dplyr::rename_with(
      .cols = dplyr::starts_with("0"),
      .fn = \(x) gsub("^0", "", x)
    ) |>
    dplyr::mutate(dplyr::across(
      dplyr::everything(),
      .fns = \(x) tidyr::replace_na(x, 0)
    )) |>
    utils::write.csv(
      file = fs::path(hakedata_wd(), "us-sb-age-raw.csv"),
      row.names = FALSE,
      quote = FALSE
    )

  n_fish_trip <- data |>
    dplyr::filter(!is.na(Age)) |>
    dplyr::summarise(
      .by = year,
      num_fish = dplyr::n(),
      num_trip = length(unique(SAMPLE_NUMBER))
    )

  # Relationship assumes FISH_WEIGHT is in grams and FISH_LENGTH is cm
  weight_length <- nwfscSurvey::estimate_weight_length(
    data = data |>
      dplyr::rename(sex = SEX_CODE) |>
      dplyr::filter(weightkg > 0, lengthcm > 0),
    col_length = "lengthcm",
    col_weight = "weightkg"
  )

  expanded_comps <- pacfintools::get_pacfin_expansions(
    Pdata = data |> dplyr::filter(!is.na(Age)),
    Catch = catch,
    weight_length_estimates = weight_length,
    Units = "MT",
    maxExp = 0.90,
    Exp_WA = TRUE,
    verbose = FALSE
  )
  age_comps_long <- pacfintools::getComps(
    Pdata = expanded_comps |> dplyr::mutate(SEX_CODE = "U"),
    Comps = "AGE",
    weightid = "Final_Sample_Size_A",
    verbose = FALSE
  )
  formatted_comps <- pacfintools::writeComps(
    inComps = age_comps_long,
    comp_bins = ages,
    column_with_input_n = "n_tows",
    digits = 4,
    verbose = FALSE
  ) |>
    dplyr::select(-month, -fleet, -sex, -partition, -ageerr, -Lbin_lo, -Lbin_hi)

  normalize_comps <- formatted_comps |>
    tidyr::pivot_longer(
      cols = 3:ncol(formatted_comps),
      names_to = "age",
      values_to = "comp"
    ) |>
    dplyr::group_by(year) |>
    dplyr::mutate(
      total = sum(comp)
    ) |>
    dplyr::mutate(
      prop = round(comp / total, 4)
    ) |>
    tidyr::pivot_wider(
      id_cols = c(year, input_n),
      names_from = age,
      values_from = prop
    )

  afs <- cbind(n_fish_trip[["num_fish"]], normalize_comps) |>
    dplyr::rename(
      num_fish = `...1`,
      num_samples = input_n
    ) |>
    dplyr::relocate(
      num_fish,
      .after = year,
    )
  colnames(afs)[4:ncol(afs)] <- ages

  # Deal with not wanting scientific notation in output
  oldoptions <- options()
  options(scipen = 999)
  on.exit(options(sciepen = oldoptions[["scipen"]]), add = TRUE)
  utils::write.csv(
    afs,
    file = fs::path(hakedata_wd(), "us-sb-age-proportions.csv"),
    row.names = FALSE,
    quote = FALSE
  )
  return(afs)
}
#' Expand and summarize the size- or age-compositions for the hake at-sea fishery.
#'
#' @param atsea_ages An R object with NORPAC ages. The default value is `NULL`,
#'   where the object will be read from a saved object within a directory called
#'   extractedData.
#' @param processed_ncatch An R object of NORPAC catches that have been prcessed using the
#'   process_catch_norpac() function.
#' @param ages A vector of ages to be included in the composition data.
#' The default is to include ages from one to fifteen.
#' @param vessel_type A numerical vector of vessel type to retain and expand in the data.
#'   This matches to the VESSEL_TYPE column in the processed_ncatch dataframe.
#'   The vessel_type of 1 are catcher-processor vessels and 2 are motherships.
#' @param max_expansion The maximum expansion factor (either a number or a quantile)
#'   for building expansions. Typically, the default is 0.95.
#' @return A dataframe of expanded age compositions
#' @export
#' @author Kelli F. Johnson, Chantel Wetzel, Allan Hicks
#'
#' @import stats
process_atsea_year <- function(
  atsea_ages,
  processed_ncatch,
  ages = 1:15,
  vessel_type = c(1, 2),
  max_expansion = 0.95
) {
  stopifnot(length(unique(processed_ncatch[["SPECIES"]])) == 1)

  capValues <- function(DataCol, maxVal = 0.95) {
    if (maxVal > 1) {
      max.val <- maxVal
    } else {
      max.val <- stats::quantile(DataCol, maxVal, na.rm = T)
    }
    DataCol[DataCol > max.val] <- max.val
    return(DataCol)
  }

  minAge <- min(ages)
  maxAge <- max(ages)

  # Create some variables
  # Create trip, haul identifiers; use HAUL_JOIN b/c CRUISE is not unique to a
  # single trip but rather an observer deployment
  # Calculate the total haul weight for hake only use the catch file extracted
  # from NORPAC (ncatch) link ncatch hauls to dat hauls EXTRAPOLATED_WEIGHT is
  # the weight of hake in the haul
  # subset by vessel_type if desired
  colname_haul <- grep(
    "HAUL[_]{0,1}JOIN",
    colnames(processed_ncatch),
    value = TRUE
  )
  # joining the catch data filter down the data to only years where catch
  # estimates are available (starts in 1991)
  data_joined <- atsea_ages |>
    dplyr::mutate(
      SEX = "U",
      AGE = ifelse(AGE < 0, NA_integer_, AGE)
    ) |>
    dplyr::filter(!is.na(AGE)) |>
    dplyr::left_join(
      y = dplyr::select(
        .data = processed_ncatch,
        dplyr::matches("EXTRAPOLATED|VESSEL_TYPE|HAUL[_]{0,1}JOIN|HAUL$")
      ),
      by = c(HAUL_JOIN = colname_haul, HAUL_OFFLOAD = "HAUL")
    ) |>
    dplyr::filter(VESSEL_TYPE %in% vessel_type)

  if (NROW(data_joined) == 0) {
    cli::cli_abort(
      "There were no matching records between the atsea_ages and processed_ncatch."
    )
  }

  # calculate sample weight by summing weights first, fill in missing weights
  # with median of weight-at-length or -age do this by month first, if still
  # missing weights, do it by year.
  # Calculate lm before filling with means
  max_age <- max(data_joined[["AGE"]], na.rm = TRUE)
  lm_results <- lm(WEIGHT ~ Year + AGE, data = data_joined)
  newdata <- tidyr::expand(data_joined, Year, AGE)
  lm_predict <- cbind(
    newdata,
    WEIGHT = predict(
      lm_results,
      newdata = newdata
    )
  )
  # Fill with age-specific weight-at-age means for Month, then Year
  data_weights <- data_joined |>
    dplyr::group_by(AGE, Year, Month) |>
    dplyr::mutate(
      WEIGHT = tidyr::replace_na(WEIGHT, mean(WEIGHT, na.rm = TRUE)),
    ) |>
    dplyr::group_by(AGE, Year) |>
    dplyr::mutate(
      WEIGHT = tidyr::replace_na(WEIGHT, mean(WEIGHT, na.rm = TRUE))
    ) |>
    dplyr::ungroup()

  # Fill in remaining missing weights with results from linear model
  # as of 11/2026 the above code fills all NA weight values - so this
  # piece of code does not change anything
  data_weights[["WEIGHT"]][is.na(data_weights[["WEIGHT"]])] <-
    dplyr::left_join(
      data_weights[is.na(data_weights[["WEIGHT"]]), ],
      lm_predict,
      by = c("Year", "AGE")
    )[["WEIGHT.y"]]

  # Expansion factor
  # Sum up weight per group - the WEIGHT column is in kg
  # The EXTRAPOLATED_WEIGHT in the catch data is in kg
  # Fill in missing values with median
  data_with_expansions <- data_weights |>
    # fill in missing extrapolated weights:
    dplyr::group_by(Year, Month, VESSEL_TYPE) |>
    dplyr::mutate(
      median_extrapolated_weight = median(EXTRAPOLATED_WEIGHT, na.rm = TRUE),
      haul_weight_filled = dplyr::if_else(
        is.na(EXTRAPOLATED_WEIGHT),
        median_extrapolated_weight,
        EXTRAPOLATED_WEIGHT
      )
    ) |>
    dplyr::ungroup() |>
    dplyr::group_by(Year, VESSEL_TYPE) |>
    dplyr::mutate(
      median_extrapolated_weight = median(EXTRAPOLATED_WEIGHT, na.rm = TRUE),
      haul_weight_filled = dplyr::if_else(
        is.na(haul_weight_filled),
        median_extrapolated_weight,
        haul_weight_filled
      )
    ) |>
    dplyr::ungroup() |>
    dplyr::group_by(Year, HAUL_JOIN, HAUL_OFFLOAD) |>
    dplyr::mutate(
      sample_weight = sum(WEIGHT),
      expFactor_1 = haul_weight_filled / sample_weight
    ) |>
    dplyr::ungroup() |>
    #dplyr::group_by(Year, VESSEL_TYPE) |>
    #dplyr::mutate(
    #  catch_weight_year = sum(haul_weight_filled),
    #  sample_weight_year = sum(WEIGHT),
    #  expFactor_2 = catch_weight_year / sample_weight_year
    #) |>
    #dplyr::ungroup() |>
    dplyr::mutate(
      age = ifelse(AGE < minAge, minAge, AGE),
      age = ifelse(AGE > maxAge, maxAge, AGE)
    )

  # Not applying the second stage expansion since the output data are by
  # vessel type and the combining of all the age proportion (U.S and Canada)
  # is done when the data are brought all together
  data_with_expansions[["expFactor"]] <- capValues(
    DataCol = data_with_expansions[["expFactor_1"]],
    maxVal = max_expansion
  )

  # Output comp data
  out <- dplyr::full_join(
    data_with_expansions |>
      dplyr::mutate(id = paste(CRUISE, PERMIT, HAUL_OFFLOAD)) |>
      dplyr::summarise(
        .by = Year,
        `num_fish` = dplyr::n(),
        `num_samples` = length(unique(id))
      ) |>
      dplyr::ungroup(),
    data_with_expansions |>
      dplyr::group_by(Year, age = factor(age, levels = minAge:maxAge)) |>
      dplyr::summarise(comp = sum(expFactor)) |>
      tidyr::complete(age, fill = list(comp = 0)) |>
      dplyr::relocate(starts_with("n"), .after = Year) |>
      dplyr::group_by(Year) |>
      dplyr::mutate(comp = comp / sum(comp, na.rm = TRUE)) |>
      dplyr::ungroup(),
    by = "Year"
  ) |>
    dplyr::rename(year = "Year")

  return(out)
}

#' Create a data frame of all length, weight, and age data for plotting
#'
#' @param atsea.ages An R object with NORPAC ages. The default value is `NULL`,
#'   where the object will be read from a saved object within a directory called
#'   extractedData.
#' @param page An R object PacFIN BDS data.
#' @param years A vector of integers specifying the years of data that you wish
#'   to process. Typically all years prior to 2008 are left static despite
#'   updates to the data.
#' @return NULL
#' @export
#' @author Chantel Wetzel
#'
tidy_bds_data <- function(
  atsea.ages = get_local(
    "nages.Rdat",
    dir = here::here("data-tables", "extractedData")
  ),
  page = get_local(
    "page.Rdat",
    dir = here::here("data-tables", "extractedData")
  ),
  years = as.numeric(format(Sys.time(), "%Y")) - 0:10
) {
  clean_page <- pacfintools::cleanPacFIN(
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
  shoreside <- clean_page |>
    dplyr::rename_all(tolower) |>
    dplyr::filter(year %in% years) |>
    dplyr::mutate(
      year = year,
      weight = weightkg,
      length = lengthcm,
      survey_abbrev = "Shoreside",
      usability_code = 0,
      species_common_name = "pacific hake"
    ) |>
    tibble::as_tibble()

  at_sea <- atsea.ages |>
    dplyr::rename_all(tolower) |>
    dplyr::filter(year %in% years) |>
    dplyr::mutate(
      survey_abbrev = "At-Sea",
      usability_code = 0,
      species_common_name = "pacific hake"
    ) |>
    tibble::as_tibble()
  data <- dplyr::bind_rows(at_sea, shoreside) |>
    dplyr::mutate(specimen_id = dplyr::row_number())

  lengths_raw <- gfplot::tidy_comps(
    dat = data,
    survey = c(
      "At-Sea",
      "Shoreside"
    ),
    year_range = years,
    spp_cat_code = 1,
    area_grep_pattern = "*",
    ageing_method_codes = NULL,
    usability_codes = c(0, 1, 2, 6),
    bin_size = 2,
    age_length = c("length"),
    sample_type = c("survey"),
    frequency_type = c("raw"),
    dat_survey_sets = NULL,
    dat_catch = NULL,
    remove_unsexed = FALSE
  )
  weights_raw <- gfplot::tidy_comps(
    dat = data |> dplyr::select(-length) |> dplyr::rename(length = weight),
    survey = c(
      "At-Sea",
      "Shoreside"
    ),
    year_range = years,
    spp_cat_code = 1,
    area_grep_pattern = "*",
    ageing_method_codes = NULL,
    usability_codes = c(0, 1, 2, 6),
    bin_size = 0.1,
    age_length = c("length"),
    sample_type = c("survey"),
    frequency_type = c("raw"),
    dat_survey_sets = NULL,
    dat_catch = NULL,
    remove_unsexed = FALSE
  ) |>
    dplyr::rename(weight_bin = length_bin)

  utils::write.csv(
    x = weights_raw,
    file = here::here("data-tables", "us-raw-weights-tidy-comps.csv"),
    row.names = FALSE
  )
  utils::write.csv(
    x = lengths_raw,
    file = here::here("data-tables", "us-raw-lengths-tidy-comps.csv"),
    row.names = FALSE
  )
}
