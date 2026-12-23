#' Summary Statistics of Qualitative and Quantitative trait data
#'
#' @param data The data as a data frame object. The data frame should possess
#'   columns specifying the trait and group.
#' @param group Name of column specifying the group as a character string.
#' @param trait Name of column specifying the trait as a character string. The
#'   trait column should be of type \code{"numeric"} for quantitative traits and
#'   of type \code{"factor"} for qualitative traits.
#' @param out.format The output format.
#' @param min.n.skew Minimum number of valid observations to computed skewness
#'   as a positive integer value. D'Agostino's skewness test needs at least 8
#'   observations (which is the default), so with a lower value the p-value can
#'   be \code{NA}.
#' @param min.unique.skew Minimum number of unique valid observations to
#'   computed skewness as a positive integer value of at least 2. Default is 8.
#'   Skewness is undefined when all values are identical (constant traits), so
#'   setting this to 1 gives \code{NaN} for the statistic and \code{NA} for the
#'   p-value, with a test error in \code{skew.messages}.
#' @param min.n.kurt Minimum number of valid observations to computed kurtosis
#'   as a positive integer value. Default is 8.
#' @param min.unique.kurt Minimum number of unique valid observations to
#'   computed kurtosis as a positive integer value of at least 2. Default is 5.
#'   Kurtosis is undefined when all values are identical (constant traits), so
#'   setting this to 1 gives \code{NaN} for the statistic and \code{NA} for the
#'   p-value, with a test error in \code{kurt.messages}.
#' @param min.n.shapiro Minimum number of valid observations required for the
#'   Shapiro-Wilk test as a positive integer. Default is 8. The test itself
#'   accepts only 3 to 5000 observations.
#' @param min.unique.shapiro Minimum number of unique valid observations
#'   required for the Shapiro-Wilk test as a positive integer. Default is 5.
#' @param min.n.ad Minimum number of valid observations required for the
#'   Anderson-Darling test as a positive integer. Default is 8. The test itself
#'   needs at least 8 observations.
#' @param min.unique.ad Minimum number of unique valid observations required for
#'   the Anderson-Darling test as a positive integer. Default is 5.
#'
#' @returns A \code{tibble} data.frame with the summary statistics.
#'
#' @importFrom dplyr across all_of everything group_by mutate
#' @importFrom dplyr summarise n_distinct
#' @importFrom tidyr pivot_longer
#' @importFrom moments agostino.test anscombe.test
#' @importFrom stats shapiro.test
#' @importFrom nortest ad.test
#' @importFrom tibble tibble
#' @export
#'
#' @examples
#' library(agridat)
#' library(dplyr)
#'
#' soydata <- australia.soybean
#'
#' soydata$year <- as.factor(soydata$year)
#'
#' quant_traits <- c("yield", "height", "lodging",
#'                   "size", "protein", "oil")
#' set.seed(123)
#' soydata <-
#'   soydata %>%
#'   mutate(
#'     across(
#'       .cols = all_of(quant_traits),
#'       .fns = ~factor(cut(.x, breaks = quantile(.x, na.rm = TRUE),
#'                          include.lowest = TRUE),
#'                      labels = sample(1:9, size = 4)),
#'       .names = "{.col}_score"
#'     )
#'   )
#'
#' qual_traits <- c("yield_score", "height_score", "lodging_score",
#'                  "size_score", "protein_score", "oil_score")
#'
#' summary_quant(data = soydata, trait = quant_traits)
#' summary_qual(data = soydata, trait = qual_traits)
#'
#' summary_quant(data = soydata, group = "loc", trait = quant_traits)
#' summary_qual(data = soydata, group = "loc", trait = qual_traits)
#'
#' summary_quant(data = soydata, group = c("loc", "year"), trait = quant_traits)
#' summary_qual(data = soydata, group = c("loc", "year"), trait = qual_traits)
#'
summary_quant <- function(data, group = NULL, trait,
                          out.format = c("long", "wide"),
                          min.n.skew = 8,
                          min.unique.skew = 8,
                          min.n.kurt = 8,
                          min.unique.kurt = 5,
                          min.n.shapiro = 8,
                          min.unique.shapiro = 5,
                          min.n.ad = 8,
                          min.unique.ad = 5) {

  # Check if data.frame
  if (!is.data.frame(data)) {
    stop('"data" should be a data frame object.')
  }

  if (any(c("tbl_dataf", "tbl") %in% class(data))) {
    warning('"data" is of type tibble.\nCoercing to data frame.')
    data <- as.data.frame(data)
  }

  # check if trait columns present in data
  if (FALSE %in% (trait %in% colnames(data))) {
    stop(paste('The following column(s) specified as trait columns",
               " are not present in "data":\n',
               paste(trait[!(trait %in% colnames(data))], collapse = ", "),
               sep = ""))
  }

  # check if trait columns are of type numeric/integer
  inttrtcols <-
    unlist(lapply(data[, trait, drop = FALSE],
                  function(x) FALSE %in% (is.vector(x, mode = "integer") |
                                            is.vector(x, mode = "numeric"))))
  if (TRUE %in% inttrtcols) {
    stop(paste('The following trait column(s) in "data" are"',
               '" not of type numeric:\n',
               paste(names(inttrtcols[inttrtcols]), collapse = ", ")))
  }

  if (!is.null(group)) {
    # check if group columns present in data
    if (FALSE %in% (group %in% colnames(data))) {
      stop(paste('The following column(s) specified as group columns are"',
                 '" not present in "data":\n',
                 paste(group[!(group %in% colnames(data))], collapse = ", "),
                 sep = ""))
    }

    # check for reserved names in group columns
    reserved <- c("Trait", ".quant_value",
                  "count", "invalid.count", "mean", "min", "max", "sd", "se",
                  "summary.messages",
                  "skew", "skew.pvalue", "skew.messages",
                  "kurt", "kurt.pvalue", "kurt.messages",
                  "skew_stat", "skew_pvalue", "skew_message",
                  "kurt_stat", "kurt_pvalue", "kurt_message",
                  "shapiro.W", "shapiro.pvalue", "shapiro.messages",
                  "shapiro_stat", "shapiro_pvalue", "shapiro_message",
                  "ad.A", "ad.pvalue", "ad.messages",
                  "ad_stat", "ad_pvalue", "ad_message")

    clash <- intersect(group, reserved)

    if (length(clash) > 0) {
      stop('The following group column name(s) are reserved; ',
           'please rename them:\n',
           paste(clash, collapse = ", "))
    }

    # check if group columns are of type factor
    fctgpcols <- unlist(lapply(data[, group, drop = FALSE],
                               function(x) FALSE %in% is.factor(x)))
    if (TRUE %in% fctgpcols) {
      stop(paste('The following group column(s) in "data" are"',
                 '"not of type factor:\n',
                 paste(names(fctgpcols[fctgpcols]), collapse = ", ")))
    }
  }

  # Check thresholds
  thresholds <- list(min.n.skew = min.n.skew,
                     min.unique.skew = min.unique.skew,
                     min.n.kurt = min.n.kurt,
                     min.unique.kurt = min.unique.kurt,
                     min.n.shapiro = min.n.shapiro,
                     min.unique.shapiro = min.unique.shapiro,
                     min.n.ad = min.n.ad,
                     min.unique.ad = min.unique.ad)

  is_count <- function(x) {
    is.numeric(x) && length(x) == 1L && is.finite(x) &&
      x >= 1 && x == floor(x)
  }

  bad <- !vapply(thresholds, is_count, logical(1))

  if (any(bad)) {
    stop("The following threshold(s) should be a single positive integer: ",
         paste(names(thresholds)[bad], collapse = ", "))
  }

  thresholds <- unlist(thresholds)

  if (any(!is.finite(thresholds)) ||
      any(thresholds < 1) ||
      any(thresholds != floor(thresholds))) {
    stop('All test thresholds must be positive integers.')
  }

  # Check output format argument
  out.format = match.arg(out.format)

  # Convert to long form
  long_data <-
    tidyr::pivot_longer(data = data[, c(group, trait), drop = FALSE],
                        cols = dplyr::all_of(trait),
                        names_to = "Trait",
                        values_to = ".quant_value")

  group_vars <- c(group, "Trait")

  grouped_data <-
    dplyr::group_by(long_data,
                    dplyr::across(dplyr::all_of(group_vars)))

  out_long <-
    summarise(.data = grouped_data,
              count = sum(is.valid(.quant_value)),
              invalid.count = sum(!is.valid(.quant_value)),
              mean = {
                x <- .quant_value[is.valid(.quant_value)]
                if (length(x) == 0L) {
                  NA_real_
                } else {
                  mean(x)
                }
              },
              min = {
                x <- .quant_value[is.valid(.quant_value)]
                if (length(x) == 0L) {
                  NA_real_
                } else {
                  min(x)
                }
              },
              max = {
                x <- .quant_value[is.valid(.quant_value)]
                if (length(x) == 0L) {
                  NA_real_
                } else {
                  max(x)
                }
              },
              sd = {
                x <- .quant_value[is.valid(.quant_value)]
                if (length(x) < 2L) {
                  NA_real_
                } else {
                  sd(x)
                }
              },
              se = {
                x <- .quant_value[is.valid(.quant_value)]
                if (length(x) < 2L) {
                  NA_real_
                } else {
                  sd(x, na.rm = TRUE) / sqrt(length(x))
                }
              },
              summary.messages = {
                n <- sum(is.valid(.quant_value))
                if (n == 0L) {
                  "Mean, min, max, SD and SE are NA: no valid observations."
                } else if (n == 1L) {
                  "SD and SE are NA: fewer than two valid observations."
                } else {
                  "OK"
                }
              },
              skew = safe_test(x = .quant_value[is.valid(.quant_value)],
                               stat_name = "skewness",
                               min_n = min.n.skew,
                               min_unique = min.unique.skew,
                               alternative = "two.sided"),
              kurt = safe_test(x = .quant_value[is.valid(.quant_value)],
                               stat_name = "kurtosis",
                               min_n = min.n.kurt,
                               min_unique = min.unique.kurt,
                               alternative = "two.sided"),
              shapiro = safe_test(x = .quant_value[is.valid(.quant_value)],
                                  stat_name = "shapiro",
                                  min_n = min.n.shapiro,
                                  min_unique = min.unique.shapiro),
              ad = safe_test(x = .quant_value[is.valid(.quant_value)],
                             stat_name = "ad",
                             min_n = min.n.ad,
                             min_unique = min.unique.ad),

              .groups = "drop"
    )

  out_long <- tidyr::unnest_wider(out_long,
                                  c(skew, kurt, shapiro, ad),
                                  names_sep = "_")

  out_long <- dplyr::rename(out_long,
                            skew = skew_stat,
                            skew.pvalue = skew_pvalue,
                            skew.messages = skew_message,
                            kurt = kurt_stat,
                            kurt.pvalue = kurt_pvalue,
                            kurt.messages = kurt_message,
                            shapiro.W = shapiro_stat,
                            shapiro.pvalue = shapiro_pvalue,
                            shapiro.messages = shapiro_message,
                            ad.A = ad_stat,
                            ad.pvalue = ad_pvalue,
                            ad.messages = ad_message)

  if (out.format == "long") {
    return(out_long)
  }

  value_cols <- setdiff(names(out_long), c(group, "Trait"))

  out_wide <- tidyr::pivot_wider(out_long,
                                 id_cols = dplyr::all_of(group),
                                 names_from = Trait,
                                 values_from = dplyr::all_of(value_cols),
                                 names_glue = "{Trait}_#_{.value}")

  out_wide

}


is.valid <- function(x, check.na = TRUE,
                     check.nan = TRUE, check.finite = TRUE) {
  valid <- rep(TRUE, length(x))

  if (check.finite)
    valid <- valid & is.finite(x)

  if (check.na)
    valid <- valid & !is.na(x)

  if (check.nan)
    valid <- valid & !is.nan(x)

  valid
}


safe_test <- function(x, stat_name = c("skewness", "kurtosis",
                                       "shapiro", "ad"),
                      min_n = 8, min_unique = 3,
                      alternative = c("two.sided", "less", "greater")) {

  stat_name <- match.arg(stat_name)
  alternative <- match.arg(alternative)

  x <- x[is.valid(x)]
  n <- sum(is.valid(x))
  n_unique <- dplyr::n_distinct(x)

  reasons <- character(0)

  if (length(x) == 0L) {
    reasons <-
      c(reasons,
        "Skewness, Kurtosis and Shapiro-Wilk W is NA: no valid observations.")
  }

  if (n < min_n) {
    reasons <- c(reasons, sprintf(
      "%d finite observations (minimum required is %d)",
      n, min_n
    ))
  }

  if (n_unique < min_unique) {
    reasons <- c(reasons, sprintf(
      "%d distinct finite values (minimum required is %d)",
      n_unique, min_unique
    ))
  }

  if (length(reasons) > 0) {
    return(tibble::tibble(stat = NA_real_,
                          pvalue = NA_real_,
                          message = paste(reasons, collapse = " ")))
  }

  # Compute stats
  stat <-
    switch(stat_name,
           skewness = moments::skewness(x),
           kurtosis = moments::kurtosis(x),
           shapiro = NA_real_,  # W comes from the test result
           ad = NA_real_)       # A comes from the test result

  # Perform tests
  warnings <- character()
  error_message <- NULL

  test_out <- tryCatch(
    withCallingHandlers(
      switch(stat_name,
             skewness = moments::agostino.test(x, alternative = alternative),
             kurtosis = moments::anscombe.test(x, alternative = alternative),
             shapiro = stats::shapiro.test(x),
             ad = nortest::ad.test(x)),
      warning = function(w) {
        warnings <<- c(warnings, conditionMessage(w))
        invokeRestart("muffleWarning")
      }
    ),
    error = function(e) {
      error_message <<- conditionMessage(e)
      NULL
    }
  )

  if (stat_name %in% c("shapiro", "ad")) {
    stat <- unname(test_out$statistic)
  }

  # If the test errors, both outputs are NA.
  if (!is.null(error_message)) {
    messages <- c(
      paste0("Test error: ", error_message),
      if (length(warnings)) {
        paste0("Warning: ", unique(warnings))
      }
    )

    return(tibble::tibble(stat = stat,
                          pvalue = NA_real_,
                          message = paste(messages, collapse = " ")))
  }

  # Fetch warnings
  messages <- character()

  if (length(warnings)) {
    messages <- c(
      messages,
      paste0("Warning: ", unique(warnings))
    )
  }

  if (stat_name == "shapiro") {
    stat <- unname(test_out$statistic)
  }

  # Fetch stats
  pvalue <- test_out$p.value

  if (length(pvalue) != 1L ||
      !is.numeric(pvalue) ||
      !is.finite(pvalue) ||
      pvalue < 0 ||
      pvalue > 1) {

    pvalue <- NA_real_

    messages <-
      c(messages,
        paste("P-value is NA: Failed to compute, non-scalar,",
              "non-finite, or outside [0, 1].", sep = ""))
  } else {
    pvalue <- unname(pvalue)
  }

  if (length(messages)) {
    messages <- paste(messages, collapse = " ")
  } else {
    messages <- NA_character_
  }

  tibble::tibble(stat = stat,
                 pvalue = pvalue,
                 message = paste(messages, collapse = " "))

}

#' @rdname summary_quant
#' @export
summary_qual <- function(data, group = NULL, trait,
                         out.format = c("long", "wide")) {

  # Check if data.frame
  if (!is.data.frame(data)) {
    stop('"data" should be a data frame object.')
  }

  if (any(c("tbl_dataf", "tbl") %in% class(data))) {
    warning('"data" is of type tibble.\nCoercing to data frame.')
    data <- as.data.frame(data)
  }

  # check if trait columns present in data
  if (FALSE %in% (trait %in% colnames(data))) {
    stop(paste('The following column(s) specified as trait columns are"',
               '" not present in "data":\n',
               paste(trait[!(trait %in% colnames(data))], collapse = ", "),
               sep = ""))
  }

  # check if trait columns are of type factor
  fcttrtcols <- unlist(lapply(data[, trait, drop = FALSE],
                              function(x) FALSE %in% is.factor(x)))
  if (TRUE %in% fcttrtcols) {
    stop(paste('The following trait column(s) in "data" are"',
               '" not of type factor:\n',
               paste(names(fcttrtcols[fcttrtcols]), collapse = ", ")))
  }

  if (!is.null(group)) {
    # check if group columns present in data
    if (FALSE %in% (group %in% colnames(data))) {
      stop(paste('The following column(s) specified as group columns are"',
                 '" not present in "data":\n',
                 paste(group[!(group %in% colnames(data))], collapse = ", "),
                 sep = ""))
    }

    # check for reserved names in group columns
    reserved <- c("Trait", ".quanl_value",
                  "count", "miss.count",
                  "freq")

    clash <- intersect(group, reserved)

    if (length(clash) > 0) {
      stop('The following group column name(s) are reserved; ',
           'please rename them:\n',
           paste(clash, collapse = ", "))
    }

    # check if group columns are of type factor
    fctgpcols <- unlist(lapply(data[, group, drop = FALSE],
                               function(x) FALSE %in% is.factor(x)))
    if (TRUE %in% fctgpcols) {
      stop(paste('The following group column(s) in "data" are"',
                 '" not of type factor:\n',
                 paste(names(fctgpcols[fctgpcols]), collapse = ", ")))
    }
  }

  # Check output format argument
  out.format = match.arg(out.format)

  if (!is.null(group)) {
    data = group_by(.data = data, !!!syms(group))
  }

  out_wide <-
    summarise(.data = data,
              across(
                .cols = all_of(trait),
                .fns = list(
                  count = ~sum(!is.na(.x)),
                  miss.count = ~sum(is.na(.x)),
                  freq = ~freq_string(.x)
                ),
                .names = "{col}_#_{fn}"
              )
    )

  cols_raw <- colnames(out_wide)
  if (!is.null(group)) {
    cols_raw <- setdiff(cols_raw, group)
  }

  if (out.format == "long") {
    out_long <-
      pivot_longer(data = out_wide,
                   cols = all_of(cols_raw),
                   names_to = c("Trait", ".value"),
                   names_sep = "_#_")

    return(out_long)
  } else {
    return(out_wide)
  }

}

freq_string <- function(x) {
  freq <- unlist(table(x))
  out <- paste0(names(freq), " (", freq, ")")
  out <- paste(out, collapse = ", ")
  return(out)
}
