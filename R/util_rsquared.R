#' Get r-squared breaks
#'
#' @description
#' Get information about how to format rsquared, like break values, colors, and
#' names to be used in plots.
#'
#' @return a tibble with 3 columns: rbreaks, rcolors, and rnames.
#'
#' @export
#'
get_rsquared_breaks <- function() {
  rbreaks <- NULL

  rsqr_breaks_tb <- tibble::tibble(
    rbreaks = sort(c(-Inf, -1, 0, 0.1, 0.2, 0.3, 0.4, 0.5, 0.6, 0.7, 0.8, 0.9, 1, Inf)),
    rcolors = scales::viridis_pal(option = "magma")(length(rbreaks)),
    rnames = c(
      NA,
      "-1  <= rsq < 0",
      "0   <= rsq < 0.1",
      "0.1 <= rsq < 0.2",
      "0.2 <= rsq < 0.3",
      "0.3 <= rsq < 0.4",
      "0.4 <= rsq < 0.5",
      "0.5 <= rsq < 0.6",
      "0.6 <= rsq < 0.7",
      "0.7 <= rsq < 0.8",
      "0.8 <= rsq < 0.9",
      "0.9 <= rsq < 1",
      "rsq >= 1.00",
      NA
    )
  )
  return(rsqr_breaks_tb)
}

classify_rsquared <- function(dat_tb, breaks_tb, rsquared_col) {
  #TODO: This function is almost identical to classify_pvalues.
  #      Can we merge them?
  rinterval <- NULL
  stopifnot(
    "Columns not found in breaks_tb!" =
    all(c("rbreaks", "rcolors", "rnames") %in% colnames(breaks_tb))
  )
  res <-
    dat_tb |>
    dplyr::mutate(
      rinterval = purrr::map_chr(
        .x = {{rsquared_col}},
        #.x = rsquared, #TODO: remove this line!
        .f = find_interval_name,
        breaks = breaks_tb[["rbreaks"]],
        bnames = breaks_tb[["rnames"]]
      ),
      rinterval = factor(
        x = rinterval,
        levels = breaks_tb[["rnames"]],
        ordered = TRUE
      ),
      rcolor = breaks_tb[["rcolors"]][rinterval]
    )
  return(res)
}
