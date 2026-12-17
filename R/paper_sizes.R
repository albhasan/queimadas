#' Get paper size
#'
#' @description
#' Get the dimensions of a international standard paper size.
#'
#' @param name name of the paper size (e.g. "A4").
#' @param orientation either landscape (ls) or portrait (pt).
#'
#' @return a names list.
#'
#' @export
#'
get_paper_size <- function(name, orientation = "ls") {
  pnames <- c("A-2", "A-1", "A0", "A1", "A2", "A3", "A4", "A5", "A6", "A7", "A8", "A9", "A10")
  stopifnot("Paper size not found!" = name %in% pnames)
  stopifnot("Invalid orientation!" = orientation %in% c("ls", "pt"))

  a_series <-
    data.frame(
      name = pnames,
      width  = as.integer(c(1683, 1189,  841, 594, 420, 297, 210, 148, 105,  74, 52, 37, 26)),
      height = as.integer(c(2379, 1683, 1189, 841, 594, 420, 297, 210, 148, 105, 74, 52, 37))
    )

  a_series_inv <- a_series
  a_series_inv[["w"]] <- a_series_inv[["width"]]
  a_series_inv[["width"]] <- a_series_inv[["height"]]
  a_series_inv[["height"]] <- a_series_inv[["w"]]
  a_series_inv[["w"]] <- NULL

  res <- rbind(a_series, a_series_inv)
  res <- res[order(res[["name"]]), ]

  res["orientation"] <- ifelse(
    test = res[["width"]] > res[["height"]],
    yes = "ls",
    no = "pt"
  )
  res["units"] <- "mm"

  return(as.list(
    res[res[["name"]] == name & res[["orientation"]] == orientation, ]
  ))

}
