#' Fill the weights of technologies without demand
#'
#' Source classes are merged into EDGE-T classes with demand weighted means. A technology without demand in a
#' country (e.g. BEV in 2010, natural gas cars in most countries) has no weight of its own. It gets the demand of
#' its source class summed over all technologies, so that the source classes keep their relative size in the mean.
#' Rows of a class without any demand get weight 1 (equal weights).
#'
#' @author Johanna Hoppe
#' @param dt data.table with the weight column
#' @param col name of the weight column
#' @param by columns that identify the source class, e.g. region, period and class
#' @return dt with filled weights
toolFillClassWeights <- function(dt, col, by) {
  classWeight <- NULL

  set(dt, which(is.na(dt[[col]])), col, 0)
  dt[, classWeight := sum(.SD[[1]]), by = by, .SDcols = col]
  zero <- which(dt[[col]] == 0)
  set(dt, zero, col, dt$classWeight[zero])
  dt[, classWeight := NULL]
  set(dt, which(dt[[col]] == 0), col, 1)
  return(dt)
}
