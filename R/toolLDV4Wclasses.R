#' Ordered LDV 4W vehicle classes of EDGE-T
#'
#' Five size tiers followed by the body-type class. The order defines the distance between classes that is used
#' when demand or parameters of an absent class are assigned to the nearest present class.
#'
#' @author Johanna Hoppe
#' @return character vector of univocalNames
#' @export
toolLDV4Wclasses <- function() {
  c("Mini Car", "Small Car", "Lower Medium Car", "Upper Medium Car", "Large Car", "Light Truck and SUV")
}

#' Declared LDV 4W vehicle classes per country
#'
#' Reads the present LDV 4W classes from \code{inst/extdata/mapCountrySpecificVehicleTypes.csv}. The csv declares the
#' vehicle types of every country (the country specific decision tree) and is the authority: the input data are
#' checked against it in \code{calcEdgeTransportSAinputs()}, and a change of the class set is made explicit by
#' changing the csv. The model does not derive the presence at runtime.
#'
#' @details
#' The LDV 4W rows follow the presence rule (vehicle class update, December 2026): the classes of a country are
#' derived from its input sources (TRACCS segments, UCD classes), mapped to the EDGE-T vehicle classes
#' (\code{mappingTRACCStoEDGET.csv}, \code{mappingUCDtoEDGET.csv}). They are then checked against the GCAM 2010
#' energy service demand: a class below 2.5 percent of the LDV 4W demand of its EDGE-T region (regionCode21) is
#' removed.
#'
#' For a new source this means: map source data of undeclared classes to the nearest declared class with
#' \code{toolRemapLDV4Wclasses()} (as in \code{toolPrepareGCAM()} and \code{toolPrepareUCD()}), and expect
#' \code{toolCheckLDV4WclassPresence()} in \code{calcEdgeTransportSAinputs()} to stop if the new 2010 demand puts a
#' class below the threshold. The csv (and its copy \code{helpersMapCountrySpecificVehicleTypes.csv} in edgeTransport)
#' is then changed explicitly.
#'
#' @author Johanna Hoppe
#' @return data.table with columns region (ISO) and univocalName of the declared classes
#' @export
toolLDV4WclassPresence <- function() {
  univocalName <- present <- region <- . <- NULL

  presence <- fread(system.file("extdata", "mapCountrySpecificVehicleTypes.csv", package = "mrtransport",
                                mustWork = TRUE))
  return(presence[univocalName %in% toolLDV4Wclasses() & present == 1, .(region, univocalName)])
}

#' Nearest LDV 4W class per group
#'
#' Keeps per group the candidate whose class \code{to} is nearest to the class \code{from} in the order of
#' \code{toolLDV4Wclasses()}. If two classes are equally near, the smaller one is chosen.
#'
#' @author Johanna Hoppe
#' @param dt data.table with candidate rows
#' @param from,to names of the columns holding the target class and the candidate class
#' @param by grouping columns
#' @return dt with one row per group, without the helper columns
toolNearestLDV4Wclass <- function(dt, from, to, by) {
  classes <- toolLDV4Wclasses()
  set(dt, j = "pos", value = match(dt[[to]], classes))
  set(dt, j = "dist", value = abs(dt$pos - match(dt[[from]], classes)))
  setorderv(dt, c(by, "dist", "pos"))
  return(dt[, .SD[1], by = by][, c("dist", "pos") := NULL])
}

#' Map LDV 4W classes that are absent in a country to the nearest present class
#'
#' Applied to the region specific source mappings (GCAM, UCD). Demand of an absent class is added to the nearest
#' present class, intensive variables are weight-averaged by the source specific preparation.
#'
#' @author Johanna Hoppe
#' @param dt data.table with columns region (ISO) and univocalName
#' @param presence declared classes (columns region, univocalName), default from mapCountrySpecificVehicleTypes.csv
#' @return dt with univocalName replaced for absent LDV 4W classes
toolRemapLDV4Wclasses <- function(dt, presence = toolLDV4WclassPresence()) {
  univocalName <- region <- to <- . <- NULL

  lookup <- merge(CJ(region = unique(presence$region), from = toolLDV4Wclasses()),
                  presence[, .(region, to = univocalName)], by = "region", allow.cartesian = TRUE)
  lookup <- toolNearestLDV4Wclass(lookup, "from", "to", c("region", "from"))
  dt <- merge(dt, lookup, by.x = c("region", "univocalName"), by.y = c("region", "from"),
              all.x = TRUE, sort = FALSE)
  dt[!is.na(to), univocalName := to][, to := NULL]
  return(dt)
}

#' Fill missing LDV 4W class parameters with the values of the nearest class
#'
#' Rows with NA value for an LDV 4W class get the rows (all variables) of the nearest class with data in the same
#' region, technology and period. Rows without any donor are kept as they are.
#'
#' @author Johanna Hoppe
#' @param dt data.table with columns region, univocalName, technology, period, value and further columns
#' @return dt with filled LDV 4W rows
toolFillLDV4WclassGaps <- function(dt) {
  value <- univocalName <- donorClass <- NULL

  classes <- toolLDV4Wclasses()
  byCols <- c("region", "technology", "period")
  gaps <- is.na(dt$value) & dt$univocalName %in% classes
  missing <- unique(dt[gaps, c(byCols, "univocalName"), with = FALSE])
  if (nrow(missing) == 0) return(dt)
  donors <- dt[!is.na(value) & univocalName %in% classes]
  donorClasses <- setnames(unique(donors[, c(byCols, "univocalName"), with = FALSE]), "univocalName", "donorClass")
  chosen <- toolNearestLDV4Wclass(merge(missing, donorClasses, by = byCols, allow.cartesian = TRUE),
                                  "univocalName", "donorClass", c(byCols, "univocalName"))
  filled <- merge(chosen, donors, by.x = c(byCols, "donorClass"), by.y = c(byCols, "univocalName"),
                  allow.cartesian = TRUE)[, donorClass := NULL]
  unfilled <- dt[gaps][!chosen, on = c(byCols, "univocalName")]
  return(rbind(dt[!gaps], filled[, names(dt), with = FALSE], unfilled))
}

#' Check the LDV 4W classes against the demand threshold of the presence rule
#'
#' Stops if an LDV 4W class holds less than \code{threshold} of the 2010 LDV 4W energy service demand of its EDGE-T
#' region (see \code{\link{toolLDV4WclassPresence}}).
#'
#' @author Johanna Hoppe
#' @param esDemand data.table with the historical energy service demand on country level, columns region, period,
#'        univocalName, value
#' @param regionMap data.table with columns region (ISO) and regionCode21
#' @param threshold minimum share of a class in the 2010 LDV 4W demand of its EDGE-T region
#' @return invisible data.table with the regional shares of the classes
toolCheckLDV4WclassPresence <- function(esDemand, regionMap, threshold = 0.025) {
  univocalName <- period <- value <- region <- regionCode21 <- share <- . <- NULL

  shares <- merge(esDemand[univocalName %in% toolLDV4Wclasses() & period == 2010],
                  regionMap[, .(region, regionCode21)], by = "region")
  shares <- shares[, .(value = sum(value)), by = .(regionCode21, univocalName)]
  shares[, share := value / sum(value), by = regionCode21]
  below <- shares[share < threshold]
  if (nrow(below) > 0) {
    stop("LDV 4W class presence rule violated (see the help page of toolLDV4WclassPresence()): ",
         paste0(below$univocalName, " in ", below$regionCode21, " holds ", signif(100 * below$share, 2),
                " % of the 2010 LDV 4W demand", collapse = "; "), ".")
  }
  return(invisible(shares))
}

#' Describe rows of a completeness check
#'
#' @author Johanna Hoppe
#' @param rows data.table with the missing or surplus rows of the check
#' @param n maximum number of listed combinations of region, univocalName and technology
#' @return character string with the number of rows and the first combinations
toolDescribeRows <- function(rows, n = 20) {
  cols <- intersect(c("region", "univocalName", "technology"), names(rows))
  combos <- unique(rows[, do.call(paste, c(.SD, sep = "|")), .SDcols = cols])
  return(paste0(nrow(rows), " rows, e.g. ", paste(head(combos, n), collapse = "; ")))
}
