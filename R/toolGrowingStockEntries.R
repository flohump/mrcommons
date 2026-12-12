#' @title toolGrowingStockEntries
#' @description Marks which FRA 2025 growing stock entries of a forest category count, by the rules of
#' inst/extdata/regional/growingStockFRAexclusions.csv: an excluded entry counts in no year, an entry with a series
#' break not in the years before the break. If the naturally regenerating value is given, an entry that equals it
#' in any of the copy years counts in no year either (for the planted categories, where such an entry is a copy).
#'
#' @param stock growing stock per ha of the category (country x year), 0 where there is no entry
#' @param category categories of the exclusion list to apply ("plantation", "other_planted", "nat_reg", "forest")
#' @param natural growing stock per ha of naturally regenerating forest, same dimensions as stock (NULL: no copy test)
#' @param copyYears years in which the copy test compares the two values
#' @param copyTolerance largest difference (m3/ha) at which the two values count as equal
#' @return magpie object (country x year): 1 where the entry counts, 0 where not
#' @author Florian Humpenoeder
#' @seealso \code{\link{calcGrowingStockFRA}}
#' @export
toolGrowingStockEntries <- function(stock, category, natural = NULL, copyYears = getYears(stock),
                                    copyTolerance = 0.5) {
  exclusions <- toolGetMapping("growingStockFRAexclusions.csv", type = "regional", where = "mrcommons")
  exclusions <- exclusions[exclusions$category %in% category & exclusions$iso3 %in% getItems(stock, 1), ]
  counts <- stock * 0 + 1
  years <- getYears(stock, as.integer = TRUE)
  hasBreak <- !is.na(exclusions$firstYear)
  counts[exclusions$iso3[!hasBreak], , ] <- 0
  for (row in which(hasBreak)) {
    beforeBreak <- years < exclusions$firstYear[row]
    counts[exclusions$iso3[row], beforeBreak, ] <- 0
  }
  if (!is.null(natural)) {
    isCopy <- stock[, copyYears, ] > 0 & abs(stock[, copyYears, ] - natural[, copyYears, ]) < copyTolerance
    counts <- counts * (dimSums(isCopy, dim = 2) == 0)
  }
  return(counts)
}
