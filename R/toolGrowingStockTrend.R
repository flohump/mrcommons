#' @title toolGrowingStockTrend
#' @description Interpolates the unreported years after the first reported year of a growing stock series linearly
#' (last reported value held). Replaces the years before the first reported year by the linear trend
#' from that year to 2020 (to the last year if it is 2020), where the trend value is positive. Series with fewer
#' than two years from the first reported one, or without change in these years, stay as they are.
#'
#' @param perHa growing stock per ha (country x year x category), unreported years filled
#' @param reported 1 where a year of a series is reported, 0 where not, same dimensions as perHa
#' @param sameValue relative difference below which the years from the first reported one count as unchanged
#' @return perHa with interpolated unreported years and the trend in the leading unreported years
#' @author Florian Humpenoeder
#' @seealso \code{\link{calcGrowingStockFRA}}
toolGrowingStockTrend <- function(perHa, reported, sameValue = 1e-6) {
  years <- getYears(perHa, as.integer = TRUE)
  for (item in getNames(perHa)) {
    for (country in getItems(perHa, 1)) {
      isReported <- as.vector(reported[country, , item]) == 1
      after <- !isReported & cumsum(isReported) > 0
      if (any(after)) {
        known <- as.vector(perHa[country, isReported, item])
        filled <- rep(known[length(known)], sum(after))
        if (length(known) > 1) {
          filled <- stats::approx(years[isReported], known, xout = years[after], rule = 2)$y
        }
        perHa[country, after, item] <- filled
      }
    }
  }
  yearNumber <- perHa * 0 + new.magpie("GLO", years, NULL, years)
  # leading: 1 in the years before the first reported year; first: 1 in that year
  leading <- first <- perHa * 0
  noneBefore <- 1
  for (year in years) {
    noneUpTo <- noneBefore * (1 - setYears(reported[, year, ], NULL))
    leading[, year, ] <- noneUpTo
    first[, year, ] <- noneBefore - noneUpTo
    noneBefore <- noneUpTo
  }
  firstYear <- dimSums(first * yearNumber, dim = 2)
  firstValue <- dimSums(first * perHa, dim = 2)
  toLastYear <- firstYear == 2020
  endYear <- 2020 + toLastYear * (max(years) - 2020)
  endValue <- setYears(perHa[, 2020, ], NULL) * (1 - toLastYear) + setYears(perHa[, max(years), ], NULL) * toLastYear
  slope <- (endValue - firstValue) / (endYear - firstYear)
  trend <- firstValue - slope * (firstYear - yearNumber)

  fromFirst <- perHa * (1 - leading) + firstValue * leading
  restMean <- dimSums(perHa * (1 - leading), dim = 2) / dimSums(1 - leading, dim = 2)
  spread <- magpply(fromFirst, max, DIM = 2) - magpply(fromFirst, min, DIM = 2)
  changes <- dimSums(1 - leading, dim = 2) >= 2 & restMean > 0 & spread > sameValue * restMean
  useTrend <- leading * changes * (trend > 0) == 1
  useTrend[is.na(useTrend)] <- FALSE
  perHa[useTrend] <- trend[useTrend]
  return(perHa)
}
