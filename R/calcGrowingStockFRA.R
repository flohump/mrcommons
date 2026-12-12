#' @title calcGrowingStockFRA
#' @description
#' Growing stock per ha (m3/ha) of one FRA 2025 forest category at country level, all reporting years, in these steps:
#' Entries before a series break listed in inst/extdata/regional/growingStockFRAexclusions.csv count as unreported.
#' Unreported years after the first reported year are interpolated (the last reported value held); those before it
#' get the linear trend from that year to 2020, or to 2025 if that year is 2020, where the trend value is positive.
#' A 2025 value equal to the 2020 value (carried forward) gets the 2015 to 2020 change of the series.
#' A country without an entry gets the planted-forest value (plantation, other planted forest) or the whole-forest
#' value (naturally regenerating forest).
#' The weight is the category area; a country still without a value gets none, nor does an entry excluded in the
#' csv file (copies, no method, not representative, volume at harvest; from the country texts), whose value is 0.
#' The entry rules are those of \code{\link{toolGrowingStockEntries}}, shared with mrvalidation's calcValidGS; that
#' function shows reported values only, while here every year gets a value by the fills above.
#'
#' @param category FRA category: "plantation", "other_planted", "nat_reg", "planted" (all planted forest) or
#' "forest" (all forest). Several categories give one item per category.
#' @param indicator "per_ha" (m3/ha, area-weighted) or "measured": flag per country, weighted with the 2020 area of
#' the countries with a value, 1 where the per-ha series is the country's own entry and changes over the reporting
#' years to 2020 (not for "planted" and "forest"). A planted entry equal to the naturally regenerating value in any
#' of these years counts as none.
#' @param years Years, interpolated between the FRA years (NULL: the FRA years; not used by "measured").
#' @return List of magpie objects with results on country level, weight on country level, unit and description.
#' @author Florian Humpenoeder
#' @examples
#' \dontrun{
#' calcOutput("GrowingStockFRA", category = "plantation", aggregate = TRUE)
#' }
#'
#' @export

calcGrowingStockFRA <- function(category = "plantation", indicator = "per_ha", years = NULL) {
  if (!all(category %in% c("plantation", "other_planted", "nat_reg", "planted", "forest"))) {
    stop("Invalid category. Use 'plantation', 'other_planted', 'nat_reg', 'planted' or 'forest'.")
  }
  if (!indicator %in% c("per_ha", "measured")) {
    stop("Invalid indicator. Use 'per_ha' or 'measured'.")
  }
  if (indicator == "measured" && !all(category %in% c("plantation", "other_planted", "nat_reg"))) {
    stop("Indicator 'measured' is defined for 'plantation', 'other_planted' and 'nat_reg' only.")
  }
  if (length(category) > 1) {
    parts <- lapply(category, function(oneCategory) {
      calcOutput("GrowingStockFRA", category = oneCategory, indicator = indicator, years = years,
                 aggregate = FALSE, supplementary = TRUE)
    })
    bind <- function(what) {
      return(mbind(lapply(seq_along(parts), function(index) setNames(parts[[index]][[what]], category[index]))))
    }
    return(list(x = bind("x"),
                weight = bind("weight"),
                min = 0,
                max = parts[[1]]$max,
                unit = parts[[1]]$unit,
                description = paste("FRA 2025 growing stock by forest category,", indicator)))
  }
  sameValue <- 1e-6 # relative difference below which two values count as equal
  sameStock <- 0.5 # m3/ha, difference below which two per-ha values count as equal

  perHaByCategory <- function(subtype) {
    growingStock <- readSource("FRA2025", subtype = subtype, convert = TRUE)
    growingStock <- growingStock[, , grep("gs_ha_", getNames(growingStock), value = TRUE, fixed = TRUE)]
    getNames(growingStock) <- unname(magpiesets::FRAnames(sub("gs_ha_", "", getNames(growingStock), fixed = TRUE)))
    return(growingStock)
  }
  fraName <- magpiesets::FRAnames(category)
  fallbackName <- magpiesets::FRAnames(if (category %in% c("nat_reg", "forest")) "forest" else "planted")
  entries <- perHaByCategory("growing_stock")
  raw <- collapseNames(entries[, , fraName])
  perHa <- entries[, , unique(c(fraName, fallbackName))]
  reported <- perHaByCategory("growing_stock_reported")[, , getNames(perHa)]
  reportedEntry <- collapseNames(reported[, , fraName])

  counted <- toolGrowingStockEntries(raw, category)
  excluded <- as.vector(dimSums(counted, dim = 2) == 0)
  for (country in getItems(counted, 1)[!excluded & as.vector(dimSums(1 - counted, dim = 2) > 0)]) {
    beforeBreak <- as.vector(counted[country, , ] == 0)
    reportedAfter <- !beforeBreak & as.vector(reported[country, , fraName]) == 1
    meanYears <- if (any(reportedAfter)) reportedAfter else !beforeBreak
    perHa[country, beforeBreak, fraName] <- mean(perHa[country, meanYears, fraName])
    reported[country, beforeBreak, fraName] <- 0
  }
  perHa <- toolGrowingStockTrend(perHa, reported, sameValue = sameValue)
  # a 2025 value carried forward from 2020 continues the 2015 to 2020 change
  value2020 <- setYears(perHa[, 2020, ], NULL)
  change2015to2020 <- value2020 - setYears(perHa[, 2015, ], NULL)
  value2025 <- setYears(perHa[, 2025, ], NULL)
  carried <- value2020 > 0 & abs(value2025 - value2020) < sameValue * value2020 &
    abs(change2015to2020) > sameValue * value2020 & value2020 + change2015to2020 > 0
  value2025[carried] <- (value2020 + change2015to2020)[carried]
  perHa[, 2025, ] <- value2025

  x <- collapseNames(perHa[, , fraName])
  area <- readSource("FRA2025", subtype = "forest_area", convert = TRUE)
  getNames(area) <- magpiesets::FRAnames(getNames(area))
  weight <- collapseNames(area[, , fraName])
  fallback <- collapseNames(perHa[, , fallbackName])
  fill <- which(x == 0 & fallback > 0)
  x[fill] <- fallback[fill]
  weight[x == 0] <- 0

  if (indicator == "measured") {
    upTo2020 <- getYears(raw)[getYears(raw, as.integer = TRUE) <= 2020]
    natural <- if (category == "nat_reg") NULL else collapseNames(entries[, , magpiesets::FRAnames("nat_reg")])
    ownEntry <- toolGrowingStockEntries(raw, category, natural = natural, copyYears = upTo2020,
                                        copyTolerance = sameStock)[, upTo2020, ]
    own <- raw[, upTo2020, ]
    # spread over the reported years that count as the country's entry
    ownReported <- own
    ownReported[ownEntry == 0 | reportedEntry[, upTo2020, ] == 0] <- NA
    valueRange <- function(values) {
      if (all(is.na(values))) {
        return(0)
      }
      return(max(values, na.rm = TRUE) - min(values, na.rm = TRUE))
    }
    spread <- magpply(ownReported, valueRange, DIM = 2)
    flag <- dimSums(ownEntry, dim = 2) > 0 & dimSums(own > 0, dim = 2) > 0 & spread >= sameStock
    # an excluded entry keeps its weight and counts as not flagged
    return(list(x = new.magpie(getItems(raw, 1), NULL, NULL, as.numeric(flag)),
                weight = setYears(weight[, 2020, ], NULL) + 10^-10,
                min = 0,
                max = 1,
                unit = "1",
                description = paste("Countries whose FRA 2025 growing stock per ha of", fraName, "is",
                                    "a series of its own that changes over the reporting years")))
  }
  x[excluded, , ] <- 0
  weight[excluded, , ] <- 0
  weight <- weight + 10^-10
  if (!is.null(years)) {
    x <- time_interpolate(x, years)
    weight <- time_interpolate(weight, years)
  }

  return(list(x = x,
              weight = weight,
              min = 0,
              unit = "m3/ha",
              description = paste("FRA 2025 growing stock per ha of", fraName, "(see calcGrowingStockFRA)")))
}
