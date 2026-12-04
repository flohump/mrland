#' @title calcSelectiveLogging
#' @description Selective logging in natural forest by country: log volume extracted per logged ha (`extract`, m3
#' per ha) and carbon lost per m3 extracted (`cfac`, tC per m3), for the field sites of Pearson et al. 2014. Brazil:
#' 15 m3 per ha (log volume of the Imazon mill surveys of 1998 and 2004, Lentini et al. 2005, over the logged area of
#' Asner et al. 2005). Republic of Congo and Indonesia: 9 and 34 m3 per ha (Pearson et al. 2014, Environmental
#' Research Letters 9:034017, Table 1). Carbon lost per m3: 1.36, 0.99 and 1.49 (Pearson et al. 2017, Carbon
#' Balance and Management 12:3, Table 2). Countries without a value get 0 and carry no weight. Weight: FAOSTAT
#' industrial roundwood production, mean 2015 to 2019.
#' @return List of magpie objects with results on country level, weight, unit and description.
#' @author Florian Humpenoeder
#' @examples
#' \dontrun{
#' calcOutput("SelectiveLogging", round = 2)
#' }
calcSelectiveLogging <- function() {
  fao <- readSource("FAO_online", "ForestProdTrade2026")
  wood <- dimSums(collapseNames(fao[, 2015:2019, "production"][, , "1865|Industrial roundwood"]), dim = 2) / 5
  x <- new.magpie(getItems(wood, 1), NULL, c("extract", "cfac"), fill = 0)
  x[c("BRA", "COG", "IDN"), , "extract"] <- c(15, 9, 34)
  x[c("BRA", "COG", "IDN"), , "cfac"] <- c(1.36, 0.99, 1.49)
  return(list(x = x, weight = wood * (x > 0) + 1e-10, min = 0, unit = "m3 per ha (extract), tC per m3 (cfac)",
              description = "Selective logging: extracted volume per logged ha and carbon lost per m3 extracted"))
}
