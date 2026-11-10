#' Material-to-UE conversion factors (mat2ue) of chemical products
#'
#' @description Returns the global, time-constant conversion factors that convert the material flows of
#' ammoFinal, methFinal, hvc and fertilizer [Gt or GtN] into chemicals UE (value added) [trn$2017], i.e. the
#' material prices in 2017$/kg. OtherChem is measured in value added directly (factor 1).
#' The factors are read from `inst/extdata/mat2ue_chemicals.csv`, which documents the sources
#' (compiled by Qianzhi Zhang, see "Market price of chemicals.xlsx").
#'
#' @return global magpie object (dims: product.all_in) in calcOutput format; call with `aggregate = FALSE`
#' @author Qianzhi Zhang, Leonie Schweiger
#'
calcAllChemicalMat2Ue <- function() {
  mat2ue <- toolGetMapping("mat2ue_chemicals.csv", where = "mrindustry")

  x <- new.magpie(
    cells_and_regions = "GLO",
    years = NULL,
    names = paste0(mat2ue$product, ".ue_chemicals"),
    sets = c("region", "year", "product", "all_in"),
    fill = mat2ue$mat2ue
  )

  return(list(
    x = x,
    weight = NULL,
    isocountries = FALSE,
    unit = "2017$/kg or 2017$/kgN (OtherChem: 2017$/2017$)",
    description = "Global, time-constant conversion factors from chemical material flows to chemicals UE (value added)."
  ))
}
