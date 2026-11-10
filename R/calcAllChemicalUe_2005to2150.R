#' Chemicals UE (value added) per chemical product for 2005-2150
#'
#' @description Calculates the UE (value added) of the chemical products hvc, methFinal, ammoFinal, fertilizer
#' and OtherChem. With constant material-to-UE conversion factors mat2ue_i (see [calcAllChemicalMat2Ue()]),
#' the UE of a product is proportional to its material flow, UE_i(t) = m_i(t) * mat2ue_i. The total chemicals UE
#' used in REMIND is the sum over all products and therefore reflects the material projections.
#'
#' With the total chemicals UE u(t, dS) of demand scenario dS from [calcFeDemandIndustry()] and the relative
#' change of material production M_i(t) = m_i(t) / m_i(2020):
#' \itemize{
#'   \item t <= 2020: UE_i(t) = mat2ue_i * m_i(t) with the historic material flows of [calcAllChemicalFlows_2005to2020()]
#'     (constant UE shares of 2020 applied to u(t, SSP2)), so that the historic flows fixed in REMIND are
#'     consistent with the UE.
#'   \item hvc, methFinal, ammoFinal (t > 2020):
#'     UE_i(t, dS) = UE_i(2020) * M_i(t) * [u(t, dS) / u(2020, dS)] / [u(t, SSP2) / u(2020, SSP2)].
#'     M_i is taken from IEA The Future of Petrochemicals (until 2050; afterwards the material grows like
#'     u(t, SSP2)). The IEA projections are interpreted as SSP2-consistent, the deviation of the demand scenario
#'     from SSP2 (GDP and specific material demand modifications) is applied on top.
#'   \item OtherChem (t > 2020): UE_o(t, dS) = UE_o(2020) * u(t, dS) / u(2020, dS), i.e. it follows the total
#'     chemicals UE projection.
#'   \item fertilizer (t > 2020): UE_f(t, LU, RCP) = UE_f(2020) * M_f(t, LU, RCP) with the fertilizer projections
#'     of MAgPIE, which depend on the land-use scenario and the RCP, but not on the demand scenario.
#' }
#' All calculations are done at the resolution of regionmapping_21_EU11 and disaggregated to countries
#' with the same weight as the historic flows (total chemicals FE of [calcChemicalTotal()], 2020 values for
#' the future).
#'
#' @param subtype
#'   - `materials`: UE of hvc, methFinal, ammoFinal and OtherChem per demand scenario
#'   - `fertilizer`: UE of fertilizer per MAgPIE land-use scenario and RCP
#' @param scenarios demand scenarios (as used by [calcFeDemandIndustry()], shortcuts like "SSPs" are allowed);
#'   only used for subtype `materials`. SSP2 is always included as reference.
#'
#' @return magpie object in calcOutput format
#' @author Leonie Schweiger
#'
calcAllChemicalUe_2005to2150 <- function(subtype, scenarios = "SSP2") {
  if (!subtype %in% c("materials", "fertilizer")) {
    stop("Invalid subtype -- supported subtypes are: materials, fertilizer")
  }

  remindYears <- c(seq(2005, 2060, 5), seq(2070, 2110, 10), 2130, 2150)
  histYears <- c(2005, 2010, 2015, 2020)
  futureYears <- remindYears[remindYears > 2020]
  ieaProducts <- c("hvc", "methFinal", "ammoFinal")
  products <- c(ieaProducts, "fertilizer", "OtherChem")

  # relative change compared to 2020 (1 if the value in 2020 is 0, i.e. no production in 2020)
  .toChange <- function(x) {
    change <- x / setYears(x[, 2020, ], NULL)
    change[!is.finite(change)] <- 1
    change
  }

  # ---------------------------------------------------------------------------
  # Historic UE per product from the historic material flows and the (global) mat2ue factors
  # ---------------------------------------------------------------------------
  mat2ue <- collapseDim(calcOutput("AllChemicalMat2Ue", aggregate = FALSE), dim = "all_in")

  matHist <- calcOutput("AllChemicalFlows_2005to2020",
                       regionmapping = "regionmapping_21_EU11.csv")[, , products]  # final products only
  getSets(matHist)["d3.1"] <- "product"
  ueHist <- matHist * mat2ue[, , products]
  ue2020 <- setYears(ueHist[, 2020, ], NULL)

  if (subtype == "materials") {
    # -------------------------------------------------------------------------
    # Total chemicals UE u(t, dS) per demand scenario, change relative to 2020
    # -------------------------------------------------------------------------
    scenarios <- unique(c(mrdrivers::toolReplaceShortcuts(scenarios), "SSP2"))

    u <- calcOutput("FeDemandIndustry", scenarios = scenarios,
                    regionmapping = "regionmapping_21_EU11.csv")[, remindYears, "ue_chemicals"]
    u <- collapseDim(u, dim = 3.2)
    getSets(u)["d3.1"] <- "scenario"
    uRef <- collapseDim(u[, , "SSP2"], dim = 3)
    uChange <- .toChange(u)
    uRefChange <- collapseDim(uChange[, , "SSP2"], dim = 3)

    # -------------------------------------------------------------------------
    # IEA The Future of Petrochemicals (2017, 2025-2050): interpolate 2020 linearly between 2017 and 2025
    # and calculate the change of production relative to 2020
    # -------------------------------------------------------------------------
    .ieaChange <- function(x, product) {
      getYears(x) <- as.integer(gsub("[^0-9]", "", getYears(x)))  # years are named X2015, X2017, ...
      x <- dimSums(x, dim = 3)
      x <- mbind(time_interpolate(x[, c(2017, 2025), ], 2020), x[, seq(2025, 2050, 5), ])
      x <- .toChange(x)
      getNames(x) <- product
      getSets(x)["d3.1"] <- "product"
      x
    }

    ieaHvc <- calcOutput("IEA_Petrochem", subtype = "production5type_Ethylene",
                         regionmapping = "regionmapping_21_EU11.csv") +
      calcOutput("IEA_Petrochem", subtype = "production5type_Propylene",
                 regionmapping = "regionmapping_21_EU11.csv") +
      calcOutput("IEA_Petrochem", subtype = "production5type_BTX",
                 regionmapping = "regionmapping_21_EU11.csv")
    ieaMeOH <- calcOutput("IEA_Petrochem", subtype = "production5type_Methanol",
                          regionmapping = "regionmapping_21_EU11.csv")
    ieaAmmo <- calcOutput("IEA_Petrochem", subtype = "production5type_Ammonia",
                          regionmapping = "regionmapping_21_EU11.csv")
    materialChange <- mbind(
      .ieaChange(ieaHvc, "hvc"),
      .ieaChange(ieaMeOH, "methFinal"),
      .ieaChange(ieaAmmo, "ammoFinal")
    )

    # after 2050 (end of IEA projections), the material production grows like u(t, SSP2)
    lateYears <- futureYears[futureYears > 2050]
    materialChange <- mbind(
      materialChange,
      setYears(materialChange[, 2050, ], NULL) * uRef[, lateYears, ] / setYears(uRef[, 2050, ], NULL)
    )

    missingYears <- setdiff(futureYears, getYears(materialChange, as.integer = TRUE))
    if (length(missingYears) > 0) {
      stop("IEA projections missing for years: ", paste(missingYears, collapse = ", "))
    }

    # -------------------------------------------------------------------------
    # future UE (t > 2020) per demand scenario (dims product.scenario)
    #   - IEA products: change of the IEA projection, scaled with the deviation of the demand scenario from SSP2
    #   - OtherChem: change of the total chemicals UE of the demand scenario
    # -------------------------------------------------------------------------
    ueFuture <- mbind(
      ue2020[, , ieaProducts] * materialChange[, futureYears, ieaProducts] *
        uChange[, futureYears, ] / uRefChange[, futureYears, ],
      ue2020[, , "OtherChem"] * uChange[, futureYears, ]
    )
    ueHistScen <- add_dimension(ueHist[, , c(ieaProducts, "OtherChem")], dim = 3.2, add = "scenario", nm = scenarios)

    x <- mbind(ueHistScen, ueFuture[, , getNames(ueHistScen)])
    x <- dimOrder(x, c(2, 1), dim = 3)  # scenario.product

    description <- paste("UE (value added) of hvc, methFinal, ammoFinal and OtherChem per demand scenario,",
                         "based on IEA The Future of Petrochemicals and calcFeDemandIndustry")
  } else {
    # -------------------------------------------------------------------------
    # fertilizer: MAgPIE projections per land-use scenario and RCP (dims SSP.RCP)
    # -------------------------------------------------------------------------
    fertilizer <- collapseNames(calcOutput("MAgPIEReport", subtype = "fertilizer",
                                           regionmapping = "regionmapping_21_EU11.csv"))

    missingYears <- setdiff(futureYears, getYears(fertilizer, as.integer = TRUE))
    if (length(missingYears) > 0) {
      stop("MAgPIE fertilizer projections missing for years: ", paste(missingYears, collapse = ", "))
    }

    ueFert2020 <- collapseDim(ue2020[, , "fertilizer"], dim = 3)
    x <- mbind(
      magpie_expand(collapseDim(ueHist[, , "fertilizer"], dim = 3), fertilizer[, histYears, ]),
      ueFert2020 * .toChange(fertilizer[, c(2020, futureYears), ])[, futureYears, ]
    )
    getSets(x)[c("d3.1", "d3.2")] <- c("SSP", "RCP")

    description <- "UE (value added) of fertilizer per MAgPIE land-use scenario and RCP"
  }

  if (anyNA(x)) stop("NA values in chemicals UE projections")

  # ---------------------------------------------------------------------------
  # Disaggregate from EU21 regions to countries with the weight of the historic flows
  # (total chemicals FE, 2020 values for the future)
  # ---------------------------------------------------------------------------
  chemTotal <- calcOutput("ChemicalTotal", aggregate = FALSE)
  weight <- time_interpolate(chemTotal, remindYears, extrapolation_type = "constant")

  x <- toolDisaggregateFromEU21(x, weight = weight)

  return(list(
    x = x,
    weight = NULL,
    unit = "trn$2017",
    min = 0,
    description = description
  ))
}
