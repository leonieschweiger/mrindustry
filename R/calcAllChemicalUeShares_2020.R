#' Calculates UE shares for all chemicals (including OtherChem) in 2020 from 
#' final product flows (methFinal, ammoFinal, HVC, fertilizer), 
#' material prices (mat2ue) and the total UE of chemicals (from FeDemandIndustry).
#' Shares are aggregated to the country level.
#' 
#' @author Qianzhi Zhang
#'
calcAllChemicalUeShares_2020 <- function() {
  
  # ---------------------------------------------------------------------------
  # Material-to-UE Conversion Factors (mat2ue)
  #    - ue_chemicals is measured in value added (trn$2017), material in Gt,
  #      so mat2ue is the material price in trn$2017/Gt = 2017$/kg (2017$/kgN for fertilizer).
  #    - constants and sources are documented in inst/extdata/mat2ue_chemicals.csv
  # ---------------------------------------------------------------------------
  p37_mat2ue <- toolGetMapping("mat2ue_chemicals.csv", where = "mrindustry") %>%
    select(Product = "product", "mat2ue")

  # ---------------------------------------------------------------------------
  # Calculate Chemical Flow UE for 2020
  #    - Retrieve ChemicalFlow data for 2020, remove unwanted columns, and filter out 
  #      rows for 'ammonia' and 'methanol' (since these are not processed here).
  #    - Join with the conversion factors and calculate the material-to-UE value.
  # ---------------------------------------------------------------------------
  ChemicalFlows_2020 <- calcOutput("ChemicalFlows_2020", regionmapping = "regionmapping_21_EU11.csv")[, "y2020", ] %>%
    as.data.frame() %>%
    select(-"Cell") %>%
    filter(!.data$Data1 %in% c("ammonia", "methanol")) %>%
    left_join(p37_mat2ue, by = c("Data1" = "Product")) %>%
    mutate(ue_material = .data$Value * .data$mat2ue)
  
  
  # ---------------------------------------------------------------------------
  # Retrieve Industrial Demand Data for Chemicals
  #    - Get the feIndustry data from the FeDemandIndustry output for 2020.
  # ---------------------------------------------------------------------------
  ueChemicals <- calcOutput("FeDemandIndustry", warnNA = FALSE, aggregate = FALSE, scenarios=c("SSP2"))[, "y2020", "SSP2.ue_chemicals"]

  feIndustry <- calcOutput("FeDemandIndustry", warnNA = FALSE, regionmapping = "regionmapping_21_EU11.csv", scenarios=c("SSP2"))[, "y2020", "SSP2.ue_chemicals"] %>%
    as.data.frame() %>%
    select(-"Cell")
  
  
  # ---------------------------------------------------------------------------
  # Calculate UE Share for Each Chemical Product
  #    - Join the chemical flow data with industry demand data (by Region).
  #    - Compute the share (ue_share) by dividing the ue_material by the corresponding industry demand.
  # ---------------------------------------------------------------------------
  AllChemicalUEShares_2020 <- ChemicalFlows_2020 %>%
    left_join(feIndustry, by = "Region") %>%
    mutate(ue_share = .data$ue_material / .data$Value.y) %>%   # 'Value.y' from feIndustry
    select("Region", "Year.x", "Data1.x", "ue_share")
  
  
  # ---------------------------------------------------------------------------
  # Account for Residual ("OtherChem") Share
  #    - For each region and year, sum the ue_share of existing products.
  #    - Create a new row for "OtherChem" representing the remaining share (1 minus the sum).
  # ---------------------------------------------------------------------------
  ue_summary <- AllChemicalUEShares_2020 %>%
    group_by(.data$Region, .data$Year.x) %>%
    summarise(
      ue_sum = sum(.data$ue_share, na.rm = TRUE),
      .groups = "drop"
    )
  
  AllChemicalUEShares_2020 <- AllChemicalUEShares_2020 %>%
    bind_rows(
      ue_summary %>%
        mutate(
          Data1.x = "OtherChem",       # New product name for residual share
          ue_share = 1 - .data$ue_sum         # Remaining share
        )
    ) %>%
    mutate(all_in = "ue_chemicals") %>%
    select("Region", "Year.x", "Data1.x", "all_in", "ue_share")
  
  
  # ---------------------------------------------------------------------------
  # Convert to Magpie Object and Disaggregate to Country Level
  #    - Convert the UE data to a magpie object and copy the regional (EU21) shares to the countries.
  # ---------------------------------------------------------------------------
  x <- as.magpie(AllChemicalUEShares_2020, spatial = 1, temporal = 2)
  x <- toolDisaggregateFromEU21(x)

  # ---------------------------------------------------------------------------
  # Set Weighting and Return Final Output
  #    - ue_share is an intensive variable, so it is aggregated as a mean weighted by total
  #      chemical UE demand; the aggregated share then equals sum(ue_material) / sum(ue_chemicals).
  #    - Aggregation targets without chemical UE demand fall back to an unweighted mean (zeroWeight = "fix").
  # ---------------------------------------------------------------------------
  weight <- ueChemicals[getItems(x, dim = 1), , ]

  return(list(
    x = x,
    weight = weight,
    aggregationArguments = list(zeroWeight = "fix"),
    unit = "share",  
    description = "Unit energy (UE) share of chemicals including OtherChem in 2020."
  ))
}

