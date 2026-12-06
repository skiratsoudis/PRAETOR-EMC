###############################################################################
# PRAETOR_EMC_Decision_Studio_FINAL_v1.4.2.R
#
# PRAETOR-EMC
# Procurement-Resilient Adaptive Expeditionary Transportation and Operational
# Routing with Entropy-guided Military Contracting
#
# Entropy-calibrated, interval-robust, multicriteria MILP for contractor-enabled
# military deployment planning.
#
# Main method:
#   1. Build one sparse robust MILP.
#   2. Compute strict single-criterion ideals.
#   3. Construct tolerance-refined payoff anchors by
#      lexicographic refinement of every primary optimum.
#   4. Estimate Shannon-entropy criterion weights.
#   5. Integrate entropy and doctrine weights multiplicatively.
#   6. Solve an augmented weighted Tchebycheff MILP.
#   7. Run workbook-defined or one-at-a-time sensitivity experiments.
#
# Usage:
#   Rscript PRAETOR_EMC_Decision_Studio_FINAL_v1.4.2.R input.xlsx
#   Rscript PRAETOR_EMC_Decision_Studio_FINAL_v1.4.2.R --self-test input.xlsx
###############################################################################

required_packages <- c(
  "shiny", "shinythemes", "DT",
  "readxl", "openxlsx", "openxlsx2", "writexl",
  "ggplot2", "dplyr", "tidyr", "scales",
  "Matrix", "highs"
)
missing_packages <- required_packages[
  !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]
if (length(missing_packages) > 0) {
  stop(
    "Missing required R package(s): ", paste(missing_packages, collapse = ", "),
    ". Run PRAETOR_EMC_Install_Packages.R and restart R."
  )
}

suppressPackageStartupMessages({
  library(shiny)
  library(shinythemes)
  library(DT)
  library(readxl)
  library(openxlsx)
  library(ggplot2)
  library(dplyr)
  library(tidyr)
  library(scales)
  library(Matrix)
  library(highs)
})

PRAETOR_EMC_VERSION <- "1.4.2"
EPS <- 1e-8

`%||%` <- function(x, y) if (is.null(x) || length(x) == 0) y else x
`%notin%` <- function(x, table) !(x %in% table)

as_chr <- function(x) trimws(as.character(x))
as_num <- function(x, default = NA_real_) {
  out <- suppressWarnings(as.numeric(x))
  out[!is.finite(out)] <- default
  out
}
safe_num <- function(x, default = 0) {
  if (is.null(x) || length(x) == 0) return(default)
  z <- suppressWarnings(as.numeric(x[[1]]))
  if (!is.finite(z)) default else z
}
safe_chr <- function(x, default = "") {
  if (is.null(x) || length(x) == 0 || is.na(x[[1]])) return(default)
  z <- trimws(as.character(x[[1]]))
  if (!nzchar(z)) default else z
}
clamp <- function(x, lo, hi) pmin(hi, pmax(lo, x))
make_key <- function(...) do.call(paste, c(list(...), sep = "|"))
safe_sum <- function(x) if (length(x) == 0) 0 else sum(as_num(x, 0), na.rm = TRUE)

require_columns <- function(df, sheet, columns) {
  missing <- setdiff(columns, names(df))
  if (length(missing) > 0) {
    stop("Sheet '", sheet, "' is missing column(s): ", paste(missing, collapse = ", "))
  }
  invisible(TRUE)
}

assert_unique <- function(df, sheet, columns) {
  key <- do.call(paste, c(df[columns], sep = "\r"))
  if (anyDuplicated(key)) {
    stop("Sheet '", sheet, "' contains duplicate key(s) in: ", paste(columns, collapse = ", "))
  }
  invisible(TRUE)
}

check_ids <- function(child, child_col, parent, parent_col, sheet) {
  missing <- setdiff(unique(child[[child_col]]), unique(parent[[parent_col]]))
  missing <- missing[!is.na(missing) & nzchar(missing)]
  if (length(missing) > 0) {
    stop("Sheet '", sheet, "' references unknown ", parent_col, ": ", paste(missing, collapse = ", "))
  }
  invisible(TRUE)
}

assert_nonnegative <- function(df, sheet, columns) {
  bad <- columns[vapply(columns, function(col) {
    x <- as_num(df[[col]], NA_real_)
    any(!is.finite(x) | x < -EPS)
  }, logical(1))]
  if (length(bad) > 0) {
    stop("Sheet '", sheet, "' requires finite, nonnegative values in: ", paste(bad, collapse = ", "))
  }
  invisible(TRUE)
}

assert_integer_like <- function(df, sheet, columns) {
  bad <- columns[vapply(columns, function(col) {
    x <- as_num(df[[col]], NA_real_)
    any(!is.finite(x) | abs(x - round(x)) > 1e-7)
  }, logical(1))]
  if (length(bad) > 0) {
    stop("Sheet '", sheet, "' requires integer planning values in: ", paste(bad, collapse = ", "))
  }
  invisible(TRUE)
}

settings_as_list <- function(settings) {
  ans <- as.list(settings$Value)
  names(ans) <- as_chr(settings$Parameter)
  ans
}
setting_num <- function(settings, key, default) safe_num(settings[[key]] %||% default, default)
setting_chr <- function(settings, key, default) safe_chr(settings[[key]] %||% default, default)

robust_integer <- function(nominal, deviation, gamma) {
  ceiling(as_num(nominal, 0) + gamma * as_num(deviation, 0) - EPS)
}
robust_scaled_integer <- function(nominal, deviation, gamma, multiplier = 1) {
  ceiling(
    pmax(0, as_num(multiplier, 1)) *
      (as_num(nominal, 0) + gamma * as_num(deviation, 0)) - EPS
  )
}
robust_continuous_capacity <- function(nominal, loss_fraction, gamma) {
  pmax(0, as_num(nominal, 0) * (1 - gamma * as_num(loss_fraction, 0)))
}
robust_integer_capacity <- function(nominal, loss_fraction, gamma) {
  pmax(0, floor(robust_continuous_capacity(nominal, loss_fraction, gamma) + EPS))
}

solution_scalar <- function(x, label = "solution") {
  value <- if (is.data.frame(x) && "value" %in% names(x)) {
    x$value[1]
  } else if (is.list(x) && !is.null(x$value)) {
    x$value[1]
  } else {
    x[1]
  }
  value <- safe_num(value, NA_real_)
  if (!is.finite(value)) stop("Invalid ", label, " returned by the solver.")
  value
}

# =============================================================================
# 1. Workbook schema and validation
# =============================================================================

PRAETOR_EMC_REQUIRED_SHEETS <- c(
  "Settings", "Criteria", "TransportationParts", "Items", "Requirements",
  "Routes", "Arcs", "NodeCapacities", "STUTypes", "RouteSTU",
  "Contractors", "ContractorOffers"
)
PRAETOR_EMC_OPTIONAL_SHEETS <- c(
  "SensitivityScenarios",
  "ExpectedMetrics", "ExpectedSchedule", "ExpectedSTUPlan",
  "ExpectedPayoff", "ExpectedWeights", "DataDictionary", "README", "CaseSummary"
)

read_sheet_df <- function(path, sheet) {
  readxl::read_excel(path, sheet = sheet, .name_repair = "unique") %>% as.data.frame()
}

read_praetor_emc_workbook <- function(path) {
  if (!file.exists(path)) stop("Input workbook not found: ", path)
  sheets <- readxl::excel_sheets(path)
  missing <- setdiff(PRAETOR_EMC_REQUIRED_SHEETS, sheets)
  if (length(missing) > 0) {
    stop("Missing required PRAETOR-EMC sheet(s): ", paste(missing, collapse = ", "))
  }

  d <- setNames(
    lapply(PRAETOR_EMC_REQUIRED_SHEETS, function(s) read_sheet_df(path, s)),
    PRAETOR_EMC_REQUIRED_SHEETS
  )
  for (s in intersect(PRAETOR_EMC_OPTIONAL_SHEETS, sheets)) d[[s]] <- read_sheet_df(path, s)

  require_columns(d$Settings, "Settings", c("Parameter", "Value"))
  require_columns(d$Criteria, "Criteria", c(
    "CriterionID", "CriterionName", "SubjectiveWeight", "AnchorPriority",
    "Active", "Unit", "Description"
  ))
  require_columns(d$TransportationParts, "TransportationParts", c(
    "PartID", "UnitID", "PartName", "HomeBase", "FinalDestination",
    "EarliestStart", "EarliestArrival", "LatestArrival", "HardLatest",
    "Priority", "HBLoadDays"
  ))
  require_columns(d$Items, "Items", c(
    "ItemType", "ItemID", "ItemName", "Unit", "UnitWeight", "UnitVolume"
  ))
  require_columns(d$Requirements, "Requirements", c(
    "PartID", "ItemType", "ItemID", "BaseRequirement", "DemandDeviation",
    "OrganicAvailable", "MinimumOrganicDeploy", "ShortagePenalty"
  ))
  require_columns(d$Routes, "Routes", c(
    "RouteID", "PartID", "RouteName", "POE", "POD", "Mode",
    "Arc1ID", "Arc2ID", "Arc3ID", "Phase1Days", "Phase1Deviation",
    "POEHandleDays", "Phase2Days", "Phase2Deviation", "PODHandleDays",
    "Phase3Days", "Phase3Deviation", "Phase1CostPerWeightDay",
    "Phase3CostPerWeightDay", "POEHandlingCostPerWeight",
    "PODHandlingCostPerWeight", "RouteFixedCost", "RouteRiskScore", "Active"
  ))
  require_columns(d$Arcs, "Arcs", c(
    "ArcID", "Phase", "FromNode", "ToNode", "Mode", "WeightCapacityPerDay",
    "STUCapacityPerDay", "CapacityLossFraction", "Active"
  ))
  require_columns(d$NodeCapacities, "NodeCapacities", c(
    "NodeID", "NodeType", "HandlingWeightPerDay", "STUSlots",
    "CapacityLossFraction", "Active"
  ))
  require_columns(d$STUTypes, "STUTypes", c(
    "STUID", "STUName", "Mode", "WeightCapacity", "VolumeCapacity",
    "MaxWeightUtilization", "MaxVolumeUtilization",
    "FixedCostPerMission", "CostPerTravelDay", "POEStagingCost",
    "PODStagingCost", "FleetAvailable", "MaxPerPart",
    "CapacityLossFraction", "Active"
  ))
  require_columns(d$RouteSTU, "RouteSTU", c("RouteID", "STUID", "Allowed"))
  require_columns(d$Contractors, "Contractors", c(
    "ContractorID", "ContractorName", "LocationType", "ServiceNode",
    "FixedActivationCost", "LeadTimeDays", "CapacityLossFraction",
    "ReliabilityScore", "SecurityRiskScore", "Active"
  ))
  require_columns(d$ContractorOffers, "ContractorOffers", c(
    "ContractorID", "ItemType", "ItemID", "UnitCost", "DeliveryCostPerUnit",
    "MaxQuantity", "MinOrderQuantity", "Active"
  ))

  if ("SensitivityScenarios" %in% names(d)) {
    require_columns(d$SensitivityScenarios, "SensitivityScenarios", c(
      "ScenarioID", "ScenarioName", "Active", "AnalysisMode",
      "GammaDemand", "GammaTime", "GammaCapacity", "ContractorShareLimit",
      "ItemWeightMultiplier", "ItemVolumeMultiplier", "TravelTimeMultiplier",
      "STUWeightCapacityMultiplier", "STUVolumeCapacityMultiplier",
      "COSTWeight", "READINESSWeight", "EXPOSUREWeight",
      "DEPENDENCEWeight", "LIFTWeight", "Note"
    ))
  }

  character_columns <- list(
    Settings = "Parameter",
    Criteria = c("CriterionID", "CriterionName", "Unit", "Description"),
    TransportationParts = c("PartID", "UnitID", "PartName", "HomeBase", "FinalDestination"),
    Items = c("ItemType", "ItemID", "ItemName", "Unit"),
    Requirements = c("PartID", "ItemType", "ItemID"),
    Routes = c("RouteID", "PartID", "RouteName", "POE", "POD", "Mode", "Arc1ID", "Arc2ID", "Arc3ID"),
    Arcs = c("ArcID", "FromNode", "ToNode", "Mode"),
    NodeCapacities = c("NodeID", "NodeType"),
    STUTypes = c("STUID", "STUName", "Mode"),
    RouteSTU = c("RouteID", "STUID"),
    Contractors = c("ContractorID", "ContractorName", "LocationType", "ServiceNode"),
    ContractorOffers = c("ContractorID", "ItemType", "ItemID")
  )
  if ("SensitivityScenarios" %in% names(d)) {
    character_columns$SensitivityScenarios <- c(
      "ScenarioID", "ScenarioName", "AnalysisMode", "Note"
    )
  }
  for (sheet in names(character_columns)) {
    for (col in character_columns[[sheet]]) d[[sheet]][[col]] <- as_chr(d[[sheet]][[col]])
  }

  d$Criteria$CriterionID <- toupper(d$Criteria$CriterionID)
  d$Items$ItemType <- tools::toTitleCase(tolower(d$Items$ItemType))
  d$Requirements$ItemType <- tools::toTitleCase(tolower(d$Requirements$ItemType))
  d$ContractorOffers$ItemType <- tools::toTitleCase(tolower(d$ContractorOffers$ItemType))
  d$Routes$Mode <- toupper(d$Routes$Mode)
  d$Arcs$Mode <- toupper(d$Arcs$Mode)
  d$STUTypes$Mode <- toupper(d$STUTypes$Mode)
  d$Contractors$LocationType <- toupper(d$Contractors$LocationType)
  d$NodeCapacities$NodeType <- toupper(d$NodeCapacities$NodeType)

  numeric_columns <- list(
    Criteria = c("SubjectiveWeight", "AnchorPriority", "Active"),
    TransportationParts = c("EarliestStart", "EarliestArrival", "LatestArrival", "HardLatest", "Priority", "HBLoadDays"),
    Items = c("UnitWeight", "UnitVolume"),
    Requirements = c("BaseRequirement", "DemandDeviation", "OrganicAvailable", "MinimumOrganicDeploy", "ShortagePenalty"),
    Routes = c("Phase1Days", "Phase1Deviation", "POEHandleDays", "Phase2Days", "Phase2Deviation", "PODHandleDays", "Phase3Days", "Phase3Deviation", "Phase1CostPerWeightDay", "Phase3CostPerWeightDay", "POEHandlingCostPerWeight", "PODHandlingCostPerWeight", "RouteFixedCost", "RouteRiskScore", "Active"),
    Arcs = c("Phase", "WeightCapacityPerDay", "STUCapacityPerDay", "CapacityLossFraction", "Active"),
    NodeCapacities = c("HandlingWeightPerDay", "STUSlots", "CapacityLossFraction", "Active"),
    STUTypes = c(
      "WeightCapacity", "VolumeCapacity", "MaxWeightUtilization",
      "MaxVolumeUtilization", "FixedCostPerMission", "CostPerTravelDay",
      "POEStagingCost", "PODStagingCost", "FleetAvailable", "MaxPerPart",
      "CapacityLossFraction", "Active"
    ),
    RouteSTU = "Allowed",
    Contractors = c("FixedActivationCost", "LeadTimeDays", "CapacityLossFraction", "ReliabilityScore", "SecurityRiskScore", "Active"),
    ContractorOffers = c("UnitCost", "DeliveryCostPerUnit", "MaxQuantity", "MinOrderQuantity", "Active")
  )
  for (sheet in names(numeric_columns)) {
    for (col in numeric_columns[[sheet]]) d[[sheet]][[col]] <- as_num(d[[sheet]][[col]])
    assert_nonnegative(d[[sheet]], sheet, numeric_columns[[sheet]])
  }

  integer_columns <- list(
    Criteria = c("AnchorPriority", "Active"),
    TransportationParts = c("EarliestStart", "EarliestArrival", "LatestArrival", "HardLatest", "Priority", "HBLoadDays"),
    Requirements = c("BaseRequirement", "DemandDeviation", "OrganicAvailable", "MinimumOrganicDeploy"),
    Routes = c("Phase1Days", "Phase1Deviation", "POEHandleDays", "Phase2Days", "Phase2Deviation", "PODHandleDays", "Phase3Days", "Phase3Deviation", "Active"),
    Arcs = c("Phase", "STUCapacityPerDay", "Active"),
    NodeCapacities = c("STUSlots", "Active"),
    STUTypes = c("FleetAvailable", "MaxPerPart", "Active"),
    RouteSTU = "Allowed",
    Contractors = c("LeadTimeDays", "Active"),
    ContractorOffers = c("MaxQuantity", "MinOrderQuantity", "Active")
  )
  for (sheet in names(integer_columns)) {
    assert_integer_like(d[[sheet]], sheet, integer_columns[[sheet]])
  }

  binary_columns <- list(
    Criteria = "Active", TransportationParts = "HardLatest", Routes = "Active",
    Arcs = "Active", NodeCapacities = "Active", STUTypes = "Active",
    RouteSTU = "Allowed", Contractors = "Active", ContractorOffers = "Active"
  )
  for (sheet in names(binary_columns)) {
    col <- binary_columns[[sheet]]
    if (any(d[[sheet]][[col]] %notin% c(0, 1))) {
      stop("Sheet '", sheet, "' requires 0/1 values in column ", col, ".")
    }
  }

  if ("SensitivityScenarios" %in% names(d)) {
    ss <- d$SensitivityScenarios
    numeric_sensitivity_columns <- c(
      "Active", "GammaDemand", "GammaTime", "GammaCapacity",
      "ContractorShareLimit", "ItemWeightMultiplier", "ItemVolumeMultiplier",
      "TravelTimeMultiplier", "STUWeightCapacityMultiplier",
      "STUVolumeCapacityMultiplier", "COSTWeight", "READINESSWeight",
      "EXPOSUREWeight", "DEPENDENCEWeight", "LIFTWeight"
    )
    for (col in numeric_sensitivity_columns) ss[[col]] <- as_num(ss[[col]])
    ss$AnalysisMode <- toupper(as_chr(ss$AnalysisMode))
    if (any(ss$Active %notin% c(0, 1))) {
      stop("SensitivityScenarios requires 0/1 values in Active.")
    }
    if (any(ss$AnalysisMode %notin% c("FULL", "FIXED_BASELINE"))) {
      stop("SensitivityScenarios AnalysisMode must be FULL or FIXED_BASELINE.")
    }
    for (col in c("GammaDemand", "GammaTime", "GammaCapacity")) {
      x <- ss[[col]]
      if (any(is.finite(x) & (x < 0 | x > 1))) {
        stop("SensitivityScenarios column ", col, " must be blank or lie in [0,1].")
      }
    }
    x <- ss$ContractorShareLimit
    if (any(is.finite(x) & (x <= 0 | x > 1))) {
      stop("SensitivityScenarios ContractorShareLimit must be blank or lie in (0,1].")
    }
    for (col in c(
      "ItemWeightMultiplier", "ItemVolumeMultiplier", "TravelTimeMultiplier",
      "STUWeightCapacityMultiplier", "STUVolumeCapacityMultiplier"
    )) {
      x <- ss[[col]]
      if (any(is.finite(x) & x <= 0)) {
        stop("SensitivityScenarios column ", col, " must be blank or positive.")
      }
    }
    doctrine_cols <- c(
      "COSTWeight", "READINESSWeight", "EXPOSUREWeight",
      "DEPENDENCEWeight", "LIFTWeight"
    )
    if (any(vapply(doctrine_cols, function(col) {
      x <- ss[[col]]
      any(is.finite(x) & x < 0)
    }, logical(1)))) {
      stop("SensitivityScenarios doctrine weights must be blank or nonnegative.")
    }
    d$SensitivityScenarios <- ss
  }

  assert_unique(d$Settings, "Settings", "Parameter")
  assert_unique(d$Criteria, "Criteria", "CriterionID")
  assert_unique(d$TransportationParts, "TransportationParts", "PartID")
  assert_unique(d$Items, "Items", c("ItemType", "ItemID"))
  assert_unique(d$Requirements, "Requirements", c("PartID", "ItemType", "ItemID"))
  assert_unique(d$Routes, "Routes", "RouteID")
  assert_unique(d$Arcs, "Arcs", "ArcID")
  assert_unique(d$NodeCapacities, "NodeCapacities", "NodeID")
  assert_unique(d$STUTypes, "STUTypes", "STUID")
  assert_unique(d$RouteSTU, "RouteSTU", c("RouteID", "STUID"))
  assert_unique(d$Contractors, "Contractors", "ContractorID")
  assert_unique(d$ContractorOffers, "ContractorOffers", c("ContractorID", "ItemType", "ItemID"))
  if ("SensitivityScenarios" %in% names(d)) {
    assert_unique(d$SensitivityScenarios, "SensitivityScenarios", "ScenarioID")
  }

  check_ids(d$Requirements, "PartID", d$TransportationParts, "PartID", "Requirements")
  check_ids(d$Routes, "PartID", d$TransportationParts, "PartID", "Routes")
  check_ids(d$RouteSTU, "RouteID", d$Routes, "RouteID", "RouteSTU")
  check_ids(d$RouteSTU, "STUID", d$STUTypes, "STUID", "RouteSTU")
  check_ids(d$ContractorOffers, "ContractorID", d$Contractors, "ContractorID", "ContractorOffers")

  item_keys <- make_key(d$Items$ItemType, d$Items$ItemID)
  if (any(make_key(d$Requirements$ItemType, d$Requirements$ItemID) %notin% item_keys)) {
    stop("Requirements references an item absent from Items.")
  }
  if (any(make_key(d$ContractorOffers$ItemType, d$ContractorOffers$ItemID) %notin% item_keys)) {
    stop("ContractorOffers references an item absent from Items.")
  }

  settings <- settings_as_list(d$Settings)
  for (key in c("GammaDemand", "GammaTime", "GammaCapacity")) {
    value <- setting_num(settings, key, 0)
    if (value < 0 || value > 1) stop(key, " must lie in [0,1].")
  }
  horizon <- setting_num(settings, "TimeHorizon", 0)
  if (horizon < 1 || abs(horizon - round(horizon)) > 1e-7) stop("TimeHorizon must be a positive integer.")
  share_limit <- setting_num(settings, "ContractorShareLimit", 1)
  if (share_limit <= 0 || share_limit > 1) stop("ContractorShareLimit must lie in (0,1].")
  if (setting_num(settings, "AllowShortage", 0) %notin% c(0, 1)) stop("AllowShortage must be 0 or 1.")
  if (setting_num(settings, "EntropyWeightFloor", 0.01) <= 0) stop("EntropyWeightFloor must be positive.")
  if (setting_num(settings, "AugmentationRho", 0.02) < 0) stop("AugmentationRho must be nonnegative.")
  if (setting_num(settings, "ReadinessMeanWeight", 0.25) < 0) stop("ReadinessMeanWeight must be nonnegative.")
  if (setting_num(settings, "AnchorRelativeTolerance", 1e-7) < 0) stop("AnchorRelativeTolerance must be nonnegative.")
  if (setting_num(settings, "AnchorAbsoluteTolerance", 1e-6) < 0) stop("AnchorAbsoluteTolerance must be nonnegative.")
  if (setting_num(settings, "AnchorMIPGap", 1e-7) < 0) stop("AnchorMIPGap must be nonnegative.")
  if (setting_num(settings, "AnchorTimeLimit", 20) < 1) stop("AnchorTimeLimit must be at least one second.")
  if (setting_num(settings, "AnchorRetryTimeLimit", 90) < 1) stop("AnchorRetryTimeLimit must be at least one second.")
  anchor_max_retries <- setting_num(settings, "AnchorMaxRetries", 1)
  if (anchor_max_retries < 0 || abs(anchor_max_retries - round(anchor_max_retries)) > 1e-7) {
    stop("AnchorMaxRetries must be a nonnegative integer.")
  }
  if (setting_num(settings, "RequireOptimalAnchors", 1) %notin% c(0, 1)) {
    stop("RequireOptimalAnchors must be 0 or 1.")
  }
  if (setting_num(settings, "SensitivityMaxScenarios", 12) < 1) stop("SensitivityMaxScenarios must be positive.")
  if (setting_num(settings, "BenchmarkChecksEnabled", 0) %notin% c(0, 1)) stop("BenchmarkChecksEnabled must be 0 or 1.")
  blend <- setting_num(settings, "ContractorSecurityBlend", 0.5)
  if (blend < 0 || blend > 1) stop("ContractorSecurityBlend must lie in [0,1].")

  if (any(d$Routes$RouteRiskScore > 1 + EPS)) stop("RouteRiskScore must lie in [0,1].")
  if (any(d$Contractors$ReliabilityScore > 1 + EPS)) stop("ReliabilityScore must lie in [0,1].")
  if (any(d$Contractors$SecurityRiskScore > 1 + EPS)) stop("SecurityRiskScore must lie in [0,1].")
  if (any(d$Contractors$LocationType %notin% c("HB", "AOO"))) stop("Contractor LocationType must be HB or AOO.")
  if (any(d$NodeCapacities$NodeType %notin% c("POE", "POD"))) stop("NodeType must be POE or POD.")
  if (any(d$TransportationParts$LatestArrival < d$TransportationParts$EarliestArrival)) stop("LatestArrival must not precede EarliestArrival.")
  if (any(d$ContractorOffers$MinOrderQuantity > d$ContractorOffers$MaxQuantity + EPS)) stop("MinOrderQuantity cannot exceed MaxQuantity.")
  if (any(d$STUTypes$MaxWeightUtilization <= 0 | d$STUTypes$MaxWeightUtilization > 1)) {
    stop("STUTypes MaxWeightUtilization must lie in (0,1].")
  }
  if (any(d$STUTypes$MaxVolumeUtilization <= 0 | d$STUTypes$MaxVolumeUtilization > 1)) {
    stop("STUTypes MaxVolumeUtilization must lie in (0,1].")
  }

  supported_criteria <- c("COST", "READINESS", "EXPOSURE", "DEPENDENCE", "LIFT")
  active_criteria <- d$Criteria$CriterionID[d$Criteria$Active > 0.5]
  unknown <- setdiff(active_criteria, supported_criteria)
  if (length(unknown) > 0) stop("Unsupported active criterion ID(s): ", paste(unknown, collapse = ", "))
  if (length(active_criteria) < 2) stop("At least two active criteria are required.")
  if (sum(d$Criteria$SubjectiveWeight[d$Criteria$Active > 0.5]) <= EPS) stop("Active subjective weights must sum to a positive value.")
  active_priority <- d$Criteria$AnchorPriority[d$Criteria$Active > 0.5]
  if (any(active_priority < 1) || anyDuplicated(active_priority)) {
    stop("Active Criteria AnchorPriority values must be unique positive integers.")
  }

  arc_phase <- setNames(d$Arcs$Phase, d$Arcs$ArcID)
  active_routes <- d$Routes[d$Routes$Active > 0.5, , drop = FALSE]
  for (i in seq_len(nrow(active_routes))) {
    r <- active_routes[i, ]
    if (!r$Arc1ID %in% names(arc_phase) || arc_phase[[r$Arc1ID]] != 1) stop("Route ", r$RouteID, " has an invalid Phase-1 arc.")
    if (!r$Arc2ID %in% names(arc_phase) || arc_phase[[r$Arc2ID]] != 2) stop("Route ", r$RouteID, " has an invalid Phase-2 arc.")
    if (!r$Arc3ID %in% names(arc_phase) || arc_phase[[r$Arc3ID]] != 3) stop("Route ", r$RouteID, " has an invalid Phase-3 arc.")
  }

  list(
    data = d,
    settings = settings,
    name = basename(path),
    path = normalizePath(path, mustWork = TRUE),
    fingerprint = unname(tools::md5sum(path))
  )
}

# =============================================================================
# 2. Robust deterministic equivalent and sparse maps
# =============================================================================

build_praetor_emc_data <- function(obj, overrides = list()) {
  d <- obj$data
  gamma_d <- clamp(safe_num(overrides$gamma_demand %||% setting_num(obj$settings, "GammaDemand", 0.4)), 0, 1)
  gamma_t <- clamp(safe_num(overrides$gamma_time %||% setting_num(obj$settings, "GammaTime", 0.35)), 0, 1)
  gamma_c <- clamp(safe_num(overrides$gamma_capacity %||% setting_num(obj$settings, "GammaCapacity", 0.3)), 0, 1)
  horizon <- as.integer(round(safe_num(overrides$time_horizon %||% setting_num(obj$settings, "TimeHorizon", 24))))
  share_limit <- clamp(safe_num(overrides$contractor_share %||% setting_num(obj$settings, "ContractorShareLimit", 0.65)), 0.001, 1)
  allow_shortage <- safe_num(overrides$allow_shortage %||% setting_num(obj$settings, "AllowShortage", 0)) > 0.5
  security_blend <- clamp(safe_num(overrides$security_blend %||% setting_num(obj$settings, "ContractorSecurityBlend", 0.55)), 0, 1)
  item_weight_multiplier <- max(EPS, safe_num(overrides$item_weight_multiplier %||% 1, 1))
  item_volume_multiplier <- max(EPS, safe_num(overrides$item_volume_multiplier %||% 1, 1))
  travel_time_multiplier <- max(EPS, safe_num(overrides$travel_time_multiplier %||% 1, 1))
  stu_weight_capacity_multiplier <- max(EPS, safe_num(overrides$stu_weight_capacity_multiplier %||% 1, 1))
  stu_volume_capacity_multiplier <- max(EPS, safe_num(overrides$stu_volume_capacity_multiplier %||% 1, 1))

  parts <- d$TransportationParts %>% mutate(PartIndex = row_number())
  items <- d$Items %>% mutate(
    BaseUnitWeight = UnitWeight,
    BaseUnitVolume = UnitVolume,
    UnitWeight = UnitWeight * item_weight_multiplier,
    UnitVolume = UnitVolume * item_volume_multiplier,
    ItemIndex = row_number()
  )
  req <- d$Requirements %>%
    left_join(items[, c("ItemType", "ItemID", "ItemName", "Unit", "UnitWeight", "UnitVolume", "ItemIndex")], by = c("ItemType", "ItemID")) %>%
    mutate(
      PartIndex = match(PartID, parts$PartID),
      ReqIndex = row_number(),
      RobustDemand = robust_integer(BaseRequirement, DemandDeviation, gamma_d)
    )
  if (any(req$MinimumOrganicDeploy > req$RobustDemand + EPS)) {
    stop("MinimumOrganicDeploy exceeds robust demand at the selected GammaDemand.")
  }

  routes <- d$Routes %>%
    filter(Active > 0.5) %>%
    mutate(
      RouteIndex = row_number(),
      D1 = robust_scaled_integer(Phase1Days, Phase1Deviation, gamma_t, travel_time_multiplier),
      D2 = robust_scaled_integer(Phase2Days, Phase2Deviation, gamma_t, travel_time_multiplier),
      D3 = robust_scaled_integer(Phase3Days, Phase3Deviation, gamma_t, travel_time_multiplier)
    )
  arcs <- d$Arcs %>%
    filter(Active > 0.5) %>%
    mutate(
      ArcIndex = row_number(),
      RobustWeightCapacity = robust_continuous_capacity(WeightCapacityPerDay, CapacityLossFraction, gamma_c),
      RobustSTUCapacity = robust_integer_capacity(STUCapacityPerDay, CapacityLossFraction, gamma_c)
    )
  nodes <- d$NodeCapacities %>%
    filter(Active > 0.5) %>%
    mutate(
      NodeIndex = row_number(),
      RobustHandlingWeight = robust_continuous_capacity(HandlingWeightPerDay, CapacityLossFraction, gamma_c),
      RobustSTUSlots = robust_integer_capacity(STUSlots, CapacityLossFraction, gamma_c)
    )
  stus <- d$STUTypes %>%
    filter(Active > 0.5) %>%
    mutate(
      STUIndex = row_number(),
      UnreservedRobustWeightCapacity = robust_continuous_capacity(
        WeightCapacity * stu_weight_capacity_multiplier,
        CapacityLossFraction, gamma_c
      ),
      UnreservedRobustVolumeCapacity = robust_continuous_capacity(
        VolumeCapacity * stu_volume_capacity_multiplier,
        CapacityLossFraction, gamma_c
      ),
      RobustWeightCapacity = UnreservedRobustWeightCapacity * MaxWeightUtilization,
      RobustVolumeCapacity = UnreservedRobustVolumeCapacity * MaxVolumeUtilization,
      RobustFleet = robust_integer_capacity(FleetAvailable, CapacityLossFraction, gamma_c)
    )
  contractors <- d$Contractors %>%
    filter(Active > 0.5) %>%
    mutate(
      VendorIndex = row_number(),
      EffectiveRisk = security_blend * SecurityRiskScore + (1 - security_blend) * (1 - ReliabilityScore)
    )
  offers <- d$ContractorOffers %>%
    filter(Active > 0.5) %>%
    inner_join(
      contractors[, c("ContractorID", "ContractorName", "LocationType", "ServiceNode", "FixedActivationCost", "LeadTimeDays", "CapacityLossFraction", "ReliabilityScore", "SecurityRiskScore", "EffectiveRisk", "VendorIndex")],
      by = "ContractorID"
    ) %>%
    mutate(
      OfferIndex = row_number(),
      RobustCapacity = robust_integer_capacity(MaxQuantity, CapacityLossFraction, gamma_c),
      DeliveredUnitCost = UnitCost + DeliveryCostPerUnit
    )

  candidates <- list()
  for (r in seq_len(nrow(routes))) {
    route <- routes[r, ]
    p <- match(route$PartID, parts$PartID)
    part <- parts[p, ]
    total <- part$HBLoadDays + route$D1 + route$POEHandleDays + route$D2 + route$PODHandleDays + route$D3
    last_start <- horizon - total
    if (last_start < part$EarliestStart) next
    for (start in seq(part$EarliestStart, last_start)) {
      hb_end <- start + part$HBLoadDays
      poe_arrival <- hb_end + route$D1
      strategic_start <- poe_arrival + route$POEHandleDays
      pod_arrival <- strategic_start + route$D2
      phase3_start <- pod_arrival + route$PODHandleDays
      fd_arrival <- phase3_start + route$D3
      if (fd_arrival + EPS < part$EarliestArrival) next
      if (part$HardLatest > 0.5 && fd_arrival > part$LatestArrival + EPS) next
      candidates[[length(candidates) + 1]] <- data.frame(
        CandidateID = length(candidates) + 1,
        PartIndex = p,
        PartID = part$PartID,
        RouteIndex = r,
        RouteID = route$RouteID,
        Start = start,
        HBEnd = hb_end,
        POEArrival = poe_arrival,
        StrategicStart = strategic_start,
        PODArrival = pod_arrival,
        Phase3Start = phase3_start,
        FDArrival = fd_arrival,
        D1 = route$D1,
        D2 = route$D2,
        D3 = route$D3,
        stringsAsFactors = FALSE
      )
    }
  }
  if (length(candidates) == 0) stop("No time-feasible route/start candidate exists.")
  candidates <- bind_rows(candidates)
  missing_parts <- setdiff(parts$PartID, candidates$PartID)
  if (length(missing_parts) > 0) stop("No candidate exists for part(s): ", paste(missing_parts, collapse = ", "))

  qmap <- merge(
    candidates[, c("CandidateID", "PartIndex", "PartID", "RouteIndex", "RouteID", "D1", "D3")],
    req,
    by = c("PartIndex", "PartID"),
    sort = FALSE
  )
  qmap <- qmap[order(qmap$CandidateID, qmap$ReqIndex), , drop = FALSE]
  qmap$QIndex <- seq_len(nrow(qmap))
  qmap <- qmap %>%
    left_join(routes[, c("RouteIndex", "Phase1CostPerWeightDay", "Phase3CostPerWeightDay", "POEHandlingCostPerWeight", "PODHandlingCostPerWeight")], by = "RouteIndex") %>%
    mutate(
      TransportUnitCost = UnitWeight * (
        Phase1CostPerWeightDay * D1 + Phase3CostPerWeightDay * D3 +
          POEHandlingCostPerWeight + PODHandlingCostPerWeight
      )
    )

  allowed <- d$RouteSTU %>% filter(Allowed > 0.5)
  stumap <- candidates[, c("CandidateID", "PartIndex", "PartID", "RouteIndex", "RouteID", "D2")] %>%
    inner_join(routes[, c("RouteIndex", "Mode")], by = "RouteIndex") %>%
    inner_join(allowed, by = "RouteID", relationship = "many-to-many") %>%
    inner_join(stus, by = "STUID") %>%
    filter(Mode.x == Mode.y) %>%
    mutate(
      STUMapIndex = row_number(),
      StrategicUnitCost = FixedCostPerMission + CostPerTravelDay * D2 + POEStagingCost + PODStagingCost
    )
  if (nrow(stumap) == 0) stop("No route has a compatible active STU type.")

  proc_rows <- list()
  req_key <- make_key(req$PartID, req$ItemType, req$ItemID)
  for (p in seq_len(nrow(parts))) {
    part <- parts[p, ]
    for (o in seq_len(nrow(offers))) {
      offer <- offers[o, ]
      service_ok <-
        (offer$LocationType == "HB" && offer$ServiceNode == part$HomeBase) ||
        (offer$LocationType == "AOO" && offer$ServiceNode == part$FinalDestination)
      if (!service_ok) next
      r <- match(make_key(part$PartID, offer$ItemType, offer$ItemID), req_key)
      if (is.na(r)) next
      proc_rows[[length(proc_rows) + 1]] <- data.frame(
        ProcIndex = length(proc_rows) + 1,
        PartIndex = p,
        PartID = part$PartID,
        ReqIndex = r,
        OfferIndex = o,
        VendorIndex = offer$VendorIndex,
        ContractorID = offer$ContractorID,
        ContractorName = offer$ContractorName,
        LocationType = offer$LocationType,
        ServiceNode = offer$ServiceNode,
        ItemType = offer$ItemType,
        ItemID = offer$ItemID,
        DeliveredUnitCost = offer$DeliveredUnitCost,
        RobustCapacity = offer$RobustCapacity,
        MinOrderQuantity = offer$MinOrderQuantity,
        LeadTimeDays = offer$LeadTimeDays,
        EffectiveRisk = offer$EffectiveRisk,
        stringsAsFactors = FALSE
      )
    }
  }
  if (length(proc_rows) == 0) stop("No contractor offer can serve any requirement.")
  procmap <- bind_rows(proc_rows)

  criteria <- d$Criteria %>% filter(Active > 0.5) %>% arrange(AnchorPriority)
  doctrine_override <- overrides$doctrine_weights %||% NULL
  if (!is.null(doctrine_override)) {
    doctrine_override <- as_num(doctrine_override, NA_real_)
    names(doctrine_override) <- names(overrides$doctrine_weights)
    matched <- doctrine_override[criteria$CriterionID]
    use <- is.finite(matched)
    criteria$SubjectiveWeight[use] <- matched[use]
  }
  if (any(criteria$SubjectiveWeight < 0) || sum(criteria$SubjectiveWeight) <= EPS) {
    stop("Active doctrine weights must be nonnegative and sum to a positive value.")
  }
  criteria$SubjectiveWeight <- criteria$SubjectiveWeight / sum(criteria$SubjectiveWeight)

  list(
    parts = parts, items = items, requirements = req, routes = routes,
    arcs = arcs, nodes = nodes, stus = stus, contractors = contractors,
    offers = offers, candidates = candidates, qmap = qmap, stumap = stumap,
    procmap = procmap, criteria = criteria,
    controls = list(
      GammaDemand = gamma_d,
      GammaTime = gamma_t,
      GammaCapacity = gamma_c,
      TimeHorizon = horizon,
      ContractorShareLimit = share_limit,
      AllowShortage = allow_shortage,
      ItemWeightMultiplier = item_weight_multiplier,
      ItemVolumeMultiplier = item_volume_multiplier,
      TravelTimeMultiplier = travel_time_multiplier,
      STUWeightCapacityMultiplier = stu_weight_capacity_multiplier,
      STUVolumeCapacityMultiplier = stu_volume_capacity_multiplier,
      EntropyWeightFloor = safe_num(overrides$entropy_floor %||% setting_num(obj$settings, "EntropyWeightFloor", 0.01)),
      AugmentationRho = safe_num(overrides$augmentation_rho %||% setting_num(obj$settings, "AugmentationRho", 0.02)),
      ReadinessMeanWeight = safe_num(overrides$readiness_mean_weight %||% setting_num(obj$settings, "ReadinessMeanWeight", 0.25)),
      ContractorSecurityBlend = security_blend,
      CalibrationTimeLimit = safe_num(overrides$calibration_time_limit %||% setting_num(obj$settings, "CalibrationTimeLimit", 20)),
      AnchorTimeLimit = safe_num(overrides$anchor_time_limit %||% setting_num(obj$settings, "AnchorTimeLimit", 20)),
      AnchorRetryTimeLimit = safe_num(overrides$anchor_retry_time_limit %||% setting_num(obj$settings, "AnchorRetryTimeLimit", 90)),
      AnchorMaxRetries = as.integer(round(safe_num(overrides$anchor_max_retries %||% setting_num(obj$settings, "AnchorMaxRetries", 1)))),
      RequireOptimalAnchors = safe_num(overrides$require_optimal_anchors %||% setting_num(obj$settings, "RequireOptimalAnchors", 1)) > 0.5,
      AnchorMIPGap = safe_num(overrides$anchor_mip_gap %||% setting_num(obj$settings, "AnchorMIPGap", 1e-7)),
      AnchorRelativeTolerance = safe_num(overrides$anchor_relative_tolerance %||% setting_num(obj$settings, "AnchorRelativeTolerance", 1e-7)),
      AnchorAbsoluteTolerance = safe_num(overrides$anchor_absolute_tolerance %||% setting_num(obj$settings, "AnchorAbsoluteTolerance", 1e-6)),
      SensitivityMaxScenarios = as.integer(round(setting_num(obj$settings, "SensitivityMaxScenarios", 12))),
      BenchmarkChecksEnabled = setting_num(obj$settings, "BenchmarkChecksEnabled", 0) > 0.5,
      SolverTimeLimit = safe_num(overrides$solver_time_limit %||% setting_num(obj$settings, "SolverTimeLimit", 60)),
      MIPGap = safe_num(overrides$mip_gap %||% setting_num(obj$settings, "MIPGap", 0.0001)),
      DoctrineWeights = paste(criteria$CriterionID, sprintf("%.10f", criteria$SubjectiveWeight), sep = "=", collapse = "; ")
    )
  )
}

# =============================================================================
# 3. Sparse robust MILP
# =============================================================================

new_sparse_accumulator <- function(n_variables) {
  e <- new.env(parent = emptyenv())
  e$n_variables <- as.integer(n_variables)
  e$cols <- list()
  e$values <- list()
  e$lhs <- list()
  e$rhs <- list()
  e$labels <- list()
  e
}

add_sparse_row <- function(acc, columns, coefficients, lhs = -Inf, rhs = Inf, label = "") {
  columns <- as.integer(columns)
  coefficients <- as.numeric(coefficients)
  if (length(columns) != length(coefficients)) stop("Sparse row length mismatch: ", label)
  if (length(columns) == 0) stop("Attempted to add an empty row: ", label)
  keep <- abs(coefficients) > EPS
  columns <- columns[keep]
  coefficients <- coefficients[keep]
  if (length(columns) == 0) stop("Sparse row contains only zero coefficients: ", label)
  if (anyDuplicated(columns)) {
    unique_columns <- unique(columns)
    coefficients <- vapply(unique_columns, function(j) sum(coefficients[columns == j]), numeric(1))
    columns <- unique_columns
    keep <- abs(coefficients) > EPS
    columns <- columns[keep]
    coefficients <- coefficients[keep]
  }
  k <- length(acc$cols) + 1L
  acc$cols[[k]] <- columns
  acc$values[[k]] <- coefficients
  acc$lhs[[k]] <- as.numeric(lhs)
  acc$rhs[[k]] <- as.numeric(rhs)
  acc$labels[[k]] <- as.character(label)
  invisible(k)
}

finalize_sparse_accumulator <- function(acc) {
  n_rows <- length(acc$cols)
  row_lengths <- lengths(acc$cols)
  A <- Matrix::sparseMatrix(
    i = rep.int(seq_len(n_rows), row_lengths),
    j = as.integer(unlist(acc$cols, use.names = FALSE)),
    x = as.numeric(unlist(acc$values, use.names = FALSE)),
    dims = c(n_rows, acc$n_variables)
  )
  list(
    A = methods::as(A, "CsparseMatrix"),
    lhs = as.numeric(unlist(acc$lhs, use.names = FALSE)),
    rhs = as.numeric(unlist(acc$rhs, use.names = FALSE)),
    labels = as.character(unlist(acc$labels, use.names = FALSE))
  )
}

build_praetor_emc_sparse_model <- function(b) {
  np <- nrow(b$parts)
  nr <- nrow(b$requirements)
  nc <- nrow(b$candidates)
  nq <- nrow(b$qmap)
  ns <- nrow(b$stumap)
  nz <- nrow(b$procmap)
  nv <- nrow(b$contractors)

  cursor <- 1L
  next_block <- function(n) {
    if (n <= 0) return(integer(0))
    ans <- seq.int(cursor, length.out = n)
    cursor <<- cursor + n
    ans
  }
  v <- list(
    y = next_block(nc),
    q = next_block(nq),
    nstu = next_block(ns),
    proc = next_block(nz),
    use = next_block(nz),
    active = next_block(nv),
    short = next_block(nr),
    arrival = next_block(np),
    ready = next_block(np),
    late = next_block(np),
    makespan = next_block(1L),
    dep = next_block(nr)
  )
  n_variables <- cursor - 1L
  lower <- rep(0, n_variables)
  upper <- rep(Inf, n_variables)
  types <- rep("C", n_variables)

  # dep is an integer epigraph of the maximum contractor allocation.
  # Tightness follows when reducing slack improves the optimized scalar objective.
  # Integer priorities give the scaled dependence objective an integer lattice.
  integer_blocks <- c(
    v$y, v$q, v$nstu, v$proc, v$use, v$active, v$short, v$dep
  )
  types[integer_blocks] <- "I"
  upper[c(v$y, v$use, v$active)] <- 1
  upper[v$q] <- b$requirements$RobustDemand[b$qmap$ReqIndex]
  upper[v$nstu] <- b$stumap$MaxPerPart
  upper[v$proc] <- b$procmap$RobustCapacity
  upper[v$short] <- if (isTRUE(b$controls$AllowShortage)) b$requirements$RobustDemand else 0
  upper[v$dep] <- pmax(
    0,
    floor(
      b$controls$ContractorShareLimit * b$requirements$RobustDemand + EPS
    )
  )

  rows <- new_sparse_accumulator(n_variables)

  for (p in seq_len(np)) {
    idx <- which(b$candidates$PartIndex == p)
    add_sparse_row(rows, v$y[idx], rep(1, length(idx)), 1, 1, paste0("one_schedule[", p, "]"))
  }

  for (z in seq_len(nq)) {
    demand <- b$requirements$RobustDemand[b$qmap$ReqIndex[z]]
    add_sparse_row(rows, c(v$q[z], v$y[b$qmap$CandidateID[z]]), c(1, -demand), rhs = 0, label = paste0("cargo_link[", z, "]"))
  }

  for (z in seq_len(nz)) {
    add_sparse_row(rows, c(v$proc[z], v$use[z]), c(1, -b$procmap$RobustCapacity[z]), rhs = 0, label = paste0("proc_cap[", z, "]"))
    add_sparse_row(rows, c(v$proc[z], v$use[z]), c(1, -b$procmap$MinOrderQuantity[z]), lhs = 0, label = paste0("proc_min[", z, "]"))
    add_sparse_row(rows, c(v$use[z], v$active[b$procmap$VendorIndex[z]]), c(1, -1), rhs = 0, label = paste0("vendor_use[", z, "]"))
  }
  for (o in unique(b$procmap$OfferIndex)) {
    idx <- which(b$procmap$OfferIndex == o)
    add_sparse_row(rows, v$proc[idx], rep(1, length(idx)), rhs = b$procmap$RobustCapacity[idx[1]], label = paste0("offer_capacity[", o, "]"))
  }
  for (vendor in seq_len(nv)) {
    idx <- which(b$procmap$VendorIndex == vendor)
    if (length(idx) > 0) {
      add_sparse_row(rows, c(v$active[vendor], v$use[idx]), c(1, rep(-1, length(idx))), rhs = 0, label = paste0("active_vendor[", vendor, "]"))
    } else {
      add_sparse_row(rows, v$active[vendor], 1, 0, 0, paste0("unused_vendor[", vendor, "]"))
    }
  }

  dependency_groups <- unique(b$procmap[, c("ReqIndex", "VendorIndex")])
  for (g in seq_len(nrow(dependency_groups))) {
    r <- dependency_groups$ReqIndex[g]
    vendor <- dependency_groups$VendorIndex[g]
    idx <- which(b$procmap$ReqIndex == r & b$procmap$VendorIndex == vendor)
    demand <- b$requirements$RobustDemand[r]
    add_sparse_row(
      rows, v$proc[idx], rep(1, length(idx)),
      rhs = b$controls$ContractorShareLimit * demand,
      label = paste0("hard_contractor_share[", r, ",", vendor, "]")
    )
    add_sparse_row(
      rows, c(v$proc[idx], v$dep[r]), c(rep(1, length(idx)), -1),
      rhs = 0,
      label = paste0("integer_max_contractor_quantity[", r, ",", vendor, "]")
    )
  }

  for (z in seq_len(nz)) {
    p <- b$procmap$PartIndex[z]
    if (b$procmap$LocationType[z] == "HB") {
      cidx <- which(b$candidates$PartIndex == p)
      add_sparse_row(
        rows, c(v$y[cidx], v$use[z]), c(b$candidates$Start[cidx], -b$procmap$LeadTimeDays[z]),
        lhs = 0, label = paste0("hb_lead[", z, "]")
      )
    } else {
      add_sparse_row(rows, c(v$ready[p], v$use[z]), c(1, -b$procmap$LeadTimeDays[z]), lhs = 0, label = paste0("aoo_lead[", z, "]"))
    }
  }

  for (r in seq_len(nr)) {
    qidx <- which(b$qmap$ReqIndex == r)
    aoo <- which(b$procmap$ReqIndex == r & b$procmap$LocationType == "AOO")
    hb <- which(b$procmap$ReqIndex == r & b$procmap$LocationType == "HB")
    add_sparse_row(
      rows, c(v$q[qidx], v$proc[aoo], v$short[r]),
      c(rep(1, length(qidx) + length(aoo)), 1),
      lhs = b$requirements$RobustDemand[r], rhs = b$requirements$RobustDemand[r],
      label = paste0("coverage[", r, "]")
    )
    add_sparse_row(
      rows, c(v$q[qidx], v$proc[hb]), c(rep(1, length(qidx)), rep(-1, length(hb))),
      rhs = b$requirements$OrganicAvailable[r], label = paste0("hb_availability[", r, "]")
    )
    add_sparse_row(rows, v$q[qidx], rep(1, length(qidx)), lhs = b$requirements$MinimumOrganicDeploy[r], label = paste0("minimum_deployed[", r, "]"))
  }

  for (p in seq_len(np)) {
    cidx <- which(b$candidates$PartIndex == p)
    add_sparse_row(rows, c(v$arrival[p], v$y[cidx]), c(1, -b$candidates$FDArrival[cidx]), 0, 0, paste0("arrival[", p, "]"))
    add_sparse_row(rows, c(v$ready[p], v$arrival[p]), c(1, -1), lhs = 0, label = paste0("readiness[", p, "]"))
    add_sparse_row(rows, v$arrival[p], 1, lhs = b$parts$EarliestArrival[p], label = paste0("earliest_arrival[", p, "]"))
    add_sparse_row(rows, c(v$late[p], v$ready[p]), c(1, -1), lhs = -b$parts$LatestArrival[p], label = paste0("lateness[", p, "]"))
    add_sparse_row(rows, c(v$makespan, v$ready[p]), c(1, -1), lhs = 0, label = paste0("makespan[", p, "]"))
    if (b$parts$HardLatest[p] > 0.5) {
      add_sparse_row(rows, v$ready[p], 1, rhs = b$parts$LatestArrival[p], label = paste0("hard_latest[", p, "]"))
    }
  }

  for (candidate in seq_len(nc)) {
    qidx <- which(b$qmap$CandidateID == candidate)
    sidx <- which(b$stumap$CandidateID == candidate)
    if (length(sidx) == 0) stop("Candidate ", candidate, " has no compatible strategic lift.")
    add_sparse_row(
      rows, c(v$q[qidx], v$nstu[sidx]),
      c(b$qmap$UnitWeight[qidx], -b$stumap$RobustWeightCapacity[sidx]),
      rhs = 0, label = paste0("lift_weight[", candidate, "]")
    )
    add_sparse_row(
      rows, c(v$q[qidx], v$nstu[sidx]),
      c(b$qmap$UnitVolume[qidx], -b$stumap$RobustVolumeCapacity[sidx]),
      rhs = 0, label = paste0("lift_volume[", candidate, "]")
    )
  }
  for (z in seq_len(ns)) {
    add_sparse_row(rows, c(v$nstu[z], v$y[b$stumap$CandidateID[z]]), c(1, -b$stumap$MaxPerPart[z]), rhs = 0, label = paste0("stu_link[", z, "]"))
  }

  q_candidate <- b$qmap$CandidateID
  q_route <- b$qmap$RouteIndex
  q_hb_end <- b$candidates$HBEnd[q_candidate]
  q_poe_arrival <- b$candidates$POEArrival[q_candidate]
  q_strategic_start <- b$candidates$StrategicStart[q_candidate]
  q_pod_arrival <- b$candidates$PODArrival[q_candidate]
  q_phase3_start <- b$candidates$Phase3Start[q_candidate]
  q_fd_arrival <- b$candidates$FDArrival[q_candidate]
  q_arc1 <- b$routes$Arc1ID[q_route]
  q_arc3 <- b$routes$Arc3ID[q_route]
  q_poe <- b$routes$POE[q_route]
  q_pod <- b$routes$POD[q_route]

  s_candidate <- b$stumap$CandidateID
  s_route <- b$stumap$RouteIndex
  s_poe_arrival <- b$candidates$POEArrival[s_candidate]
  s_strategic_start <- b$candidates$StrategicStart[s_candidate]
  s_pod_arrival <- b$candidates$PODArrival[s_candidate]
  s_phase3_start <- b$candidates$Phase3Start[s_candidate]
  s_arc2 <- b$routes$Arc2ID[s_route]
  s_poe <- b$routes$POE[s_route]
  s_pod <- b$routes$POD[s_route]

  for (j in seq_len(nrow(b$stus))) {
    for (day in 0:(b$controls$TimeHorizon - 1)) {
      idx <- which(b$stumap$STUIndex == j & s_strategic_start <= day & day < s_pod_arrival)
      if (length(idx) > 0) {
        add_sparse_row(rows, v$nstu[idx], rep(1, length(idx)), rhs = b$stus$RobustFleet[j], label = paste0("fleet[", j, ",", day, "]"))
      }
    }
  }

  for (a in seq_len(nrow(b$arcs))) {
    arc <- b$arcs[a, ]
    for (day in 0:(b$controls$TimeHorizon - 1)) {
      if (arc$Phase == 1) {
        idx <- which(q_arc1 == arc$ArcID & q_hb_end <= day & day < q_poe_arrival)
        if (length(idx) > 0) {
          add_sparse_row(rows, v$q[idx], b$qmap$UnitWeight[idx] / b$candidates$D1[q_candidate[idx]], rhs = arc$RobustWeightCapacity, label = paste0("arc1[", a, ",", day, "]"))
        }
      } else if (arc$Phase == 3) {
        idx <- which(q_arc3 == arc$ArcID & q_phase3_start <= day & day < q_fd_arrival)
        if (length(idx) > 0) {
          add_sparse_row(rows, v$q[idx], b$qmap$UnitWeight[idx] / b$candidates$D3[q_candidate[idx]], rhs = arc$RobustWeightCapacity, label = paste0("arc3[", a, ",", day, "]"))
        }
      } else {
        idx <- which(s_arc2 == arc$ArcID & s_strategic_start <= day & day < s_pod_arrival)
        if (length(idx) > 0) {
          add_sparse_row(rows, v$nstu[idx], rep(1, length(idx)), rhs = arc$RobustSTUCapacity, label = paste0("arc2[", a, ",", day, "]"))
        }
      }
    }
  }

  for (n in seq_len(nrow(b$nodes))) {
    node <- b$nodes[n, ]
    for (day in 0:(b$controls$TimeHorizon - 1)) {
      if (node$NodeType == "POE") {
        qidx <- which(q_poe == node$NodeID & q_poe_arrival <= day & day < q_strategic_start)
        sidx <- which(s_poe == node$NodeID & s_poe_arrival <= day & day < s_strategic_start)
        coefficients <- if (length(qidx) > 0) b$qmap$UnitWeight[qidx] / b$routes$POEHandleDays[q_route[qidx]] else numeric(0)
      } else {
        qidx <- which(q_pod == node$NodeID & q_pod_arrival <= day & day < q_phase3_start)
        sidx <- which(s_pod == node$NodeID & s_pod_arrival <= day & day < s_phase3_start)
        coefficients <- if (length(qidx) > 0) b$qmap$UnitWeight[qidx] / b$routes$PODHandleDays[q_route[qidx]] else numeric(0)
      }
      if (length(qidx) > 0) add_sparse_row(rows, v$q[qidx], coefficients, rhs = node$RobustHandlingWeight, label = paste0("node_weight[", n, ",", day, "]"))
      if (length(sidx) > 0) add_sparse_row(rows, v$nstu[sidx], rep(1, length(sidx)), rhs = node$RobustSTUSlots, label = paste0("node_stu[", n, ",", day, "]"))
    }
  }

  sparse_rows <- finalize_sparse_accumulator(rows)
  list(
    lower = lower,
    upper = upper,
    types = types,
    A = sparse_rows$A,
    lhs = sparse_rows$lhs,
    rhs = sparse_rows$rhs,
    row_labels = sparse_rows$labels,
    variables = v,
    dimensions = c(
      Variables = n_variables,
      Constraints = nrow(sparse_rows$A),
      Nonzeros = Matrix::nnzero(sparse_rows$A)
    )
  )
}

# =============================================================================
# 4. Entropy-calibrated multicriteria solve
# =============================================================================

build_criterion_vectors <- function(b, model) {
  n <- length(model$lower)
  v <- model$variables
  vectors <- list()

  cost <- rep(0, n)
  cost[v$y] <- b$routes$RouteFixedCost[b$candidates$RouteIndex]
  cost[v$q] <- b$qmap$TransportUnitCost
  cost[v$nstu] <- b$stumap$StrategicUnitCost
  cost[v$proc] <- b$procmap$DeliveredUnitCost
  cost[v$active] <- b$contractors$FixedActivationCost
  cost[v$short] <- b$requirements$ShortagePenalty
  vectors$COST <- cost

  readiness <- rep(0, n)
  readiness[v$makespan] <- 1
  priority <- as_num(b$parts$Priority, 1)
  readiness[v$ready] <- b$controls$ReadinessMeanWeight * priority / sum(priority)
  vectors$READINESS <- readiness

  exposure <- rep(0, n)
  exposure[v$y] <-
    b$parts$Priority[b$candidates$PartIndex] *
    b$routes$RouteRiskScore[b$candidates$RouteIndex] /
    sum(b$parts$Priority)
  exposure[v$proc] <- vapply(seq_len(nrow(b$procmap)), function(z) {
    p <- b$procmap$PartIndex[z]
    r <- b$procmap$ReqIndex[z]
    b$parts$Priority[p] * b$procmap$EffectiveRisk[z] /
      max(1, b$requirements$RobustDemand[r]) / sum(b$parts$Priority)
  }, numeric(1))
  vectors$EXPOSURE <- exposure

  dependence <- rep(0, n)
  requirement_priority <- b$parts$Priority[b$requirements$PartIndex]
  weighted_robust_demand <- sum(
    requirement_priority * b$requirements$RobustDemand
  )
  # Let m_r be the integer maximum quantity awarded to any one contractor for
  # requirement r. Then delta_r = m_r / d_r and the original criterion
  # sum(pi_p d_r delta_r) / sum(pi_p d_r) is exactly
  # sum(pi_p m_r) / sum(pi_p d_r).
  dependence[v$dep] <- requirement_priority / weighted_robust_demand
  vectors$DEPENDENCE <- dependence

  lift <- rep(0, n)
  lift[v$nstu] <- b$stumap$D2
  vectors$LIFT <- lift

  vectors[b$criteria$CriterionID]
}

validate_sparse_incumbent <- function(solved, model, tolerance = 1e-6) {
  x <- as.numeric(solved$primal_solution)
  if (length(x) != length(model$lower) || any(!is.finite(x))) {
    return(list(Valid = FALSE, MaxBoundViolation = Inf, MaxIntegerViolation = Inf, MaxRowViolation = Inf))
  }
  bound_violation <- max(c(0, model$lower - x, x - model$upper), na.rm = TRUE)
  integer_idx <- which(model$types == "I")
  integer_violation <- if (length(integer_idx) > 0) max(abs(x[integer_idx] - round(x[integer_idx]))) else 0
  activity <- as.numeric(model$A %*% x)
  row_violation <- max(c(0, model$lhs - activity, activity - model$rhs), na.rm = TRUE)
  list(
    Valid = is.finite(safe_num(solved$objective_value, NA_real_)) &&
      bound_violation <= tolerance && integer_violation <= tolerance && row_violation <= tolerance,
    MaxBoundViolation = bound_violation,
    MaxIntegerViolation = integer_violation,
    MaxRowViolation = row_violation
  )
}

integer_gcd <- function(a, b) {
  a <- abs(as.integer(round(a)))
  b <- abs(as.integer(round(b)))
  while (b != 0L) {
    temporary <- b
    b <- a %% b
    a <- temporary
  }
  a
}

vector_gcd <- function(values) {
  values <- abs(as.integer(round(values)))
  values <- values[values > 0L]
  if (length(values) == 0) return(1L)
  Reduce(integer_gcd, values)
}

anchor_objective_profile <- function(criterion_id, vector, b, model) {
  if (identical(criterion_id, "DEPENDENCE")) {
    priority <- as.integer(round(
      b$parts$Priority[b$requirements$PartIndex]
    ))
    divisor <- vector_gcd(priority)
    objective <- rep(0, length(model$lower))
    objective[model$variables$dep] <- priority / divisor
    denominator <- sum(
      priority * as.integer(round(b$requirements$RobustDemand))
    )
    return(list(
      Objective = objective,
      ObjectiveStep = 1,
      OriginalUnitsPerSolverUnit = divisor / denominator,
      Profile = "INTEGER_DEPENDENCE_LATTICE"
    ))
  }

  scale <- max(1, max(abs(vector)))
  list(
    Objective = vector / scale,
    ObjectiveStep = NA_real_,
    OriginalUnitsPerSolverUnit = scale,
    Profile = "CONTINUOUS_OR_MIXED"
  )
}

solve_highs_sparse <- function(
    model, objective, time_limit, mip_gap, warm_start = NULL,
    mip_abs_gap = 1e-6, objective_step = NA_real_) {
  control <- highs::highs_control(
    threads = 1L,
    time_limit = clamp(time_limit, 1, 86400),
    log_to_console = FALSE,
    presolve = "on",
    mip_rel_gap = clamp(mip_gap, 0, 0.5),
    mip_abs_gap = max(0, safe_num(mip_abs_gap, 1e-6)),
    mip_feasibility_tolerance = 1e-7,
    random_seed = 0L,
    output_flag = FALSE
  )
  if (is.null(warm_start) || length(warm_start) != length(objective)) warm_start <- NULL
  started <- unname(proc.time()[["elapsed"]])
  solved <- highs::highs_solve(
    L = as.numeric(objective),
    lower = model$lower,
    upper = model$upper,
    A = model$A,
    lhs = model$lhs,
    rhs = model$rhs,
    types = model$types,
    maximum = FALSE,
    start = warm_start,
    control = control
  )
  seconds <- unname(proc.time()[["elapsed"]]) - started
  audit <- validate_sparse_incumbent(solved, model)
  message_text <- safe_chr(solved$status_message, "Unknown")
  solver_optimal <- grepl("optimal", tolower(message_text), fixed = TRUE)
  objective_value_solver <- safe_num(solved$objective_value, NA_real_)
  dual_bound <- safe_num(solved$info$mip_dual_bound, NA_real_)
  absolute_gap <- if (
    is.finite(objective_value_solver) && is.finite(dual_bound)
  ) {
    max(0, objective_value_solver - dual_bound)
  } else {
    NA_real_
  }

  lattice_distance <- if (
    is.finite(objective_step) && objective_step > 0 &&
      is.finite(objective_value_solver)
  ) {
    abs(
      objective_value_solver -
        round(objective_value_solver / objective_step) * objective_step
    )
  } else {
    NA_real_
  }
  lattice_certified <- isTRUE(audit$Valid) &&
    is.finite(objective_step) && objective_step > 0 &&
    is.finite(absolute_gap) &&
    is.finite(lattice_distance) &&
    lattice_distance <= 1e-6 * max(1, objective_step) &&
    absolute_gap < objective_step - 1e-7 * max(1, objective_step)

  proof <- if (solver_optimal && audit$Valid) {
    "HIGHS_OPTIMAL"
  } else if (lattice_certified) {
    "DISCRETE_OBJECTIVE_BOUND"
  } else if (audit$Valid) {
    "FEASIBLE_INCUMBENT_ONLY"
  } else {
    "NO_VALID_INCUMBENT"
  }

  quality <- if (
    (solver_optimal || lattice_certified) && audit$Valid
  ) {
    "OPTIMAL"
  } else if (audit$Valid) {
    "FEASIBLE_LIMIT"
  } else {
    "NO_SOLUTION"
  }
  if (quality == "NO_SOLUTION") {
    stop("HiGHS did not return a feasible solution. Status: ", message_text)
  }
  list(
    solved = solved,
    x = as.numeric(solved$primal_solution),
    quality = quality,
    proof = proof,
    solver_optimal = solver_optimal,
    lattice_certified = lattice_certified,
    objective_step = objective_step,
    seconds = seconds,
    audit = audit,
    objective = objective_value_solver,
    dual_bound = dual_bound,
    absolute_gap = absolute_gap,
    gap = safe_num(solved$info$mip_gap, ifelse(solver_optimal, 0, NA_real_)),
    nodes = safe_num(solved$info$mip_node_count, NA_real_)
  )
}

entropy_weights_from_payoff <- function(payoff, floor_value) {
  m <- nrow(payoff)
  ideal <- apply(payoff, 2, min)
  nadir <- apply(payoff, 2, max)
  range <- nadir - ideal
  loss <- matrix(0, nrow = nrow(payoff), ncol = ncol(payoff), dimnames = dimnames(payoff))
  for (j in seq_len(ncol(payoff))) {
    if (range[j] > EPS) loss[, j] <- (payoff[, j] - ideal[j]) / range[j]
  }
  divergence <- rep(0, ncol(payoff))
  entropy <- rep(1, ncol(payoff))
  if (m > 1) {
    for (j in seq_len(ncol(payoff))) {
      if (range[j] <= EPS) next
      column <- loss[, j] + 1e-12
      p <- column / sum(column)
      entropy[j] <- -sum(p * log(p)) / log(m)
      divergence[j] <- max(0, 1 - entropy[j])
    }
  }
  weight <- (divergence + floor_value) / sum(divergence + floor_value)
  list(
    Ideal = ideal,
    Nadir = nadir,
    Range = range,
    Loss = loss,
    Entropy = entropy,
    Divergence = divergence,
    Weight = weight
  )
}

augment_tchebycheff_model <- function(model, vectors, ideal, range, weights, rho) {
  n <- length(model$lower)
  eta <- n + 1L
  A_aug <- cbind(model$A, Matrix::Matrix(0, nrow = nrow(model$A), ncol = 1, sparse = TRUE))
  lhs <- model$lhs
  rhs <- model$rhs

  for (j in seq_along(vectors)) {
    if (range[j] <= EPS) next
    nz <- which(abs(vectors[[j]]) > EPS)
    cols <- c(nz, eta)
    coeff <- c(weights[j] * vectors[[j]][nz] / range[j], -1)
    row <- Matrix::sparseMatrix(i = rep(1, length(cols)), j = cols, x = coeff, dims = c(1, n + 1))
    A_aug <- rbind(A_aug, row)
    lhs <- c(lhs, -Inf)
    rhs <- c(rhs, weights[j] * ideal[j] / range[j])
  }

  objective <- rep(0, n + 1)
  objective[eta] <- 1
  for (j in seq_along(vectors)) {
    if (range[j] > EPS) objective[seq_len(n)] <- objective[seq_len(n)] + rho * weights[j] * vectors[[j]] / range[j]
  }

  list(
    model = list(
      lower = c(model$lower, 0),
      upper = c(model$upper, Inf),
      types = c(model$types, "C"),
      A = methods::as(A_aug, "CsparseMatrix"),
      lhs = lhs,
      rhs = rhs,
      variables = model$variables,
      dimensions = c(
        Variables = n + 1,
        Constraints = nrow(A_aug),
        Nonzeros = Matrix::nnzero(A_aug)
      )
    ),
    objective = objective,
    eta_index = eta
  )
}

objective_value <- function(vector, x) {
  sum(as.numeric(vector) * as.numeric(x))
}

anchor_tolerance <- function(value, controls) {
  max(
    controls$AnchorAbsoluteTolerance,
    controls$AnchorRelativeTolerance * max(1, abs(value))
  )
}

append_objective_upper_bound <- function(model, vector, bound, label) {
  nz <- which(abs(vector) > EPS)
  if (length(nz) == 0) return(model)
  row <- Matrix::sparseMatrix(
    i = rep(1L, length(nz)),
    j = nz,
    x = as.numeric(vector[nz]),
    dims = c(1L, length(model$lower))
  )
  model$A <- methods::as(rbind(model$A, row), "CsparseMatrix")
  model$lhs <- c(model$lhs, -Inf)
  model$rhs <- c(model$rhs, as.numeric(bound))
  model$row_labels <- c(model$row_labels %||% character(nrow(model$A) - 1L), label)
  model$dimensions <- c(
    Variables = length(model$lower),
    Constraints = nrow(model$A),
    Nonzeros = Matrix::nnzero(model$A)
  )
  model
}

canonical_anchor_objective <- function(model) {
  n <- length(model$lower)
  finite_upper <- ifelse(is.finite(model$upper) & model$upper > EPS, model$upper, 1)
  # Positive tie-break coefficients fixed by variable order and upper bounds.
  # Previously evaluated criteria remain within their numerical freeze bounds.
  # A single linear tie-break does not guarantee a unique decision vector.
  (seq_len(n) / (n + 1)) / finite_upper
}


solve_anchor_stage <- function(
    model, objective, b, warm_start = NULL, stage_label = "ANCHOR_STAGE",
    objective_step = NA_real_, objective_profile = "CONTINUOUS_OR_MIXED") {
  limits <- c(b$controls$AnchorTimeLimit)
  if (b$controls$AnchorMaxRetries > 0) {
    limits <- c(
      limits,
      rep(b$controls$AnchorRetryTimeLimit, b$controls$AnchorMaxRetries)
    )
  }

  attempts <- list()
  warm <- warm_start

  for (attempt_index in seq_along(limits)) {
    discrete_abs_gap <- if (
      is.finite(objective_step) && objective_step > 0
    ) {
      0.49 * objective_step
    } else {
      1e-6
    }
    ans <- solve_highs_sparse(
      model,
      objective,
      time_limit = limits[[attempt_index]],
      mip_gap = ifelse(is.finite(objective_step), 0, b$controls$AnchorMIPGap),
      warm_start = warm,
      mip_abs_gap = discrete_abs_gap,
      objective_step = objective_step
    )
    ans$attempt_index <- attempt_index
    ans$attempt_time_limit <- limits[[attempt_index]]
    attempts[[attempt_index]] <- ans

    if (identical(ans$quality, "OPTIMAL")) break
    warm <- ans$x
  }

  final <- attempts[[length(attempts)]]
  final$attempts <- attempts
  final$attempt_count <- length(attempts)
  final$retry_used <- length(attempts) > 1
  final$stage_label <- stage_label
  final$objective_profile <- objective_profile
  final$seconds <- sum(vapply(attempts, function(z) z$seconds, numeric(1)))

  if (
    isTRUE(b$controls$RequireOptimalAnchors) &&
      !identical(final$quality, "OPTIMAL")
  ) {
    stop(
      "Payoff-anchor stage '", stage_label,
      "' was not proven OPTIMAL after ", length(attempts),
      " attempt(s). Last status: ", final$quality,
      "; proof: ", final$proof,
      "; last MIP gap: ", format(final$gap, scientific = TRUE),
      "; absolute gap: ", format(final$absolute_gap, scientific = TRUE),
      ". Increase AnchorRetryTimeLimit or review the model diagnostics."
    )
  }

  final
}

solve_refined_payoff_anchor <- function(
    b, model, vectors, criterion_ids, primary_id, ideal_solutions) {
  priority_order <- b$criteria$CriterionID[order(b$criteria$AnchorPriority)]
  secondary_ids <- priority_order[priority_order != primary_id]

  primary_solution <- ideal_solutions[[primary_id]]
  primary_value <- objective_value(vectors[[primary_id]], primary_solution$x)
  refined_model <- append_objective_upper_bound(
    model,
    vectors[[primary_id]],
    primary_value + anchor_tolerance(primary_value, b$controls),
    paste0("anchor_primary[", primary_id, "]")
  )

  stage_solutions <- list(PRIMARY = primary_solution)
  stage_values <- setNames(primary_value, primary_id)
  warm <- primary_solution$x

  for (secondary_id in secondary_ids) {
    profile <- anchor_objective_profile(
      secondary_id, vectors[[secondary_id]], b, refined_model
    )
    stage <- solve_anchor_stage(
      refined_model,
      profile$Objective,
      b = b,
      warm_start = warm,
      stage_label = paste0(primary_id, "::", secondary_id),
      objective_step = profile$ObjectiveStep,
      objective_profile = profile$Profile
    )
    value <- objective_value(vectors[[secondary_id]], stage$x)
    refined_model <- append_objective_upper_bound(
      refined_model,
      vectors[[secondary_id]],
      value + anchor_tolerance(value, b$controls),
      paste0("anchor_secondary[", primary_id, ",", secondary_id, "]")
    )
    stage_solutions[[secondary_id]] <- stage
    stage_values[[secondary_id]] <- value
    warm <- stage$x
  }

  canonical <- solve_anchor_stage(
    refined_model,
    canonical_anchor_objective(refined_model),
    b = b,
    warm_start = warm,
    stage_label = paste0(primary_id, "::CANONICAL"),
    objective_step = NA_real_,
    objective_profile = "CANONICAL_TIE_BREAK"
  )

  all_stages <- c(stage_solutions, list(CANONICAL = canonical))
  canonical$stages <- all_stages
  canonical$stage_values <- stage_values
  canonical$primary_id <- primary_id
  canonical$secondary_order <- secondary_ids
  canonical$seconds <- sum(vapply(all_stages, function(z) z$seconds, numeric(1)))
  canonical$quality <- if (
    all(vapply(all_stages, function(z) identical(z$quality, "OPTIMAL"), logical(1)))
  ) "OPTIMAL" else "FEASIBLE_LIMIT"
  canonical$refined_model <- refined_model
  canonical
}

solve_praetor_emc <- function(obj, overrides = list()) {
  total_started <- unname(proc.time()[["elapsed"]])
  build_started <- total_started
  b <- build_praetor_emc_data(obj, overrides)
  model <- build_praetor_emc_sparse_model(b)
  build_seconds <- unname(proc.time()[["elapsed"]]) - build_started
  vectors <- build_criterion_vectors(b, model)
  criterion_ids <- names(vectors)

  # Stage A: strict, independent ideal solves. No cross-criterion warm starts.
  ideal_solutions <- list()
  for (id in criterion_ids) {
    profile <- anchor_objective_profile(id, vectors[[id]], b, model)
    ideal_solutions[[id]] <- solve_anchor_stage(
      model,
      profile$Objective,
      b = b,
      warm_start = NULL,
      stage_label = paste0(id, "::PRIMARY"),
      objective_step = profile$ObjectiveStep,
      objective_profile = profile$Profile
    )
  }

  # Stage B: each primary optimum is refined lexicographically over every
  # remaining criterion, then canonically tie-broken. The final anchor is
  # tolerance-refined; exact Pareto efficiency is not certified by finite freezes.
  calibration <- list()
  payoff <- matrix(
    NA_real_,
    nrow = length(criterion_ids),
    ncol = length(criterion_ids),
    dimnames = list(criterion_ids, criterion_ids)
  )
  for (i in seq_along(criterion_ids)) {
    id <- criterion_ids[[i]]
    anchor <- solve_refined_payoff_anchor(
      b, model, vectors, criterion_ids, id, ideal_solutions
    )
    calibration[[id]] <- anchor
    payoff[i, ] <- vapply(
      criterion_ids,
      function(j) objective_value(vectors[[j]], anchor$x),
      numeric(1)
    )
  }

  ew <- entropy_weights_from_payoff(payoff, b$controls$EntropyWeightFloor)
  subjective <- b$criteria$SubjectiveWeight[match(criterion_ids, b$criteria$CriterionID)]
  subjective <- subjective / sum(subjective)
  integrated <- ew$Weight * subjective
  integrated <- integrated / sum(integrated)
  names(subjective) <- names(integrated) <- names(ew$Weight) <- criterion_ids

  augmented <- augment_tchebycheff_model(
    model, vectors,
    ideal = ew$Ideal,
    range = ew$Range,
    weights = integrated,
    rho = b$controls$AugmentationRho
  )
  final_warm <- calibration[[criterion_ids[[1]]]]$x
  final <- solve_highs_sparse(
    augmented$model,
    augmented$objective,
    time_limit = b$controls$SolverTimeLimit,
    mip_gap = b$controls$MIPGap,
    warm_start = c(final_warm, 0)
  )

  x <- final$x[seq_len(length(model$lower))]
  performance <- vapply(
    criterion_ids,
    function(id) objective_value(vectors[[id]], x),
    numeric(1)
  )
  regret <- ifelse(ew$Range > EPS, (performance - ew$Ideal) / ew$Range, 0)
  total_seconds <- unname(proc.time()[["elapsed"]]) - total_started

  list(
    build = b,
    base_model = model,
    augmented_model = augmented$model,
    vectors = vectors,
    criterion_ids = criterion_ids,
    payoff = payoff,
    ideal_solutions = ideal_solutions,
    calibration = calibration,
    anchor_method = "DETERMINISTIC_LEXICOGRAPHIC_PARETO",
    entropy = ew,
    subjective_weights = subjective,
    integrated_weights = integrated,
    performance = performance,
    regret = regret,
    final = final,
    x = x,
    eta = final$x[augmented$eta_index],
    timing = list(BuildSeconds = build_seconds, TotalSeconds = total_seconds)
  )
}

solve_praetor_emc_fixed_calibration <- function(obj, baseline_solution, overrides = list()) {
  total_started <- unname(proc.time()[["elapsed"]])
  build_started <- total_started
  b <- build_praetor_emc_data(obj, overrides)
  model <- build_praetor_emc_sparse_model(b)
  build_seconds <- unname(proc.time()[["elapsed"]]) - build_started
  vectors <- build_criterion_vectors(b, model)
  criterion_ids <- names(vectors)

  if (!identical(criterion_ids, baseline_solution$criterion_ids)) {
    stop("FIXED_BASELINE sensitivity requires the same active criteria as the baseline.")
  }

  ew <- baseline_solution$entropy
  subjective <- b$criteria$SubjectiveWeight[match(criterion_ids, b$criteria$CriterionID)]
  subjective <- subjective / sum(subjective)
  integrated <- ew$Weight * subjective
  integrated <- integrated / sum(integrated)
  names(subjective) <- names(integrated) <- criterion_ids

  augmented <- augment_tchebycheff_model(
    model, vectors,
    ideal = ew$Ideal,
    range = ew$Range,
    weights = integrated,
    rho = b$controls$AugmentationRho
  )
  warm <- baseline_solution$x
  if (length(warm) != length(model$lower)) warm <- NULL
  final <- solve_highs_sparse(
    augmented$model,
    augmented$objective,
    time_limit = b$controls$SolverTimeLimit,
    mip_gap = b$controls$MIPGap,
    warm_start = if (is.null(warm)) NULL else c(warm, 0)
  )

  x <- final$x[seq_len(length(model$lower))]
  performance <- vapply(
    criterion_ids,
    function(id) objective_value(vectors[[id]], x),
    numeric(1)
  )
  regret <- ifelse(ew$Range > EPS, (performance - ew$Ideal) / ew$Range, 0)
  total_seconds <- unname(proc.time()[["elapsed"]]) - total_started

  list(
    build = b,
    base_model = model,
    augmented_model = augmented$model,
    vectors = vectors,
    criterion_ids = criterion_ids,
    payoff = baseline_solution$payoff,
    ideal_solutions = baseline_solution$ideal_solutions,
    calibration = baseline_solution$calibration,
    anchor_method = "FIXED_BASELINE_CALIBRATION",
    entropy = ew,
    subjective_weights = subjective,
    integrated_weights = integrated,
    performance = performance,
    regret = regret,
    final = final,
    x = x,
    eta = final$x[augmented$eta_index],
    timing = list(BuildSeconds = build_seconds, TotalSeconds = total_seconds)
  )
}

scenario_value <- function(row, column, default = NA_real_) {
  if (!column %in% names(row)) return(default)
  value <- safe_num(row[[column]], default)
  value
}

scenario_overrides <- function(row, criterion_ids) {
  doctrine_map <- c(
    COST = "COSTWeight",
    READINESS = "READINESSWeight",
    EXPOSURE = "EXPOSUREWeight",
    DEPENDENCE = "DEPENDENCEWeight",
    LIFT = "LIFTWeight"
  )
  doctrine <- setNames(rep(NA_real_, length(criterion_ids)), criterion_ids)
  for (id in criterion_ids) {
    col <- doctrine_map[[id]]
    if (!is.null(col) && col %in% names(row)) doctrine[[id]] <- scenario_value(row, col)
  }

  out <- list(
    gamma_demand = scenario_value(row, "GammaDemand"),
    gamma_time = scenario_value(row, "GammaTime"),
    gamma_capacity = scenario_value(row, "GammaCapacity"),
    contractor_share = scenario_value(row, "ContractorShareLimit"),
    item_weight_multiplier = scenario_value(row, "ItemWeightMultiplier", 1),
    item_volume_multiplier = scenario_value(row, "ItemVolumeMultiplier", 1),
    travel_time_multiplier = scenario_value(row, "TravelTimeMultiplier", 1),
    stu_weight_capacity_multiplier = scenario_value(row, "STUWeightCapacityMultiplier", 1),
    stu_volume_capacity_multiplier = scenario_value(row, "STUVolumeCapacityMultiplier", 1),
    doctrine_weights = doctrine
  )
  out <- out[!vapply(out, function(z) {
    if (is.null(z)) return(TRUE)
    if (length(z) == 1) return(!is.finite(z))
    all(!is.finite(z))
  }, logical(1))]
  out
}

generate_oat_scenarios <- function(parameter, minimum, maximum, points, baseline_weights) {
  points <- max(2L, as.integer(round(points)))
  values <- seq(minimum, maximum, length.out = points)
  rows <- lapply(seq_along(values), function(i) {
    row <- data.frame(
      ScenarioID = sprintf("OAT-%02d", i),
      ScenarioName = paste(parameter, sprintf("%.4g", values[[i]])),
      Active = 1,
      AnalysisMode = "FULL",
      GammaDemand = NA_real_, GammaTime = NA_real_, GammaCapacity = NA_real_,
      ContractorShareLimit = NA_real_,
      ItemWeightMultiplier = 1, ItemVolumeMultiplier = 1,
      TravelTimeMultiplier = 1,
      STUWeightCapacityMultiplier = 1, STUVolumeCapacityMultiplier = 1,
      COSTWeight = baseline_weights[["COST"]],
      READINESSWeight = baseline_weights[["READINESS"]],
      EXPOSUREWeight = baseline_weights[["EXPOSURE"]],
      DEPENDENCEWeight = baseline_weights[["DEPENDENCE"]],
      LIFTWeight = baseline_weights[["LIFT"]],
      Note = "Interactive one-at-a-time sensitivity scenario",
      stringsAsFactors = FALSE
    )
    if (parameter %in% names(row)) {
      row[[parameter]] <- values[[i]]
    } else if (parameter %in% c(
      "COSTWeight", "READINESSWeight", "EXPOSUREWeight",
      "DEPENDENCEWeight", "LIFTWeight"
    )) {
      row[[parameter]] <- values[[i]]
    } else {
      stop("Unsupported OAT sensitivity parameter: ", parameter)
    }
    row
  })
  bind_rows(rows)
}

run_praetor_emc_sensitivity <- function(
    obj, baseline_solution, scenario_table,
    default_mode = "FULL", progress_callback = NULL) {
  if (is.null(scenario_table) || nrow(scenario_table) == 0) {
    stop("No sensitivity scenarios were selected.")
  }

  max_scenarios <- baseline_solution$build$controls$SensitivityMaxScenarios
  if (nrow(scenario_table) > max_scenarios) {
    stop(
      "Selected sensitivity scenarios exceed SensitivityMaxScenarios=",
      max_scenarios, "."
    )
  }

  criterion_ids <- baseline_solution$criterion_ids
  summaries <- list()
  routes <- list()
  weights <- list()
  criteria <- list()
  errors <- list()
  results <- list()

  for (i in seq_len(nrow(scenario_table))) {
    row <- scenario_table[i, , drop = FALSE]
    scenario_id <- safe_chr(row$ScenarioID, paste0("S", i))
    scenario_name <- safe_chr(row$ScenarioName, scenario_id)
    mode <- toupper(safe_chr(row$AnalysisMode, default_mode))
    if (!mode %in% c("FULL", "FIXED_BASELINE")) mode <- default_mode

    if (is.function(progress_callback)) {
      progress_callback(i, nrow(scenario_table), scenario_name)
    }

    overrides <- scenario_overrides(row, criterion_ids)
    solved <- tryCatch({
      if (mode == "FIXED_BASELINE") {
        solve_praetor_emc_fixed_calibration(obj, baseline_solution, overrides)
      } else {
        solve_praetor_emc(obj, overrides)
      }
    }, error = function(e) e)

    if (inherits(solved, "error")) {
      errors[[length(errors) + 1]] <- data.frame(
        ScenarioID = scenario_id,
        ScenarioName = scenario_name,
        AnalysisMode = mode,
        Error = conditionMessage(solved),
        stringsAsFactors = FALSE
      )
      next
    }

    result <- tryCatch(
      assemble_praetor_emc_result(solved, obj),
      error = function(e) e
    )
    if (inherits(result, "error")) {
      errors[[length(errors) + 1]] <- data.frame(
        ScenarioID = scenario_id,
        ScenarioName = scenario_name,
        AnalysisMode = mode,
        Error = conditionMessage(result),
        stringsAsFactors = FALSE
      )
      next
    }

    max_weight_util <- if (nrow(result$lift_audit) > 0) {
      max(result$lift_audit$WeightUtilization, na.rm = TRUE)
    } else NA_real_
    max_volume_util <- if (nrow(result$lift_audit) > 0) {
      max(result$lift_audit$VolumeUtilization, na.rm = TRUE)
    } else NA_real_
    route_signature <- paste(
      result$schedule$PartID,
      result$schedule$RouteID,
      sep = "=", collapse = "; "
    )

    summaries[[length(summaries) + 1]] <- data.frame(
      ScenarioID = scenario_id,
      ScenarioName = scenario_name,
      AnalysisMode = mode,
      SolverQuality = result$solver$Quality,
      EconomicCost = result$metrics[["EconomicCost"]],
      ForceReadiness = result$metrics[["ForceReadiness"]],
      OperationalExposure = result$metrics[["OperationalExposure"]],
      ContractorDependence = result$metrics[["ContractorDependence"]],
      LiftBurden = result$metrics[["LiftBurden"]],
      Makespan = result$metrics[["Makespan"]],
      AchievementEta = result$metrics[["AchievementEta"]],
      ActiveContractors = result$metrics[["ActiveContractors"]],
      TotalSTUs = result$metrics[["TotalSTUs"]],
      TotalShortage = result$metrics[["TotalShortage"]],
      MaxWeightUtilization = max_weight_util,
      MaxVolumeUtilization = max_volume_util,
      HardChecksPassed = result$verification_summary$HardPass,
      HardChecksApplicable = result$verification_summary$HardTotal,
      TotalSeconds = result$solver$TotalSeconds,
      RouteSignature = route_signature,
      stringsAsFactors = FALSE
    )

    routes[[length(routes) + 1]] <- result$schedule %>%
      transmute(
        ScenarioID = scenario_id,
        ScenarioName = scenario_name,
        PartID, RouteID, Mode, Start, FDArrival, Readiness, STUAllocation
      )

    weights[[length(weights) + 1]] <- result$criterion_performance %>%
      transmute(
        ScenarioID = scenario_id,
        ScenarioName = scenario_name,
        CriterionID, CriterionName,
        EntropyWeight, SubjectiveWeight, IntegratedWeight
      )

    criteria[[length(criteria) + 1]] <- result$criterion_performance %>%
      transmute(
        ScenarioID = scenario_id,
        ScenarioName = scenario_name,
        CriterionID, FinalValue, Ideal, Nadir,
        NormalizedRegret, WeightedRegret
      )

    results[[scenario_id]] <- result
  }

  summary_df <- bind_rows(summaries)
  if (nrow(summary_df) > 0) {
    baseline <- summary_df[1, , drop = FALSE]
    for (metric in c(
      "EconomicCost", "ForceReadiness", "OperationalExposure",
      "ContractorDependence", "LiftBurden", "Makespan", "AchievementEta"
    )) {
      denom <- max(EPS, abs(baseline[[metric]][1]))
      summary_df[[paste0(metric, "PctChange")]] <-
        100 * (summary_df[[metric]] - baseline[[metric]][1]) / denom
    }
    summary_df$RouteStability <- vapply(
      summary_df$RouteSignature,
      function(signature) {
        base_parts <- strsplit(baseline$RouteSignature[1], "; ", fixed = TRUE)[[1]]
        current <- strsplit(signature, "; ", fixed = TRUE)[[1]]
        mean(base_parts %in% current)
      },
      numeric(1)
    )
  }

  list(
    summary = summary_df,
    routes = bind_rows(routes),
    weights = bind_rows(weights),
    criteria = bind_rows(criteria),
    errors = bind_rows(errors),
    results = results,
    generated_at = Sys.time()
  )
}

# =============================================================================
# 5. Result reconstruction and audits
# =============================================================================

clean_solution <- function(x) {
  x[abs(x) < 1e-7] <- 0
  integer_like <- abs(x - round(x)) < 1e-6
  x[integer_like] <- round(x[integer_like])
  x
}

capacity_audit_from_solution <- function(b, cargo, stu_plan) {
  if (nrow(cargo) == 0) return(data.frame())
  cand_weight <- cargo %>% group_by(CandidateID) %>% summarise(CargoWeight = sum(Weight), .groups = "drop")
  stu_by_candidate <- stu_plan %>% group_by(CandidateID, STUIndex, STUID) %>% summarise(Quantity = sum(Quantity), .groups = "drop")
  rows <- list()
  add_row <- function(type, asset, day, used, capacity) {
    rows[[length(rows) + 1]] <<- data.frame(
      CapacityType = type, Asset = asset, Day = day, Used = used,
      Capacity = capacity, Slack = capacity - used,
      Status = ifelse(used <= capacity + 1e-6, "PASS", "CHECK"),
      stringsAsFactors = FALSE
    )
  }

  for (a in seq_len(nrow(b$arcs))) {
    arc <- b$arcs[a, ]
    for (day in 0:(b$controls$TimeHorizon - 1)) {
      if (arc$Phase %in% c(1, 3)) {
        used <- 0
        for (i in seq_len(nrow(cand_weight))) {
          c <- cand_weight$CandidateID[i]
          route <- b$routes[b$candidates$RouteIndex[c], ]
          relevant <-
            (arc$Phase == 1 && route$Arc1ID == arc$ArcID && b$candidates$HBEnd[c] <= day && day < b$candidates$POEArrival[c]) ||
            (arc$Phase == 3 && route$Arc3ID == arc$ArcID && b$candidates$Phase3Start[c] <= day && day < b$candidates$FDArrival[c])
          if (relevant) used <- used + cand_weight$CargoWeight[i] / ifelse(arc$Phase == 1, b$candidates$D1[c], b$candidates$D3[c])
        }
        if (used > EPS) add_row("Arc weight", arc$ArcID, day, used, arc$RobustWeightCapacity)
      } else {
        used <- 0
        for (i in seq_len(nrow(stu_by_candidate))) {
          c <- stu_by_candidate$CandidateID[i]
          route <- b$routes[b$candidates$RouteIndex[c], ]
          if (route$Arc2ID == arc$ArcID && b$candidates$StrategicStart[c] <= day && day < b$candidates$PODArrival[c]) {
            used <- used + stu_by_candidate$Quantity[i]
          }
        }
        if (used > EPS) add_row("Strategic arc STUs", arc$ArcID, day, used, arc$RobustSTUCapacity)
      }
    }
  }

  for (n in seq_len(nrow(b$nodes))) {
    node <- b$nodes[n, ]
    for (day in 0:(b$controls$TimeHorizon - 1)) {
      used_weight <- 0
      for (i in seq_len(nrow(cand_weight))) {
        c <- cand_weight$CandidateID[i]
        route <- b$routes[b$candidates$RouteIndex[c], ]
        if (node$NodeType == "POE") {
          relevant <- route$POE == node$NodeID && b$candidates$POEArrival[c] <= day && day < b$candidates$StrategicStart[c]
          duration <- route$POEHandleDays
        } else {
          relevant <- route$POD == node$NodeID && b$candidates$PODArrival[c] <= day && day < b$candidates$Phase3Start[c]
          duration <- route$PODHandleDays
        }
        if (relevant) used_weight <- used_weight + cand_weight$CargoWeight[i] / duration
      }
      if (used_weight > EPS) add_row("Node handling weight", node$NodeID, day, used_weight, node$RobustHandlingWeight)

      used_stu <- 0
      for (i in seq_len(nrow(stu_by_candidate))) {
        c <- stu_by_candidate$CandidateID[i]
        route <- b$routes[b$candidates$RouteIndex[c], ]
        relevant <-
          (node$NodeType == "POE" && route$POE == node$NodeID && b$candidates$POEArrival[c] <= day && day < b$candidates$StrategicStart[c]) ||
          (node$NodeType == "POD" && route$POD == node$NodeID && b$candidates$PODArrival[c] <= day && day < b$candidates$Phase3Start[c])
        if (relevant) used_stu <- used_stu + stu_by_candidate$Quantity[i]
      }
      if (used_stu > EPS) add_row("Node STU slots", node$NodeID, day, used_stu, node$RobustSTUSlots)
    }
  }

  for (j in seq_len(nrow(b$stus))) {
    for (day in 0:(b$controls$TimeHorizon - 1)) {
      subset <- stu_by_candidate[stu_by_candidate$STUIndex == j, , drop = FALSE]
      used <- 0
      if (nrow(subset) > 0) {
        for (i in seq_len(nrow(subset))) {
          c <- subset$CandidateID[i]
          if (b$candidates$StrategicStart[c] <= day && day < b$candidates$PODArrival[c]) used <- used + subset$Quantity[i]
        }
      }
      if (used > EPS) add_row("Fleet availability", b$stus$STUID[j], day, used, b$stus$RobustFleet[j])
    }
  }
  bind_rows(rows)
}

build_gantt_data <- function(schedule) {
  rows <- list()
  add_phase <- function(part, part_name, phase, start, end, order) {
    rows[[length(rows) + 1]] <<- data.frame(
      PartID = part, PartName = part_name, Phase = phase,
      Start = start, End = end, PhaseOrder = order,
      stringsAsFactors = FALSE
    )
  }
  for (i in seq_len(nrow(schedule))) {
    r <- schedule[i, ]
    add_phase(r$PartID, r$PartName, "HB loading", r$Start, r$HBEnd, 1)
    add_phase(r$PartID, r$PartName, "Phase 1 | HB to POE", r$HBEnd, r$POEArrival, 2)
    add_phase(r$PartID, r$PartName, "POE handling", r$POEArrival, r$StrategicStart, 3)
    add_phase(r$PartID, r$PartName, "Phase 2 | Strategic lift", r$StrategicStart, r$PODArrival, 4)
    add_phase(r$PartID, r$PartName, "POD handling", r$PODArrival, r$Phase3Start, 5)
    add_phase(r$PartID, r$PartName, "Phase 3 | POD to FD", r$Phase3Start, r$FDArrival, 6)
  }
  bind_rows(rows)
}

contractor_entropy_table <- function(b, procurement, dep_quantity_values) {
  base <- b$requirements %>%
    select(ReqIndex, PartID, ItemType, ItemID, RobustDemand) %>%
    mutate(
      ModelMaxContractorQuantity = dep_quantity_values,
      ModelMaxShare = ifelse(
        RobustDemand > 0,
        ModelMaxContractorQuantity / RobustDemand,
        0
      )
    )
  if (nrow(procurement) == 0) {
    return(base %>% mutate(
      ContractorQuantity = 0, ActiveContractors = 0, ShannonEntropy = NA_real_,
      NormalizedEntropy = NA_real_, EffectiveContractors = NA_real_,
      ContractorCoverageShare = 0
    ))
  }
  grouped <- procurement %>%
    group_by(ReqIndex, ContractorID) %>%
    summarise(Quantity = sum(Quantity), .groups = "drop")
  rows <- lapply(seq_len(nrow(base)), function(i) {
    r <- base$ReqIndex[i]
    sub <- grouped[grouped$ReqIndex == r & grouped$Quantity > EPS, , drop = FALSE]
    total <- safe_sum(sub$Quantity)
    if (nrow(sub) == 0 || total <= EPS) {
      h <- hn <- neff <- NA_real_
    } else {
      share <- sub$Quantity / total
      h <- -sum(share * log(share))
      hn <- if (nrow(sub) > 1) h / log(nrow(sub)) else 0
      neff <- exp(h)
    }
    data.frame(
      ReqIndex = r,
      ContractorQuantity = total,
      ActiveContractors = nrow(sub),
      ShannonEntropy = h,
      NormalizedEntropy = hn,
      EffectiveContractors = neff,
      ContractorCoverageShare = ifelse(base$RobustDemand[i] > 0, total / base$RobustDemand[i], 0),
      stringsAsFactors = FALSE
    )
  }) %>% bind_rows()
  base %>% left_join(rows, by = "ReqIndex")
}


verification_summary <- function(verification) {
  hard <- verification %>%
    filter(Severity == "HARD", Status %in% c("PASS", "CHECK"))
  list(
    HardTotal = nrow(hard),
    HardPass = sum(hard$Status == "PASS"),
    HardCheck = sum(hard$Status == "CHECK"),
    Skipped = sum(verification$Status == "SKIP"),
    Informational = sum(verification$Severity == "INFORMATIONAL"),
    OK = nrow(hard) > 0 && all(hard$Status == "PASS")
  )
}

build_benchmark_profile <- function(obj, b) {
  reference_values <- c(
    GammaDemand = setting_num(obj$settings, "GammaDemand", NA_real_),
    GammaTime = setting_num(obj$settings, "GammaTime", NA_real_),
    GammaCapacity = setting_num(obj$settings, "GammaCapacity", NA_real_),
    ContractorShareLimit = setting_num(obj$settings, "ContractorShareLimit", NA_real_),
    AllowShortage = setting_num(obj$settings, "AllowShortage", NA_real_),
    EntropyWeightFloor = setting_num(obj$settings, "EntropyWeightFloor", NA_real_),
    AugmentationRho = setting_num(obj$settings, "AugmentationRho", NA_real_),
    ReadinessMeanWeight = setting_num(obj$settings, "ReadinessMeanWeight", NA_real_),
    ContractorSecurityBlend = setting_num(obj$settings, "ContractorSecurityBlend", NA_real_)
  )
  current_values <- c(
    GammaDemand = b$controls$GammaDemand,
    GammaTime = b$controls$GammaTime,
    GammaCapacity = b$controls$GammaCapacity,
    ContractorShareLimit = b$controls$ContractorShareLimit,
    AllowShortage = as.numeric(isTRUE(b$controls$AllowShortage)),
    EntropyWeightFloor = b$controls$EntropyWeightFloor,
    AugmentationRho = b$controls$AugmentationRho,
    ReadinessMeanWeight = b$controls$ReadinessMeanWeight,
    ContractorSecurityBlend = b$controls$ContractorSecurityBlend
  )
  tolerances <- c(
    GammaDemand = 1e-10,
    GammaTime = 1e-10,
    GammaCapacity = 1e-10,
    ContractorShareLimit = 1e-10,
    AllowShortage = 0,
    EntropyWeightFloor = 1e-12,
    AugmentationRho = 1e-12,
    ReadinessMeanWeight = 1e-12,
    ContractorSecurityBlend = 1e-12
  )
  profile <- data.frame(
    Parameter = names(reference_values),
    ReferenceValue = as.numeric(reference_values),
    CurrentValue = as.numeric(current_values[names(reference_values)]),
    Tolerance = as.numeric(tolerances[names(reference_values)]),
    stringsAsFactors = FALSE
  )
  profile$Deviation <- profile$CurrentValue - profile$ReferenceValue
  profile$Status <- ifelse(
    is.finite(profile$ReferenceValue) & is.finite(profile$CurrentValue) &
      abs(profile$Deviation) <= profile$Tolerance,
    "PASS", "CHECK"
  )
  profile
}

assemble_praetor_emc_result <- function(solution, obj) {
  b <- solution$build
  x <- clean_solution(solution$x)
  v <- solution$base_model$variables

  selected_ids <- which(x[v$y] > 0.5)
  schedule <- b$candidates[selected_ids, , drop = FALSE] %>%
    left_join(b$parts[, c("PartIndex", "UnitID", "PartName", "HomeBase", "FinalDestination", "EarliestArrival", "LatestArrival", "Priority")], by = "PartIndex") %>%
    left_join(b$routes[, c("RouteIndex", "RouteName", "POE", "POD", "Mode", "Arc1ID", "Arc2ID", "Arc3ID", "RouteRiskScore")], by = "RouteIndex") %>%
    arrange(PartID)

  q_values <- x[v$q]
  q_positive <- which(q_values > EPS)
  if (length(q_positive) > 0) {
    cargo <- b$qmap[q_positive, c(
      "QIndex", "CandidateID", "PartIndex", "PartID", "RouteIndex", "RouteID",
      "ReqIndex", "ItemType", "ItemID", "ItemName", "Unit", "UnitWeight", "UnitVolume"
    )]
    cargo$Quantity <- round(q_values[q_positive])
    cargo$Weight <- cargo$Quantity * cargo$UnitWeight
    cargo$Volume <- cargo$Quantity * cargo$UnitVolume
  } else cargo <- data.frame()

  stu_values <- x[v$nstu]
  stu_positive <- which(stu_values > EPS)
  if (length(stu_positive) > 0) {
    stu_plan <- b$stumap[stu_positive, c(
      "STUMapIndex", "CandidateID", "PartIndex", "PartID", "RouteIndex", "RouteID",
      "STUIndex", "STUID", "STUName", "Mode.y", "D2",
      "MaxWeightUtilization", "MaxVolumeUtilization",
      "UnreservedRobustWeightCapacity", "UnreservedRobustVolumeCapacity",
      "RobustWeightCapacity", "RobustVolumeCapacity", "StrategicUnitCost"
    )]
    names(stu_plan)[names(stu_plan) == "Mode.y"] <- "Mode"
    stu_plan$Quantity <- round(stu_values[stu_positive])
    stu_plan$STUDays <- stu_plan$Quantity * stu_plan$D2
    stu_plan$LiftWeightCapacity <- stu_plan$Quantity * stu_plan$RobustWeightCapacity
    stu_plan$LiftVolumeCapacity <- stu_plan$Quantity * stu_plan$RobustVolumeCapacity
    stu_plan$Cost <- stu_plan$Quantity * stu_plan$StrategicUnitCost
  } else stu_plan <- data.frame()

  proc_values <- x[v$proc]
  proc_positive <- which(proc_values > EPS)
  if (length(proc_positive) > 0) {
    procurement <- b$procmap[proc_positive, c(
      "ProcIndex", "PartIndex", "PartID", "ReqIndex", "OfferIndex", "VendorIndex",
      "ContractorID", "ContractorName", "LocationType", "ServiceNode",
      "ItemType", "ItemID", "DeliveredUnitCost", "RobustCapacity",
      "LeadTimeDays", "EffectiveRisk"
    )]
    procurement$Quantity <- round(proc_values[proc_positive])
    procurement$VariableCost <- procurement$Quantity * procurement$DeliveredUnitCost
  } else procurement <- data.frame()

  active_contractors <- b$contractors[which(x[v$active] > 0.5), , drop = FALSE]
  shortage <- b$requirements[, c("ReqIndex", "PartID", "ItemType", "ItemID")] %>%
    mutate(Shortage = round(x[v$short]))

  schedule$Readiness <- schedule$FDArrival
  for (i in seq_len(nrow(schedule))) {
    if (nrow(procurement) > 0) {
      leads <- procurement$LeadTimeDays[
        procurement$PartID == schedule$PartID[i] & procurement$LocationType == "AOO"
      ]
      if (length(leads) > 0) schedule$Readiness[i] <- max(schedule$FDArrival[i], leads)
    }
  }
  schedule$LateDays <- pmax(0, schedule$Readiness - schedule$LatestArrival)

  cargo_summary <- if (nrow(cargo) > 0) {
    cargo %>% group_by(PartID) %>% summarise(
      TransportedQuantity = sum(Quantity),
      TransportedWeight = sum(Weight),
      TransportedVolume = sum(Volume),
      .groups = "drop"
    )
  } else data.frame(PartID = character(), TransportedQuantity = numeric(), TransportedWeight = numeric(), TransportedVolume = numeric())
  stu_summary <- if (nrow(stu_plan) > 0) {
    stu_plan %>% group_by(PartID) %>% summarise(
      STUAllocation = paste0(STUID, " x ", Quantity, collapse = "; "),
      STUCount = sum(Quantity), .groups = "drop"
    )
  } else data.frame(PartID = character(), STUAllocation = character(), STUCount = numeric())
  schedule <- schedule %>%
    left_join(cargo_summary, by = "PartID") %>%
    left_join(stu_summary, by = "PartID") %>%
    mutate(STUAllocation = ifelse(is.na(STUAllocation), "None", STUAllocation))

  transported <- if (nrow(cargo) > 0) cargo %>% group_by(ReqIndex) %>% summarise(Transported = sum(Quantity), .groups = "drop") else data.frame(ReqIndex = integer(), Transported = numeric())
  local_aoo <- if (nrow(procurement) > 0) procurement %>% filter(LocationType == "AOO") %>% group_by(ReqIndex) %>% summarise(AOOProcured = sum(Quantity), .groups = "drop") else data.frame(ReqIndex = integer(), AOOProcured = numeric())
  home_proc <- if (nrow(procurement) > 0) procurement %>% filter(LocationType == "HB") %>% group_by(ReqIndex) %>% summarise(HBProcured = sum(Quantity), .groups = "drop") else data.frame(ReqIndex = integer(), HBProcured = numeric())
  requirement_audit <- b$requirements %>%
    select(ReqIndex, PartID, ItemType, ItemID, ItemName, RobustDemand, OrganicAvailable, MinimumOrganicDeploy) %>%
    left_join(transported, by = "ReqIndex") %>%
    left_join(local_aoo, by = "ReqIndex") %>%
    left_join(home_proc, by = "ReqIndex") %>%
    left_join(shortage, by = c("ReqIndex", "PartID", "ItemType", "ItemID")) %>%
    mutate(
      across(c(Transported, AOOProcured, HBProcured, Shortage), ~replace_na(.x, 0)),
      TotalCovered = Transported + AOOProcured + Shortage,
      CoverageSlack = TotalCovered - RobustDemand,
      HBAvailabilitySlack = OrganicAvailable + HBProcured - Transported,
      Status = ifelse(
        abs(CoverageSlack) <= 1e-6 & HBAvailabilitySlack >= -1e-6 &
          Transported + 1e-6 >= MinimumOrganicDeploy,
        "PASS", "CHECK"
      )
    )

  lift_audit <- if (nrow(cargo) > 0 && nrow(stu_plan) > 0) {
    cargo %>% group_by(CandidateID, PartID, RouteID) %>%
      summarise(CargoWeight = sum(Weight), CargoVolume = sum(Volume), .groups = "drop") %>%
      left_join(
        stu_plan %>% group_by(CandidateID) %>% summarise(
          WeightCapacity = sum(LiftWeightCapacity), VolumeCapacity = sum(LiftVolumeCapacity), .groups = "drop"
        ),
        by = "CandidateID"
      ) %>%
      mutate(
        WeightSlack = WeightCapacity - CargoWeight,
        VolumeSlack = VolumeCapacity - CargoVolume,
        WeightUtilization = ifelse(WeightCapacity > EPS, CargoWeight / WeightCapacity, NA_real_),
        VolumeUtilization = ifelse(VolumeCapacity > EPS, CargoVolume / VolumeCapacity, NA_real_),
        LimitingDimension = ifelse(
          replace_na(WeightUtilization, 0) >= replace_na(VolumeUtilization, 0),
          "WEIGHT", "VOLUME"
        ),
        Status = ifelse(WeightSlack >= -1e-6 & VolumeSlack >= -1e-6, "PASS", "CHECK")
      )
  } else data.frame()

  contractor_audit <- if (nrow(procurement) > 0) {
    procurement %>% group_by(OfferIndex, ContractorID, ItemType, ItemID, RobustCapacity) %>%
      summarise(UsedQuantity = sum(Quantity), .groups = "drop") %>%
      mutate(CapacitySlack = RobustCapacity - UsedQuantity, Status = ifelse(CapacitySlack >= -1e-6, "PASS", "CHECK"))
  } else data.frame()

  timeline_audit <- schedule %>% transmute(
    PartID, RouteID, Start, FDArrival, Readiness, EarliestArrival, LatestArrival,
    ArrivalWindowSlack = LatestArrival - Readiness,
    Status = ifelse(FDArrival + 1e-6 >= EarliestArrival & Readiness <= LatestArrival + 1e-6, "PASS", "CHECK")
  )
  capacity_audit <- capacity_audit_from_solution(b, cargo, stu_plan)

  contractor_max_actual <- if (nrow(procurement) > 0) {
    procurement %>%
      group_by(ReqIndex, ContractorID) %>%
      summarise(ContractorQuantity = sum(Quantity), .groups = "drop") %>%
      group_by(ReqIndex) %>%
      summarise(
        ReconstructedMaxContractorQuantity = max(ContractorQuantity),
        .groups = "drop"
      )
  } else {
    data.frame(
      ReqIndex = integer(),
      ReconstructedMaxContractorQuantity = numeric()
    )
  }
  dependence_denominator <- sum(
    b$parts$Priority[b$requirements$PartIndex] *
      b$requirements$RobustDemand
  )
  dependence_audit <- b$requirements %>%
    select(ReqIndex, PartID, ItemType, ItemID, RobustDemand, PartIndex) %>%
    left_join(contractor_max_actual, by = "ReqIndex") %>%
    mutate(
      ReconstructedMaxContractorQuantity = replace_na(
        ReconstructedMaxContractorQuantity, 0
      ),
      ModelMaxContractorQuantity = x[v$dep],
      ModelMaxShare = ifelse(
        RobustDemand > 0,
        ModelMaxContractorQuantity / RobustDemand,
        0
      ),
      Priority = b$parts$Priority[PartIndex],
      WeightedContribution =
        Priority * ModelMaxContractorQuantity / dependence_denominator,
      QuantityDeviation =
        ModelMaxContractorQuantity - ReconstructedMaxContractorQuantity,
      Status = ifelse(abs(QuantityDeviation) <= 1e-6, "PASS", "CHECK")
    ) %>%
    select(-PartIndex)

  criterion_performance <- data.frame(
    CriterionID = solution$criterion_ids,
    CriterionName = b$criteria$CriterionName[match(solution$criterion_ids, b$criteria$CriterionID)],
    Unit = b$criteria$Unit[match(solution$criterion_ids, b$criteria$CriterionID)],
    Entropy = solution$entropy$Entropy,
    Divergence = solution$entropy$Divergence,
    EntropyWeight = solution$entropy$Weight,
    SubjectiveWeight = solution$subjective_weights,
    IntegratedWeight = solution$integrated_weights,
    Ideal = solution$entropy$Ideal,
    Nadir = solution$entropy$Nadir,
    FinalValue = solution$performance,
    NormalizedRegret = solution$regret,
    WeightedRegret = solution$integrated_weights * solution$regret,
    stringsAsFactors = FALSE
  )
  payoff_df <- data.frame(OptimizedCriterion = rownames(solution$payoff), solution$payoff, row.names = NULL, check.names = FALSE)

  anchor_diagnostics <- bind_rows(lapply(names(solution$calibration), function(anchor_id) {
    anchor <- solution$calibration[[anchor_id]]
    bind_rows(lapply(names(anchor$stages), function(stage_id) {
      stage <- anchor$stages[[stage_id]]
      data.frame(
        AnchorCriterion = anchor_id,
        Stage = stage_id,
        StageLabel = stage$stage_label %||% paste0(anchor_id, "::", stage_id),
        Quality = stage$quality,
        Proof = stage$proof %||% "UNKNOWN",
        ObjectiveProfile = stage$objective_profile %||% "UNSPECIFIED",
        LatticeCertified = isTRUE(stage$lattice_certified),
        ObjectiveStep = stage$objective_step,
        Attempts = stage$attempt_count %||% 1L,
        RetryUsed = isTRUE(stage$retry_used),
        Seconds = stage$seconds,
        MIPGap = stage$gap,
        AbsoluteGap = stage$absolute_gap,
        DualBound = stage$dual_bound,
        SolverObjective = stage$objective,
        CriterionValue = if (
          stage_id %in% names(anchor$stage_values)
        ) anchor$stage_values[[stage_id]] else NA_real_,
        MaxBoundViolation = stage$audit$MaxBoundViolation,
        MaxIntegerViolation = stage$audit$MaxIntegerViolation,
        MaxRowViolation = stage$audit$MaxRowViolation,
        stringsAsFactors = FALSE
      )
    }))
  }))

  contractor_entropy <- contractor_entropy_table(b, procurement, x[v$dep])
  mode_entropy <- if (nrow(cargo) > 0) {
    mode_weight <- cargo %>%
      left_join(schedule[, c("CandidateID", "Mode")], by = "CandidateID") %>%
      group_by(Mode) %>% summarise(TransportedWeight = sum(Weight), .groups = "drop")
    share <- mode_weight$TransportedWeight / sum(mode_weight$TransportedWeight)
    h <- -sum(share * log(share))
    hn <- if (nrow(mode_weight) > 1) h / log(nrow(mode_weight)) else 0
    mode_weight %>% mutate(
      WeightShare = TransportedWeight / sum(TransportedWeight),
      ShannonEntropy = h,
      NormalizedEntropy = hn,
      EffectiveModes = exp(h)
    )
  } else data.frame()

  cost_components <- data.frame(
    CostComponent = c(
      "Route fixed cost", "Transport and handling", "Strategic lift",
      "Contractor variable cost", "Contractor activation", "Shortage penalty"
    ),
    Value = c(
      sum(x[v$y] * b$routes$RouteFixedCost[b$candidates$RouteIndex]),
      sum(x[v$q] * b$qmap$TransportUnitCost),
      sum(x[v$nstu] * b$stumap$StrategicUnitCost),
      sum(x[v$proc] * b$procmap$DeliveredUnitCost),
      sum(x[v$active] * b$contractors$FixedActivationCost),
      sum(x[v$short] * b$requirements$ShortagePenalty)
    ),
    stringsAsFactors = FALSE
  )
  cost_components$Share <- cost_components$Value / max(EPS, sum(cost_components$Value))

  feasibility <- data.frame(
    Check = c(
      "One schedule per transportation part", "Robust requirement coverage",
      "Strategic lift weight and volume", "Contractor offer capacity",
      "Arrival and readiness windows", "Time-expanded arc/node/fleet capacity",
      "Integer contractor-dependence reconstruction",
      "No unmet requirement", "Numerical incumbent validation"
    ),
    Status = c(
      ifelse(nrow(schedule) == nrow(b$parts), "PASS", "CHECK"),
      ifelse(all(requirement_audit$Status == "PASS"), "PASS", "CHECK"),
      ifelse(nrow(lift_audit) > 0 && all(lift_audit$Status == "PASS"), "PASS", "CHECK"),
      ifelse(nrow(contractor_audit) == 0 || all(contractor_audit$Status == "PASS"), "PASS", "CHECK"),
      ifelse(all(timeline_audit$Status == "PASS"), "PASS", "CHECK"),
      ifelse(nrow(capacity_audit) == 0 || all(capacity_audit$Status == "PASS"), "PASS", "CHECK"),
      ifelse(all(dependence_audit$Status == "PASS"), "PASS", "CHECK"),
      ifelse(sum(shortage$Shortage) <= EPS, "PASS", "CHECK"),
      ifelse(solution$final$audit$Valid, "PASS", "CHECK")
    ),
    stringsAsFactors = FALSE
  )

  metrics <- c(
    AchievementEta = solution$eta,
    EconomicCost = solution$performance[["COST"]],
    ForceReadiness = solution$performance[["READINESS"]],
    OperationalExposure = solution$performance[["EXPOSURE"]],
    ContractorDependence = solution$performance[["DEPENDENCE"]],
    LiftBurden = solution$performance[["LIFT"]],
    Makespan = max(schedule$Readiness),
    ActiveContractors = nrow(active_contractors),
    TotalSTUs = safe_sum(stu_plan$Quantity),
    TotalShortage = safe_sum(shortage$Shortage),
    TotalTransportedWeight = safe_sum(cargo$Weight),
    HBProcurement = if (nrow(procurement) > 0) safe_sum(procurement$Quantity[procurement$LocationType == "HB"]) else 0,
    AOOProcurement = if (nrow(procurement) > 0) safe_sum(procurement$Quantity[procurement$LocationType == "AOO"]) else 0,
    MaxWeightUtilization = if (nrow(lift_audit) > 0) max(lift_audit$WeightUtilization, na.rm = TRUE) else NA_real_,
    MaxVolumeUtilization = if (nrow(lift_audit) > 0) max(lift_audit$VolumeUtilization, na.rm = TRUE) else NA_real_
  )

  benchmark_profile <- build_benchmark_profile(obj, b)
  benchmark_applicable <- isTRUE(b$controls$BenchmarkChecksEnabled) &&
    all(benchmark_profile$Status == "PASS")

  entropy_reference_match <- FALSE
  if (benchmark_applicable && "ExpectedWeights" %in% names(obj$data)) {
    ew_probe <- obj$data$ExpectedWeights
    probe_errors <- numeric(0)
    for (i in seq_len(nrow(ew_probe))) {
      id <- as_chr(ew_probe$CriterionID[i])
      actual_row <- criterion_performance[criterion_performance$CriterionID == id, , drop = FALSE]
      if (nrow(actual_row) == 1) {
        probe_errors <- c(
          probe_errors,
          abs(safe_num(actual_row$EntropyWeight, NA_real_) - safe_num(ew_probe$EntropyWeight[i], NA_real_)),
          abs(safe_num(actual_row$IntegratedWeight, NA_real_) - safe_num(ew_probe$IntegratedWeight[i], NA_real_))
        )
      }
    }
    entropy_reference_match <- length(probe_errors) > 0 && all(is.finite(probe_errors)) && max(probe_errors) <= 1e-4
  }
  final_reference_is_hard <- benchmark_applicable && entropy_reference_match

  verification <- data.frame(
    CheckType = character(),
    Check = character(),
    Expected = character(),
    Actual = character(),
    Deviation = numeric(),
    Tolerance = numeric(),
    Severity = character(),
    Status = character(),
    Note = character(),
    stringsAsFactors = FALSE
  )

  add_check <- function(check_type, check, expected = NA_character_, actual = NA_character_,
                        deviation = NA_real_, tolerance = NA_real_, pass = FALSE,
                        applicable = TRUE, severity = "HARD", note = "") {
    status <- if (!isTRUE(applicable)) {
      "SKIP"
    } else if (identical(severity, "INFORMATIONAL") && !isTRUE(pass)) {
      "INFO"
    } else if (isTRUE(pass)) {
      "PASS"
    } else {
      "CHECK"
    }
    verification <<- bind_rows(verification, data.frame(
      CheckType = as.character(check_type),
      Check = as.character(check),
      Expected = as.character(expected),
      Actual = as.character(actual),
      Deviation = as.numeric(deviation),
      Tolerance = as.numeric(tolerance),
      Severity = as.character(severity),
      Status = status,
      Note = as.character(note),
      stringsAsFactors = FALSE
    ))
  }

  # External benchmark checks are applicable only at the workbook's reference settings.
  if ("ExpectedMetrics" %in% names(obj$data)) {
    em <- obj$data$ExpectedMetrics
    for (i in seq_len(nrow(em))) {
      key <- as_chr(em$Metric[i])
      if (!nzchar(key)) next
      expected <- safe_num(em$ExpectedValue[i], NA_real_)
      tolerance <- safe_num(em$Tolerance[i], 1e-6)
      actual <- if (key %in% names(metrics)) as.numeric(metrics[[key]]) else NA_real_
      deviation <- actual - expected
      add_check(
        "Benchmark metric", key, expected, actual, deviation, tolerance,
        pass = is.finite(actual) && is.finite(expected) && abs(deviation) <= tolerance,
        applicable = benchmark_applicable,
        severity = if (final_reference_is_hard) "HARD" else "INFORMATIONAL",
        note = if (!benchmark_applicable) {
          "Skipped because model controls differ from the embedded benchmark profile."
        } else if (final_reference_is_hard) {
          "Independent final-solution benchmark; entropy calibration matches the reference profile."
        } else {
          "Informational only because valid alternative payoff anchors produced a different entropy-weight profile."
        }
      )
    }
  }

  if ("ExpectedSchedule" %in% names(obj$data)) {
    es <- obj$data$ExpectedSchedule
    part_ids <- sort(unique(c(as_chr(es$PartID), as_chr(schedule$PartID))))
    part_ids <- part_ids[nzchar(part_ids)]
    for (p in part_ids) {
      expected_row <- es[as_chr(es$PartID) == p, , drop = FALSE]
      actual_row <- schedule[as_chr(schedule$PartID) == p, , drop = FALSE]
      expected_signature <- if (nrow(expected_row) == 1) {
        paste(as_chr(expected_row$RouteID), expected_row$Start, expected_row$FDArrival, sep = " | ")
      } else "Missing"
      actual_signature <- if (nrow(actual_row) == 1) {
        paste(as_chr(actual_row$RouteID), actual_row$Start, actual_row$FDArrival, sep = " | ")
      } else "Missing"
      same <- nrow(expected_row) == 1 && nrow(actual_row) == 1 && identical(expected_signature, actual_signature)
      add_check(
        "Benchmark schedule", p, expected_signature, actual_signature,
        pass = same, applicable = benchmark_applicable, severity = "INFORMATIONAL",
        note = "Informational route/start/arrival comparison; alternative optimal compromise schedules are admissible."
      )
    }
  }

  if ("ExpectedSTUPlan" %in% names(obj$data)) {
    expected_stu <- obj$data$ExpectedSTUPlan %>%
      transmute(PartID = as_chr(PartID), STUID = as_chr(STUID), ExpectedQuantity = as_num(Quantity, 0)) %>%
      group_by(PartID, STUID) %>% summarise(ExpectedQuantity = sum(ExpectedQuantity), .groups = "drop")
    actual_stu <- if (nrow(stu_plan) > 0) {
      stu_plan %>%
        transmute(PartID = as_chr(PartID), STUID = as_chr(STUID), ActualQuantity = as_num(Quantity, 0)) %>%
        group_by(PartID, STUID) %>% summarise(ActualQuantity = sum(ActualQuantity), .groups = "drop")
    } else data.frame(PartID = character(), STUID = character(), ActualQuantity = numeric())
    stu_compare <- full_join(expected_stu, actual_stu, by = c("PartID", "STUID")) %>%
      mutate(across(c(ExpectedQuantity, ActualQuantity), ~replace_na(.x, 0)))
    for (i in seq_len(nrow(stu_compare))) {
      deviation <- stu_compare$ActualQuantity[i] - stu_compare$ExpectedQuantity[i]
      add_check(
        "Benchmark STU plan",
        paste(stu_compare$PartID[i], stu_compare$STUID[i]),
        stu_compare$ExpectedQuantity[i], stu_compare$ActualQuantity[i], deviation, 0.01,
        pass = abs(deviation) <= 0.01,
        applicable = benchmark_applicable, severity = "INFORMATIONAL",
        note = "Informational allocation comparison; alternative optimal STU mixes are admissible when all lift constraints pass."
      )
    }
  }

  # Stable payoff reference: criterion-specific optimum values (diagonal) only.
  if ("ExpectedPayoff" %in% names(obj$data)) {
    ep <- obj$data$ExpectedPayoff
    payoff_tolerance <- c(COST = 2, READINESS = 1e-6, EXPOSURE = 1e-4, DEPENDENCE = 1e-4, LIFT = 0.01)
    for (id in solution$criterion_ids) {
      expected_row <- ep[as_chr(ep$OptimizedCriterion) == id, , drop = FALSE]
      if (nrow(expected_row) == 1 && id %in% names(expected_row)) {
        expected <- safe_num(expected_row[[id]], NA_real_)
        actual <- safe_num(solution$payoff[id, id], NA_real_)
        tolerance <- safe_num(payoff_tolerance[[id]], 1e-4)
        deviation <- actual - expected
        add_check(
          "Benchmark anchor optimum", id, expected, actual, deviation, tolerance,
          pass = is.finite(deviation) && abs(deviation) <= tolerance,
          applicable = benchmark_applicable, severity = "HARD",
          note = "The primary optimum is preserved and every payoff anchor is deterministically refined over the remaining criteria."
        )
      }
    }
  }

  add_check(
    "Benchmark profile", "Entropy-weight reference comparability",
    "Reference entropy/integrated weights within 1e-4",
    entropy_reference_match,
    pass = entropy_reference_match,
    applicable = benchmark_applicable,
    severity = "INFORMATIONAL",
    note = "This determines whether exact final benchmark metrics are comparable; it never overrides internal mathematical feasibility."
  )

  # Solver-specific entropy references are reported for transparency, not used as hard gates.
  if ("ExpectedWeights" %in% names(obj$data)) {
    ew_ref <- obj$data$ExpectedWeights
    for (i in seq_len(nrow(ew_ref))) {
      id <- as_chr(ew_ref$CriterionID[i])
      if (!nzchar(id)) next
      actual_row <- criterion_performance[criterion_performance$CriterionID == id, , drop = FALSE]
      if (nrow(actual_row) != 1) next
      for (field in c("EntropyWeight", "IntegratedWeight", "FinalValue", "NormalizedRegret")) {
        expected <- safe_num(ew_ref[[field]][i], NA_real_)
        actual <- safe_num(actual_row[[field]], NA_real_)
        tolerance <- if (field == "FinalValue" && id == "COST") 2 else 1e-4
        deviation <- actual - expected
        add_check(
          "Informational entropy reference", paste(id, field), expected, actual,
          deviation, tolerance,
          pass = is.finite(deviation) && abs(deviation) <= tolerance,
          applicable = benchmark_applicable,
          severity = "INFORMATIONAL",
          note = "Legacy informational reference. Version 1.4.2 uses deterministic lexicographic Pareto refinement, so earlier off-diagonal values are not directly comparable."
        )
      }
    }
  }

  # Internal mathematical integrity checks — these are the authoritative computational checks.
  calibration_quality <- setNames(
    vapply(
      solution$calibration,
      function(anchor) anchor$stages$PRIMARY$quality,
      character(1)
    ),
    names(solution$calibration)
  )
  add_check(
    "Internal integrity", "Calibration anchor optimality",
    "All primary payoff solves OPTIMAL",
    paste(names(calibration_quality), calibration_quality, sep = "=", collapse = "; "),
    pass = all(calibration_quality == "OPTIMAL"), severity = "HARD",
    note = "Entropy calibration must be based on proven criterion-specific primary optima."
  )

  refinement_quality <- setNames(
    unlist(lapply(solution$calibration, function(anchor) {
      vapply(anchor$stages, function(stage) stage$quality, character(1))
    }), use.names = FALSE),
    unlist(lapply(names(solution$calibration), function(anchor_id) {
      paste0(anchor_id, "::", names(solution$calibration[[anchor_id]]$stages))
    }), use.names = FALSE)
  )
  add_check(
    "Internal integrity", "Lexicographic Pareto refinement stages",
    "Every primary, secondary and canonical anchor stage OPTIMAL",
    paste(names(refinement_quality), refinement_quality, sep = "=", collapse = "; "),
    pass = length(refinement_quality) > 0 && all(refinement_quality == "OPTIMAL"),
    severity = "HARD",
    note = "Non-optimal stages are retried automatically; uncertified anchors stop the run when RequireOptimalAnchors=1."
  )
  add_check(
    "Internal integrity", "Final compromise optimality",
    "OPTIMAL", solution$final$quality,
    pass = identical(solution$final$quality, "OPTIMAL"), severity = "HARD",
    note = "A feasible time-limit incumbent is reported but does not pass the final optimality gate."
  )
  add_check(
    "Internal integrity", "Final sparse incumbent",
    "Feasible numerical incumbent", solution$final$quality,
    pass = isTRUE(solution$final$audit$Valid), severity = "HARD",
    note = "Bound, integrality and sparse-row residual validation."
  )
  add_check(
    "Internal integrity", "All feasibility families",
    "PASS", paste(feasibility$Status, collapse = "; "),
    pass = all(feasibility$Status == "PASS"), severity = "HARD",
    note = "Independent reconstruction of coverage, lift, contractor, timeline and capacity constraints."
  )

  reconstructed_dependence <- sum(dependence_audit$WeightedContribution)
  dependence_reconstruction_error <-
    reconstructed_dependence - solution$performance[["DEPENDENCE"]]
  add_check(
    "Internal integrity", "Integer dependence reconstruction",
    solution$performance[["DEPENDENCE"]], reconstructed_dependence,
    dependence_reconstruction_error, 1e-10,
    pass = all(dependence_audit$Status == "PASS") &&
      abs(dependence_reconstruction_error) <= 1e-10,
    severity = "HARD",
    note = paste0(
      "The continuous maximum-share variable was replaced by an exactly ",
      "equivalent integer maximum-contractor quantity."
    )
  )

  cost_reconciliation <- sum(cost_components$Value) - solution$performance[["COST"]]
  add_check(
    "Internal integrity", "Economic-cost reconciliation",
    solution$performance[["COST"]], sum(cost_components$Value),
    cost_reconciliation, 1e-5,
    pass = abs(cost_reconciliation) <= 1e-5, severity = "HARD",
    note = "Cost components must reconcile exactly to the COST criterion."
  )

  actual_ideal <- apply(solution$payoff, 2, min)
  actual_nadir <- apply(solution$payoff, 2, max)
  add_check(
    "Internal integrity", "Payoff ideal vector",
    paste(signif(actual_ideal, 10), collapse = "; "),
    paste(signif(solution$entropy$Ideal, 10), collapse = "; "),
    deviation = max(abs(actual_ideal - solution$entropy$Ideal)), tolerance = 1e-8,
    pass = max(abs(actual_ideal - solution$entropy$Ideal)) <= 1e-8,
    severity = "HARD"
  )
  add_check(
    "Internal integrity", "Payoff nadir vector",
    paste(signif(actual_nadir, 10), collapse = "; "),
    paste(signif(solution$entropy$Nadir, 10), collapse = "; "),
    deviation = max(abs(actual_nadir - solution$entropy$Nadir)), tolerance = 1e-8,
    pass = max(abs(actual_nadir - solution$entropy$Nadir)) <= 1e-8,
    severity = "HARD"
  )

  recalculated_entropy <- entropy_weights_from_payoff(solution$payoff, b$controls$EntropyWeightFloor)
  entropy_reconstruction_error <- max(c(
    abs(recalculated_entropy$Entropy - criterion_performance$Entropy),
    abs(recalculated_entropy$Divergence - criterion_performance$Divergence),
    abs(recalculated_entropy$Weight - criterion_performance$EntropyWeight)
  ))
  add_check(
    "Internal integrity", "Shannon-entropy reconstruction",
    "Direct payoff-matrix recomputation", entropy_reconstruction_error,
    entropy_reconstruction_error, 1e-10,
    pass = entropy_reconstruction_error <= 1e-10, severity = "HARD"
  )

  expected_subjective <- b$criteria$SubjectiveWeight[match(solution$criterion_ids, b$criteria$CriterionID)]
  expected_subjective <- expected_subjective / sum(expected_subjective)
  subjective_error <- max(abs(expected_subjective - criterion_performance$SubjectiveWeight))
  add_check(
    "Internal integrity", "Doctrine-weight reconstruction",
    "Normalized active criterion weights", subjective_error,
    subjective_error, 1e-12,
    pass = subjective_error <= 1e-12, severity = "HARD"
  )

  weight_sums <- c(
    Entropy = sum(criterion_performance$EntropyWeight),
    Doctrine = sum(criterion_performance$SubjectiveWeight),
    Integrated = sum(criterion_performance$IntegratedWeight)
  )
  for (nm in names(weight_sums)) {
    add_check(
      "Internal integrity", paste(nm, "weights sum"), 1, weight_sums[[nm]],
      weight_sums[[nm]] - 1, 1e-10,
      pass = abs(weight_sums[[nm]] - 1) <= 1e-10, severity = "HARD"
    )
  }

  recalculated_integrated <- criterion_performance$EntropyWeight * criterion_performance$SubjectiveWeight
  recalculated_integrated <- recalculated_integrated / sum(recalculated_integrated)
  integrated_error <- max(abs(recalculated_integrated - criterion_performance$IntegratedWeight))
  add_check(
    "Internal integrity", "Multiplicative weight integration",
    "Normalized entropy x doctrine", integrated_error,
    integrated_error, 1e-10,
    pass = integrated_error <= 1e-10, severity = "HARD"
  )

  recalculated_regret <- ifelse(
    criterion_performance$Nadir - criterion_performance$Ideal > EPS,
    (criterion_performance$FinalValue - criterion_performance$Ideal) /
      (criterion_performance$Nadir - criterion_performance$Ideal),
    0
  )
  regret_error <- max(abs(recalculated_regret - criterion_performance$NormalizedRegret))
  add_check(
    "Internal integrity", "Normalized-regret reconstruction",
    "Direct recomputation", regret_error, regret_error, 1e-10,
    pass = regret_error <= 1e-10, severity = "HARD"
  )

  weighted_regret_max <- max(criterion_performance$WeightedRegret)
  eta_error <- solution$eta - weighted_regret_max
  add_check(
    "Internal integrity", "Tchebycheff eta envelope",
    weighted_regret_max, solution$eta, eta_error, 1e-6,
    pass = eta_error >= -1e-7 && abs(eta_error) <= 1e-6,
    severity = "HARD",
    note = "Eta must equal the maximum integrated weighted regret at the final solution."
  )

  within_payoff_box <- all(
    criterion_performance$FinalValue >= criterion_performance$Ideal - 1e-7 &
      criterion_performance$FinalValue <= criterion_performance$Nadir + 1e-7
  )
  add_check(
    "Internal integrity", "Final criterion vector inside payoff envelope",
    "Ideal <= final <= nadir", within_payoff_box,
    pass = within_payoff_box, severity = "HARD"
  )

  vsummary <- verification_summary(verification)


  list(
    build = b,
    metrics = metrics,
    solver = list(
      Solver = "HiGHS sparse MILP",
      Status = safe_chr(solution$final$solved$status_message, "Unknown"),
      Quality = solution$final$quality,
      MIPGap = solution$final$gap,
      Nodes = solution$final$nodes,
      Variables = unname(solution$augmented_model$dimensions[["Variables"]]),
      Constraints = unname(solution$augmented_model$dimensions[["Constraints"]]),
      Nonzeros = unname(solution$augmented_model$dimensions[["Nonzeros"]]),
      BuildSeconds = solution$timing$BuildSeconds,
      CalibrationSeconds = sum(vapply(solution$calibration, function(z) z$seconds, numeric(1))),
      CalibrationQualities = paste(names(solution$calibration), vapply(solution$calibration, function(z) z$quality, character(1)), sep = "=", collapse = "; "),
      AnchorMethod = solution$anchor_method,
      AnchorStages = sum(vapply(solution$calibration, function(z) length(z$stages), integer(1))),
      AnchorRetriesUsed = sum(anchor_diagnostics$RetryUsed),
      AnchorMaximumAttempts = max(anchor_diagnostics$Attempts),
      LatticeCertifiedAnchorStages = sum(anchor_diagnostics$LatticeCertified),
      DependenceObjectiveStep = vector_gcd(
        b$parts$Priority[b$requirements$PartIndex]
      ) / dependence_denominator,
      AnchorStageQualities = paste(
        anchor_diagnostics$StageLabel,
        paste0(anchor_diagnostics$Quality, "[", anchor_diagnostics$Proof, "]"),
        sep = "=", collapse = "; "
      ),
      FinalSolveSeconds = solution$final$seconds,
      TotalSeconds = solution$timing$TotalSeconds,
      MaxBoundViolation = solution$final$audit$MaxBoundViolation,
      MaxIntegerViolation = solution$final$audit$MaxIntegerViolation,
      MaxRowViolation = solution$final$audit$MaxRowViolation
    ),
    schedule = schedule,
    gantt = build_gantt_data(schedule),
    cargo = cargo,
    procurement = procurement,
    active_contractors = active_contractors,
    stu_plan = stu_plan,
    shortage = shortage,
    criterion_performance = criterion_performance,
    payoff = payoff_df,
    anchor_diagnostics = anchor_diagnostics,
    contractor_entropy = contractor_entropy,
    mode_entropy = mode_entropy,
    cost_breakdown = cost_components,
    requirement_audit = requirement_audit,
    lift_audit = lift_audit,
    contractor_audit = contractor_audit,
    dependence_audit = dependence_audit,
    timeline_audit = timeline_audit,
    capacity_audit = capacity_audit,
    feasibility = feasibility,
    benchmark_profile = benchmark_profile,
    benchmark_applicable = benchmark_applicable,
    entropy_reference_match = entropy_reference_match,
    verification = verification,
    verification_summary = vsummary
  )
}

# =============================================================================
# 6. Figures
# =============================================================================

plot_text_color <- function(dark = FALSE) if (isTRUE(dark)) "#E5E7EB" else "#102A43"
plot_muted_color <- function(dark = FALSE) if (isTRUE(dark)) "#94A3B8" else "#627D98"
plot_background <- function(dark = FALSE) if (isTRUE(dark)) "#111827" else "#FFFFFF"

praetor_theme <- function(dark = FALSE, legend_bottom = TRUE) {
  th <- theme_minimal(base_size = 12.5) +
    theme(
      plot.title = element_text(face = "bold", size = 15, color = plot_text_color(dark)),
      plot.subtitle = element_text(size = 10.5, color = plot_muted_color(dark)),
      axis.title = element_text(face = "bold", color = plot_text_color(dark)),
      axis.text = element_text(color = plot_text_color(dark)),
      panel.grid.minor = element_blank(),
      legend.position = if (legend_bottom) "bottom" else "right",
      text = element_text(color = plot_text_color(dark))
    )
  if (isTRUE(dark)) {
    th <- th + theme(
      plot.background = element_rect(fill = "#111827", color = NA),
      panel.background = element_rect(fill = "#111827", color = NA),
      panel.grid.major = element_line(color = "#334155"),
      legend.background = element_rect(fill = "#111827", color = NA),
      legend.key = element_rect(fill = "#111827", color = NA),
      legend.text = element_text(color = "#E5E7EB"),
      legend.title = element_text(color = "#E5E7EB")
    )
  }
  th
}

plot_gantt <- function(result, dark = FALSE) {
  palette <- c(
    "HB loading" = "#64748B",
    "Phase 1 | HB to POE" = "#2563EB",
    "POE handling" = "#0E7490",
    "Phase 2 | Strategic lift" = "#7C3AED",
    "POD handling" = "#D97706",
    "Phase 3 | POD to FD" = "#15803D"
  )
  df <- result$gantt %>% mutate(PartLabel = paste0(PartID, " - ", PartName))
  ggplot(df, aes(y = reorder(PartLabel, -PhaseOrder))) +
    geom_segment(aes(x = Start, xend = End, yend = reorder(PartLabel, -PhaseOrder), color = Phase), linewidth = 11, lineend = "butt") +
    geom_text(aes(x = (Start + End) / 2, label = ifelse(End - Start >= 2, PhaseOrder, "")), color = "white", fontface = "bold", size = 3.4) +
    geom_point(
      data = result$schedule %>% mutate(PartLabel = paste0(PartID, " - ", PartName)),
      aes(x = FDArrival, y = PartLabel), inherit.aes = FALSE,
      shape = 23, size = 4, fill = if (dark) "#F8FAFC" else "white", color = "#102A43"
    ) +
    scale_color_manual(values = palette) +
    scale_x_continuous(breaks = pretty_breaks()) +
    labs(
      title = "PRAETOR-EMC robust deployment schedule",
      subtitle = "Numbered blocks are the six physical activities; diamonds show final-destination arrival",
      x = "Deployment day", y = NULL, color = "Activity"
    ) + praetor_theme(dark)
}

plot_network <- function(result, dark = FALSE) {
  b <- result$build
  selected <- result$schedule
  edges <- bind_rows(lapply(seq_len(nrow(selected)), function(i) {
    s <- selected[i, ]
    data.frame(
      PartID = s$PartID,
      From = c(s$HomeBase, s$POE, s$POD),
      To = c(s$POE, s$POD, s$FinalDestination),
      Phase = c("Phase 1", "Phase 2", "Phase 3"),
      stringsAsFactors = FALSE
    )
  }))
  nodes <- bind_rows(
    b$parts %>% transmute(Node = HomeBase, Layer = 0, Type = "HB"),
    b$routes %>% transmute(Node = POE, Layer = 1, Type = "POE"),
    b$routes %>% transmute(Node = POD, Layer = 2, Type = "POD"),
    b$parts %>% transmute(Node = FinalDestination, Layer = 3, Type = "FD")
  ) %>% distinct(Node, .keep_all = TRUE) %>%
    group_by(Layer) %>% arrange(Node, .by_group = TRUE) %>%
    mutate(Y = seq(from = (n() - 1) / 2, to = -(n() - 1) / 2, length.out = n())) %>%
    ungroup() %>% rename(X = Layer)
  edges <- edges %>%
    left_join(nodes[, c("Node", "X", "Y")], by = c("From" = "Node")) %>% rename(XFrom = X, YFrom = Y) %>%
    left_join(nodes[, c("Node", "X", "Y")], by = c("To" = "Node")) %>% rename(XTo = X, YTo = Y)

  contractors <- if (nrow(result$procurement) > 0) {
    result$procurement %>%
      distinct(ContractorID, LocationType, ServiceNode) %>%
      group_by(LocationType) %>% arrange(ContractorID, .by_group = TRUE) %>%
      mutate(X = ifelse(LocationType == "HB", -0.65, 3.65), Y = seq(from = (n() - 1) / 2, to = -(n() - 1) / 2, length.out = n())) %>%
      ungroup()
  } else data.frame(ContractorID = character(), LocationType = character(), ServiceNode = character(), X = numeric(), Y = numeric())
  contractor_edges <- contractors %>%
    left_join(nodes[, c("Node", "X", "Y")], by = c("ServiceNode" = "Node"), suffix = c("From", "To"))

  ggplot() +
    geom_segment(data = contractor_edges, aes(x = XFrom, y = YFrom, xend = XTo, yend = YTo), color = if (dark) "#94A3B8" else "#64748B", linetype = "dashed", linewidth = 0.8) +
    geom_segment(data = edges, aes(x = XFrom, y = YFrom, xend = XTo, yend = YTo, color = PartID), linewidth = 2.2, arrow = grid::arrow(length = grid::unit(0.10, "inches"), type = "closed")) +
    geom_point(data = nodes, aes(x = X, y = Y, shape = Type), size = 6, fill = if (dark) "#F8FAFC" else "white", color = "#102A43", stroke = 1) +
    geom_text(data = nodes, aes(x = X, y = Y, label = Node), vjust = -1.25, fontface = "bold", size = 3.5, color = plot_text_color(dark)) +
    geom_point(data = contractors, aes(x = X, y = Y, fill = LocationType), shape = 21, size = 5.5, color = if (dark) "#E2E8F0" else "#102A43") +
    geom_text(data = contractors, aes(x = X, y = Y, label = ContractorID), vjust = -1.25, fontface = "bold", size = 3, color = plot_text_color(dark)) +
    scale_shape_manual(values = c(HB = 22, POE = 24, POD = 25, FD = 23)) +
    scale_fill_manual(values = c(HB = "#3B82F6", AOO = "#F59E0B")) +
    scale_x_continuous(breaks = c(-0.65, 0, 1, 2, 3, 3.65), labels = c("HB MC", "HB", "POE", "POD", "FD", "AOO MC")) +
    labs(
      title = "Selected deployment and contractor-support network",
      subtitle = "Colored arrows show optimized movement paths; dashed lines show activated contractor support",
      x = NULL, y = NULL, color = "Transportation part", shape = "Node type", fill = "Contractor location"
    ) +
    praetor_theme(dark) +
    theme(axis.text.y = element_blank(), axis.ticks = element_blank(), panel.grid = element_blank())
}

plot_weights <- function(result, dark = FALSE) {
  df <- result$criterion_performance %>%
    select(CriterionName, EntropyWeight, SubjectiveWeight, IntegratedWeight) %>%
    pivot_longer(-CriterionName, names_to = "WeightType", values_to = "Weight")
  ggplot(df, aes(x = reorder(CriterionName, Weight), y = Weight, fill = WeightType)) +
    geom_col(position = position_dodge(width = 0.8), width = 0.72) +
    geom_text(aes(label = sprintf("%.3f", Weight)), position = position_dodge(width = 0.8), vjust = -0.25, size = 3.2, fontface = "bold", color = plot_text_color(dark)) +
    scale_y_continuous(labels = percent_format(accuracy = 1), expand = expansion(mult = c(0, 0.15))) +
    coord_flip() +
    labs(
      title = "Entropy, doctrine and integrated criterion weights",
      subtitle = "Integrated weights are the normalized multiplicative synthesis of objective information and command preference",
      x = NULL, y = "Weight", fill = "Weight type"
    ) + praetor_theme(dark)
}

plot_regrets <- function(result, dark = FALSE) {
  df <- result$criterion_performance %>% arrange(NormalizedRegret)
  ggplot(df, aes(x = reorder(CriterionName, NormalizedRegret), y = NormalizedRegret, fill = CriterionID)) +
    geom_col(width = 0.65, show.legend = FALSE) +
    geom_text(aes(label = sprintf("%.3f", NormalizedRegret)), hjust = -0.1, fontface = "bold", color = plot_text_color(dark)) +
    coord_flip(clip = "off") +
    scale_y_continuous(labels = percent_format(accuracy = 1), expand = expansion(mult = c(0, 0.2))) +
    labs(
      title = "Normalized criterion regret of the compromise solution",
      subtitle = "Zero is the criterion-specific ideal; one is the payoff-table nadir",
      x = NULL, y = "Normalized regret"
    ) + praetor_theme(dark)
}

plot_contractor_entropy <- function(result, dark = FALSE) {
  df <- result$contractor_entropy %>%
    filter(is.finite(NormalizedEntropy), ContractorQuantity > EPS) %>%
    mutate(Label = paste0(PartID, "-", ItemID))
  if (nrow(df) == 0) {
    return(ggplot() + annotate("text", x = 0, y = 0, label = "No contractor-sourced requirement.", fontface = "bold", color = plot_text_color(dark)) + xlim(-1, 1) + ylim(-1, 1) + praetor_theme(dark))
  }
  ggplot(df, aes(x = reorder(Label, NormalizedEntropy), y = NormalizedEntropy, fill = ContractorCoverageShare)) +
    geom_col(width = 0.68) +
    geom_text(aes(label = sprintf("%.2f", NormalizedEntropy)), hjust = -0.1, fontface = "bold", size = 3.1, color = plot_text_color(dark)) +
    coord_flip(clip = "off") +
    scale_y_continuous(limits = c(0, 1.12), breaks = seq(0, 1, 0.2)) +
    scale_fill_viridis_c(option = "C", labels = percent_format(accuracy = 1)) +
    labs(
      title = "Contractor sourcing entropy by requirement",
      subtitle = "Higher normalized entropy indicates more balanced sourcing among the contractors used",
      x = NULL, y = "Normalized Shannon entropy", fill = "Contractor coverage"
    ) + praetor_theme(dark)
}

plot_cost_breakdown <- function(result, dark = FALSE) {
  df <- result$cost_breakdown %>% filter(Value > EPS) %>% arrange(Value)
  ggplot(df, aes(x = reorder(CostComponent, Value), y = Value, fill = CostComponent)) +
    geom_col(width = 0.68, show.legend = FALSE) +
    geom_text(aes(label = label_currency(prefix = "EUR ", accuracy = 1)(Value)), hjust = -0.05, fontface = "bold", color = plot_text_color(dark)) +
    coord_flip(clip = "off") +
    scale_y_continuous(labels = label_currency(prefix = "EUR ", scale_cut = cut_short_scale()), expand = expansion(mult = c(0, 0.25))) +
    labs(title = "Economic-cost decomposition", subtitle = "The COST criterion is fully auditable", x = NULL, y = "Cost") +
    praetor_theme(dark)
}

save_praetor_emc_figures <- function(result, output_dir, prefix) {
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  files <- c(
    Gantt = file.path(output_dir, paste0(prefix, "_Figure_1_Gantt.png")),
    Network = file.path(output_dir, paste0(prefix, "_Figure_2_Network.png")),
    Weights = file.path(output_dir, paste0(prefix, "_Figure_3_Weights.png")),
    Regrets = file.path(output_dir, paste0(prefix, "_Figure_4_Regrets.png")),
    ContractorEntropy = file.path(output_dir, paste0(prefix, "_Figure_5_Contractor_Entropy.png")),
    Cost = file.path(output_dir, paste0(prefix, "_Figure_6_Cost.png"))
  )
  ggsave(files[["Gantt"]], plot_gantt(result, FALSE), width = 12, height = 5.4, dpi = 200, bg = "white")
  ggsave(files[["Network"]], plot_network(result, FALSE), width = 12, height = 6.8, dpi = 200, bg = "white")
  ggsave(files[["Weights"]], plot_weights(result, FALSE), width = 10.5, height = 6.2, dpi = 200, bg = "white")
  ggsave(files[["Regrets"]], plot_regrets(result, FALSE), width = 10.5, height = 5.8, dpi = 200, bg = "white")
  ggsave(files[["ContractorEntropy"]], plot_contractor_entropy(result, FALSE), width = 11.5, height = 8.0, dpi = 200, bg = "white")
  ggsave(files[["Cost"]], plot_cost_breakdown(result, FALSE), width = 10.5, height = 5.8, dpi = 200, bg = "white")
  files
}


plot_sensitivity_normalized <- function(sensitivity, dark = FALSE) {
  df <- sensitivity$summary
  if (is.null(df) || nrow(df) == 0) {
    return(ggplot() + annotate("text", x = 0, y = 0, label = "No sensitivity results.", color = plot_text_color(dark)) + praetor_theme(dark))
  }
  long <- df %>%
    select(
      ScenarioName,
      EconomicCostPctChange, ForceReadinessPctChange,
      OperationalExposurePctChange, ContractorDependencePctChange,
      LiftBurdenPctChange
    ) %>%
    pivot_longer(-ScenarioName, names_to = "Metric", values_to = "PercentChange") %>%
    mutate(Metric = gsub("PctChange$", "", Metric))
  ggplot(long, aes(x = ScenarioName, y = PercentChange, group = Metric, color = Metric)) +
    geom_hline(yintercept = 0, linetype = "dashed", color = plot_muted_color(dark)) +
    geom_line(linewidth = 1) +
    geom_point(size = 2.8) +
    labs(
      title = "Sensitivity response relative to the first scenario",
      subtitle = "Positive values indicate deterioration for minimization criteria",
      x = NULL, y = "Change from reference scenario (%)", color = "Criterion"
    ) +
    praetor_theme(dark) +
    theme(axis.text.x = element_text(angle = 35, hjust = 1))
}

plot_sensitivity_tradeoff <- function(sensitivity, dark = FALSE) {
  df <- sensitivity$summary
  if (is.null(df) || nrow(df) == 0) {
    return(ggplot() + annotate("text", x = 0, y = 0, label = "No sensitivity results.", color = plot_text_color(dark)) + praetor_theme(dark))
  }
  ggplot(df, aes(
    x = Makespan, y = EconomicCost,
    color = OperationalExposure,
    size = pmax(1, TotalSTUs),
    label = ScenarioID
  )) +
    geom_point(alpha = 0.85) +
    geom_text(vjust = -0.8, size = 3.2, color = plot_text_color(dark)) +
    scale_y_continuous(labels = label_currency(prefix = "EUR ", scale_cut = cut_short_scale())) +
    scale_color_viridis_c(option = "C") +
    labs(
      title = "Cost-readiness sensitivity trade space",
      subtitle = "Color represents exposure; point size represents total STUs",
      x = "Physical makespan (day)", y = "Economic cost",
      color = "Exposure", size = "STUs"
    ) + praetor_theme(dark)
}

plot_sensitivity_weights <- function(sensitivity, dark = FALSE) {
  df <- sensitivity$weights
  if (is.null(df) || nrow(df) == 0) {
    return(ggplot() + annotate("text", x = 0, y = 0, label = "No sensitivity results.", color = plot_text_color(dark)) + praetor_theme(dark))
  }
  ggplot(df, aes(x = ScenarioName, y = IntegratedWeight, fill = CriterionID)) +
    geom_col(width = 0.72) +
    scale_y_continuous(labels = percent_format(accuracy = 1)) +
    labs(
      title = "Integrated criterion weights across sensitivity scenarios",
      x = NULL, y = "Integrated weight", fill = "Criterion"
    ) +
    praetor_theme(dark) +
    theme(axis.text.x = element_text(angle = 35, hjust = 1))
}

# =============================================================================
# 7. Professional Excel result package
# =============================================================================

excel_safe <- function(df) {
  out <- as.data.frame(df, stringsAsFactors = FALSE)
  out[] <- lapply(out, function(x) {
    if (is.list(x)) vapply(x, function(z) paste(z, collapse = "; "), character(1)) else x
  })
  out
}

excel_column_widths <- function(data, minimum = 10, maximum = 38) {
  if (ncol(data) == 0) return(numeric(0))
  vapply(seq_len(ncol(data)), function(j) {
    values <- c(names(data)[j], as.character(data[[j]]))
    values <- values[!is.na(values)]
    width <- if (length(values) == 0) minimum else max(nchar(values), na.rm = TRUE) + 2
    max(minimum, min(maximum, width))
  }, numeric(1))
}

excel_table_name <- function(sheet_name) {
  cleaned <- gsub("[^A-Za-z0-9]", "", sheet_name)
  paste0("tbl", substr(cleaned, 1, 24))
}

excel_colour <- function(colour, default = "#1F4E79") {
  normalize_one <- function(value, fallback) {
    value <- toupper(trimws(as.character(value)))
    value <- sub("^#", "", value)
    if (!grepl("^[0-9A-F]{6}$", value)) value <- fallback
    paste0("#", value)
  }

  fallback_raw <- if (
    is.null(default) || length(default) == 0 || is.na(default[[1]])
  ) {
    "1F4E79"
  } else {
    toupper(trimws(as.character(default[[1]])))
  }
  fallback_raw <- sub("^#", "", fallback_raw)
  if (!grepl("^[0-9A-F]{6}$", fallback_raw)) fallback_raw <- "1F4E79"

  if (is.null(colour) || length(colour) == 0 || is.na(colour[[1]])) {
    return(paste0("#", fallback_raw))
  }

  original <- as.character(colour[[1]])
  normalized <- normalize_one(original, fallback_raw)

  raw_original <- toupper(trimws(original))
  raw_original <- sub("^#", "", raw_original)
  if (!grepl("^[0-9A-F]{6}$", raw_original)) {
    warning(
      "Invalid Excel colour '", original,
      "'. Using ", normalized, " instead.",
      call. = FALSE
    )
  }

  normalized
}

excel_tab_colour <- function(colour, default = "#1F4E79") {
  excel_colour(colour, default)
}

validate_openxlsx_palette <- function(colours) {
  normalized <- vapply(colours, excel_colour, character(1))
  if (any(!grepl("^#[0-9A-F]{6}$", normalized))) {
    stop("Internal Excel colour validation failed.")
  }

  # This is an explicit runtime compatibility test against the installed
  # openxlsx version before any workbook construction begins.
  invisible(lapply(normalized, function(colour) {
    openxlsx::createStyle(
      fontColour = colour,
      fgFill = colour,
      borderColour = colour
    )
  }))

  normalized
}

apply_result_number_formats <- function(wb, sheet, data, start_row = 5) {
  if (nrow(data) == 0 || ncol(data) == 0) return(invisible(NULL))
  end_row <- start_row + nrow(data) - 1
  for (j in seq_along(data)) {
    nm <- names(data)[j]
    if (!is.numeric(data[[j]])) next
    if (grepl("Cost|EconomicCost|DeliveredUnitCost|VariableCost", nm, ignore.case = TRUE)) {
      addStyle(wb, sheet, createStyle(numFmt = 'EUR #,##0.00'), rows = start_row:end_row, cols = j, gridExpand = TRUE, stack = TRUE)
    } else if (grepl("Weight$|Share$|Regret|Entropy|Divergence|Exposure|Dependence|MIPGap", nm, ignore.case = TRUE)) {
      addStyle(wb, sheet, createStyle(numFmt = '0.0000'), rows = start_row:end_row, cols = j, gridExpand = TRUE, stack = TRUE)
    } else {
      addStyle(wb, sheet, createStyle(numFmt = '#,##0.000'), rows = start_row:end_row, cols = j, gridExpand = TRUE, stack = TRUE)
    }
  }
  invisible(NULL)
}

add_result_sheet <- function(wb, name, data, title, subtitle = NULL, status_column = NULL, tab_colour = "1F4E79") {
  data <- excel_safe(data)
  addWorksheet(
    wb, name,
    gridLines = FALSE,
    tabColour = excel_tab_colour(tab_colour),
    zoom = 90
  )
  last_col <- max(1, ncol(data))
  if (last_col > 1) mergeCells(wb, name, cols = 1:last_col, rows = 1)
  writeData(wb, name, title, startRow = 1, startCol = 1)
  addStyle(
    wb, name,
    createStyle(fontSize = 16, textDecoration = "bold", fontColour = "#FFFFFF", fgFill = "#17365D", valign = "center"),
    rows = 1, cols = 1:last_col, gridExpand = TRUE
  )
  setRowHeights(wb, name, 1, 30)
  if (!is.null(subtitle)) {
    if (last_col > 1) mergeCells(wb, name, cols = 1:last_col, rows = 2)
    writeData(wb, name, subtitle, startRow = 2, startCol = 1)
    addStyle(
      wb, name,
      createStyle(fontSize = 10, fontColour = "#334E68", fgFill = "#EAF2F8", wrapText = TRUE, valign = "center"),
      rows = 2, cols = 1:last_col, gridExpand = TRUE
    )
    setRowHeights(wb, name, 2, 30)
  }
  if (nrow(data) > 0 && ncol(data) > 0) {
    writeDataTable(
      wb, name, data, startRow = 4, startCol = 1,
      tableStyle = "TableStyleMedium2", tableName = excel_table_name(name),
      withFilter = TRUE
    )
    setColWidths(wb, name, cols = seq_len(ncol(data)), widths = excel_column_widths(data))
    addStyle(
      wb, name,
      createStyle(valign = "top", wrapText = TRUE),
      rows = 5:(4 + nrow(data)), cols = seq_len(ncol(data)),
      gridExpand = TRUE, stack = TRUE
    )
    apply_result_number_formats(wb, name, data, start_row = 5)
    if (!is.null(status_column) && status_column %in% names(data)) {
      col <- match(status_column, names(data))
      rows <- 5:(4 + nrow(data))
      conditionalFormatting(wb, name, cols = col, rows = rows, rule = '=="PASS"', style = createStyle(fontColour = "#166534", bgFill = "#DCFCE7", textDecoration = "bold"))
      conditionalFormatting(wb, name, cols = col, rows = rows, rule = '=="CHECK"', style = createStyle(fontColour = "#991B1B", bgFill = "#FEE2E2", textDecoration = "bold"))
      conditionalFormatting(wb, name, cols = col, rows = rows, rule = '=="SKIP"', style = createStyle(fontColour = "#475569", bgFill = "#E2E8F0", textDecoration = "italic"))
      conditionalFormatting(wb, name, cols = col, rows = rows, rule = '=="INFO"', style = createStyle(fontColour = "#92400E", bgFill = "#FEF3C7", textDecoration = "bold"))
    }
  } else {
    writeData(wb, name, "No rows were generated for this output.", startRow = 4, startCol = 1)
    addStyle(wb, name, createStyle(fontColour = "#64748B", textDecoration = "italic"), 4, 1)
    setColWidths(wb, name, 1, 34)
  }
  freezePane(wb, name, firstActiveRow = 5)
  pageSetup(wb, name, orientation = "landscape", fitToWidth = 1, fitToHeight = 0)
  invisible(name)
}

write_dashboard_card <- function(wb, sheet, col_start, col_end, row_label, row_value, label, value, fill) {
  mergeCells(wb, sheet, cols = col_start:col_end, rows = row_label)
  mergeCells(wb, sheet, cols = col_start:col_end, rows = row_value)
  writeData(wb, sheet, label, startRow = row_label, startCol = col_start)
  writeData(wb, sheet, value, startRow = row_value, startCol = col_start)
  addStyle(wb, sheet, createStyle(fontColour = "#D7E8F7", fgFill = excel_colour(fill), textDecoration = "bold", halign = "center", valign = "center"), row_label, col_start:col_end, gridExpand = TRUE)
  addStyle(wb, sheet, createStyle(fontColour = "#FFFFFF", fgFill = excel_colour(fill), textDecoration = "bold", fontSize = 16, halign = "center", valign = "center", border = "bottom", borderColour = "#FFFFFF"), row_value, col_start:col_end, gridExpand = TRUE)
}

write_praetor_emc_results <- function(result, obj, file, figure_files) {
  wb <- createWorkbook(creator = "PRAETOR-EMC Decision Studio")
  navy <- "#17365D"
  blue <- "#1F4E79"
  teal <- "#0E7490"
  green <- "#15803D"
  amber <- "#D97706"
  purple <- "#7C3AED"
  pale <- "#EAF2F8"
  vs <- result$verification_summary

  workbook_palette <- validate_openxlsx_palette(
    c(navy, blue, teal, green, amber, purple, pale,
      "#FFFFFF", "#D7E8F7", "#334E68", "#DCFCE7",
      "#FEE2E2", "#E2E8F0", "#FEF3C7")
  )
  if (length(workbook_palette) < 14) {
    stop("Internal Excel palette validation returned an incomplete result.")
  }

  addWorksheet(
    wb, "Dashboard",
    gridLines = FALSE,
    tabColour = excel_tab_colour(navy),
    zoom = 85
  )
  mergeCells(wb, "Dashboard", cols = 1:12, rows = 1)
  writeData(wb, "Dashboard", "PRAETOR-EMC | Entropy-Calibrated Military Deployment Results", startRow = 1, startCol = 1)
  addStyle(wb, "Dashboard", createStyle(fontSize = 20, textDecoration = "bold", fontColour = "#FFFFFF", fgFill = navy, halign = "left", valign = "center"), 1, 1:12, gridExpand = TRUE)
  setRowHeights(wb, "Dashboard", 1, 36)

  mergeCells(wb, "Dashboard", cols = 1:12, rows = 2)
  writeData(wb, "Dashboard", paste0(
    "Version ", PRAETOR_EMC_VERSION,
    " | GammaD=", result$build$controls$GammaDemand,
    " | GammaT=", result$build$controls$GammaTime,
    " | GammaC=", result$build$controls$GammaCapacity,
    " | Solver: ", result$solver$Quality,
    " | Total time: ", sprintf("%.3f s", result$solver$TotalSeconds),
    " | Generated: ", format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z")
  ), startRow = 2, startCol = 1)
  addStyle(wb, "Dashboard", createStyle(fontColour = "#D7E8F7", fgFill = blue, textDecoration = "italic", halign = "left"), 2, 1:12, gridExpand = TRUE)

  write_dashboard_card(wb, "Dashboard", 1, 2, 4, 5, "ECONOMIC COST", result$metrics[["EconomicCost"]], teal)
  write_dashboard_card(wb, "Dashboard", 3, 4, 4, 5, "FORCE READINESS", paste0("Day ", sprintf("%.0f", result$metrics[["Makespan"]])), purple)
  write_dashboard_card(wb, "Dashboard", 5, 6, 4, 5, "ACHIEVEMENT ETA", sprintf("%.6f", result$metrics[["AchievementEta"]]), amber)
  write_dashboard_card(wb, "Dashboard", 7, 8, 4, 5, "ACTIVE CONTRACTORS", result$metrics[["ActiveContractors"]], blue)
  write_dashboard_card(wb, "Dashboard", 9, 10, 4, 5, "STRATEGIC STUs", result$metrics[["TotalSTUs"]], green)
  write_dashboard_card(wb, "Dashboard", 11, 12, 4, 5, "HARD CHECKS", paste0(vs$HardPass, "/", vs$HardTotal), if (isTRUE(vs$OK)) green else "B91C1C")
  addStyle(wb, "Dashboard", createStyle(numFmt = 'EUR #,##0.00'), 5, 1:2, gridExpand = TRUE, stack = TRUE)
  setRowHeights(wb, "Dashboard", 4, 22)
  setRowHeights(wb, "Dashboard", 5, 34)

  verification_banner <- if (isTRUE(vs$OK)) {
    if (isTRUE(result$benchmark_applicable)) {
      paste0("All ", vs$HardTotal, " applicable hard reference and internal checks passed. Informational entropy comparisons: ", vs$Informational, ".")
    } else {
      paste0("All ", vs$HardTotal, " internal hard checks passed. Embedded benchmark checks were skipped because controls differ from the reference profile.")
    }
  } else paste0(vs$HardCheck, " hard verification check(s) require attention.")
  mergeCells(wb, "Dashboard", cols = 1:12, rows = 7)
  writeData(wb, "Dashboard", verification_banner, startRow = 7, startCol = 1)
  addStyle(wb, "Dashboard", createStyle(
    fontColour = if (isTRUE(vs$OK)) "#14532D" else "#991B1B",
    fgFill = if (isTRUE(vs$OK)) "#DCFCE7" else "#FEE2E2",
    textDecoration = "bold", wrapText = TRUE, valign = "center"
  ), 7, 1:12, gridExpand = TRUE)
  setRowHeights(wb, "Dashboard", 7, 28)

  schedule_export <- result$schedule %>% select(
    PartID, PartName, RouteID, Mode, Start, POEArrival, StrategicStart,
    PODArrival, FDArrival, Readiness, LateDays, STUAllocation
  )
  mergeCells(wb, "Dashboard", cols = 1:12, rows = 9)
  writeData(wb, "Dashboard", "OPTIMIZED DEPLOYMENT SCHEDULE", startRow = 9, startCol = 1)
  addStyle(wb, "Dashboard", createStyle(textDecoration = "bold", fontColour = "#FFFFFF", fgFill = navy, halign = "left"), 9, 1:12, gridExpand = TRUE)
  writeDataTable(wb, "Dashboard", schedule_export, startRow = 10, startCol = 1, tableStyle = "TableStyleMedium2", tableName = "tblDashboardSchedule")
  setColWidths(wb, "Dashboard", 1:12, widths = c(9, 29, 14, 9, rep(11, 7), 22))

  insertImage(wb, "Dashboard", figure_files[["Gantt"]], startRow = 17, startCol = 1, width = 12, height = 5.4)
  insertImage(wb, "Dashboard", figure_files[["Weights"]], startRow = 45, startCol = 1, width = 10.5, height = 6.2)
  insertImage(wb, "Dashboard", figure_files[["Regrets"]], startRow = 77, startCol = 1, width = 10.5, height = 5.8)
  insertImage(wb, "Dashboard", figure_files[["Cost"]], startRow = 107, startCol = 1, width = 10.5, height = 5.8)
  freezePane(wb, "Dashboard", firstActiveRow = 3)
  pageSetup(wb, "Dashboard", orientation = "landscape", fitToWidth = 1, fitToHeight = 0)

  addWorksheet(
    wb, "Figures",
    gridLines = FALSE,
    tabColour = excel_tab_colour(purple),
    zoom = 80
  )
  mergeCells(wb, "Figures", cols = 1:12, rows = 1)
  writeData(wb, "Figures", "PRAETOR-EMC | Complete Figure Portfolio", startRow = 1, startCol = 1)
  addStyle(wb, "Figures", createStyle(fontSize = 18, textDecoration = "bold", fontColour = "#FFFFFF", fgFill = navy), 1, 1:12, gridExpand = TRUE)
  insertImage(wb, "Figures", figure_files[["Gantt"]], startRow = 3, startCol = 1, width = 12, height = 5.4)
  insertImage(wb, "Figures", figure_files[["Network"]], startRow = 31, startCol = 1, width = 12, height = 6.8)
  insertImage(wb, "Figures", figure_files[["Weights"]], startRow = 66, startCol = 1, width = 10.5, height = 6.2)
  insertImage(wb, "Figures", figure_files[["Regrets"]], startRow = 98, startCol = 1, width = 10.5, height = 5.8)
  insertImage(wb, "Figures", figure_files[["ContractorEntropy"]], startRow = 128, startCol = 1, width = 11.5, height = 8.0)
  insertImage(wb, "Figures", figure_files[["Cost"]], startRow = 169, startCol = 1, width = 10.5, height = 5.8)
  setColWidths(wb, "Figures", 1:12, widths = 12)
  pageSetup(wb, "Figures", orientation = "landscape", fitToWidth = 1, fitToHeight = 0)

  summary_table <- data.frame(
    Measure = c("Applicable hard checks", "Passed hard checks", "Hard checks requiring attention", "Skipped benchmark checks", "Informational comparisons", "Benchmark profile applicable"),
    Value = c(vs$HardTotal, vs$HardPass, vs$HardCheck, vs$Skipped, vs$Informational, result$benchmark_applicable),
    stringsAsFactors = FALSE
  )

  add_result_sheet(wb, "Verification Summary", summary_table, "Verification summary", "Hard computational gates are separated from informational solver-specific benchmark comparisons.", tab_colour = green)
  add_result_sheet(wb, "Benchmark Profile", result$benchmark_profile, "Embedded benchmark applicability profile", "External benchmark checks are run only when all model-defining controls match these reference settings.", "Status", amber)
  add_result_sheet(wb, "Schedule", schedule_export, "Optimized deployment schedule", "Every activity time is generated by the selected route-start candidate.")
  add_result_sheet(wb, "Gantt Data", result$gantt, "Gantt activity data", "Six physical activities for each transportation part.")
  add_result_sheet(wb, "Cargo Plan", result$cargo, "Transported cargo plan", "Organic and HB-procured modules assigned to the selected corridor.")
  add_result_sheet(wb, "Procurement", result$procurement, "Contractor procurement plan", "HB procurement is transported; AOO procurement is delivered at the final destination.")
  add_result_sheet(wb, "STU Plan", result$stu_plan, "Strategic transportation allocation", "Robust payload, fleet and STU-day allocation.")
  add_result_sheet(wb, "Criteria", result$criterion_performance, "Entropy-calibrated criterion performance", "Payoff-based entropy, doctrine integration and final normalized regret.", tab_colour = purple)
  add_result_sheet(wb, "Payoff Matrix", result$payoff, "Deterministically refined payoff matrix", "Each primary optimum is preserved; off-diagonal values are lexicographically Pareto-refined and canonically tie-broken.", tab_colour = purple)
  add_result_sheet(wb, "Contractor Entropy", result$contractor_entropy, "Contractor sourcing entropy", "Normalized Shannon entropy and effective number of suppliers by part-item requirement.")
  add_result_sheet(wb, "Mode Entropy", result$mode_entropy, "Transport-mode entropy", "Weight distribution across selected strategic modes.")
  add_result_sheet(wb, "Cost Breakdown", result$cost_breakdown, "Economic-cost decomposition", "Components reconcile to the COST criterion.", tab_colour = teal)
  add_result_sheet(wb, "Requirement Audit", result$requirement_audit, "Robust requirement coverage audit", "Transported + AOO procurement + shortage equals robust demand.", "Status", green)
  add_result_sheet(wb, "Lift Audit", result$lift_audit, "Strategic lift audit", "Weight and volume remain inside robust STU payload.", "Status", green)
  add_result_sheet(wb, "Contractor Audit", result$contractor_audit, "Contractor capacity audit", "Procurement remains inside reliability-adjusted offer capacity.", "Status", green)
  add_result_sheet(wb, "Timeline Audit", result$timeline_audit, "Arrival and readiness audit", "Readiness includes selected AOO contractor lead times.", "Status", green)
  add_result_sheet(wb, "Capacity Audit", result$capacity_audit, "Time-expanded capacity audit", "Shared arcs, handling nodes, STU slots and fleets.", "Status", green)
  add_result_sheet(wb, "Feasibility", result$feasibility, "Feasibility summary", "Independent reconstruction of the main constraint families.", "Status", green)
  add_result_sheet(wb, "Verification", result$verification, "Reference and mathematical verification", "PASS/CHECK are hard computational gates. INFO is solver-specific context; SKIP denotes a non-comparable benchmark profile.", "Status", green)
  add_result_sheet(wb, "Settings Used", data.frame(Parameter = names(result$build$controls), Value = unlist(result$build$controls)), "Settings used", "Robustness, entropy and solver controls.")
  add_result_sheet(wb, "Solver Diagnostics", data.frame(Field = names(result$solver), Value = unlist(result$solver)), "Solver diagnostics", "Sparse model size, proof gap, residuals and timing.")
  add_result_sheet(wb, "Provenance", data.frame(
    Field = c("InputWorkbook", "InputMD5", "ApplicationVersion", "GeneratedAt", "Model", "Solver", "BenchmarkApplicable", "EntropyReferenceComparable", "DependenceFormulation"),
    Value = c(obj$name, obj$fingerprint, PRAETOR_EMC_VERSION, format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z"), "PRAETOR-EMC robust entropy-calibrated MILP", "HiGHS sparse MILP", result$benchmark_applicable, result$entropy_reference_match, "Exact integer maximum-contractor quantity with discrete objective certificate")
  ), "Input and model provenance", "The case is synthetic, reproducible and unclassified.")

  # Atomic save and immediate structural reopen check.
  temp_file <- tempfile(pattern = "PRAETOR_EMC_", fileext = ".xlsx")
  on.exit(unlink(temp_file, force = TRUE), add = TRUE)
  saveWorkbook(wb, temp_file, overwrite = TRUE)
  if (!file.exists(temp_file) || file.info(temp_file)$size < 10000) {
    stop("The Excel result package was not written correctly.")
  }
  required_output_sheets <- c(
    "Dashboard", "Figures", "Schedule", "Criteria",
    "Verification", "Provenance"
  )
  sheet_names <- openxlsx::getSheetNames(temp_file)
  if (!all(required_output_sheets %in% sheet_names)) {
    stop(
      "The generated Excel workbook failed worksheet validation. Missing: ",
      paste(setdiff(required_output_sheets, sheet_names), collapse = ", ")
    )
  }

  archive_listing <- tryCatch(
    utils::unzip(temp_file, list = TRUE),
    error = function(e) {
      stop("The generated file is not a readable XLSX/ZIP package: ", conditionMessage(e))
    }
  )
  required_archive_entries <- c(
    "[Content_Types].xml",
    "_rels/.rels",
    "xl/workbook.xml",
    "xl/_rels/workbook.xml.rels"
  )
  if (!all(required_archive_entries %in% archive_listing$Name)) {
    stop("The generated Excel package failed internal archive validation.")
  }
  if (!any(grepl("^xl/worksheets/sheet[0-9]+\\.xml$", archive_listing$Name))) {
    stop("The generated Excel package contains no worksheet XML files.")
  }

  copied <- file.copy(temp_file, file, overwrite = TRUE, copy.mode = TRUE)
  if (!isTRUE(copied) || !file.exists(file)) {
    stop("The validated Excel workbook could not be copied to the requested destination.")
  }
  if (file.info(file)$size != file.info(temp_file)$size) {
    stop("The downloaded Excel workbook failed the final byte-size integrity check.")
  }
  invisible(normalizePath(file, mustWork = TRUE))
}


# =============================================================================
# 7B. Excel-compatible result exporter
# =============================================================================

excel_export_frame <- function(x, empty_message = "No rows were generated for this output.") {
  if (is.null(x)) {
    return(data.frame(Information = empty_message, stringsAsFactors = FALSE))
  }

  out <- excel_safe(x)

  if (ncol(out) == 0) {
    return(data.frame(Information = empty_message, stringsAsFactors = FALSE))
  }

  out[] <- lapply(out, function(column) {
    if (is.factor(column)) column <- as.character(column)
    if (inherits(column, "difftime")) column <- as.numeric(column)
    if (is.numeric(column)) column[!is.finite(column)] <- NA_real_
    column
  })

  if (nrow(out) == 0) {
    placeholder <- as.list(rep(NA_character_, ncol(out)))
    names(placeholder) <- names(out)
    placeholder[[1]] <- empty_message
    out <- as.data.frame(placeholder, stringsAsFactors = FALSE)
  }

  names(out) <- make.unique(as_chr(names(out)), sep = "_")
  out
}

build_excel_dashboard <- function(result, obj) {
  vs <- result$verification_summary

  data.frame(
    Section = c(
      rep("Model", 4),
      rep("Optimized solution", 8),
      rep("Verification", 6),
      rep("Robustness controls", 3)
    ),
    Metric = c(
      "Application version", "Input workbook", "Model", "Solver",
      "Economic cost", "Force-readiness makespan", "Achievement eta",
      "Operational exposure", "Contractor dependence", "Strategic-lift burden",
      "Active contractors", "Unmet robust requirement",
      "Hard checks applicable", "Hard checks passed",
      "Hard checks requiring attention", "Skipped benchmark checks",
      "Informational comparisons", "Benchmark profile applicable",
      "Gamma demand", "Gamma time", "Gamma capacity"
    ),
    Value = as.character(c(
      PRAETOR_EMC_VERSION,
      obj$name,
      "PRAETOR-EMC robust entropy-calibrated MILP",
      "HiGHS sparse MILP",
      sprintf("EUR %.2f", result$metrics[["EconomicCost"]]),
      sprintf("Day %.0f", result$metrics[["Makespan"]]),
      sprintf("%.8f", result$metrics[["AchievementEta"]]),
      sprintf("%.8f", result$metrics[["OperationalExposure"]]),
      sprintf("%.8f", result$metrics[["ContractorDependence"]]),
      sprintf("%.3f STU-days", result$metrics[["LiftBurden"]]),
      sprintf("%.0f", result$metrics[["ActiveContractors"]]),
      sprintf("%.0f", result$metrics[["TotalShortage"]]),
      vs$HardTotal, vs$HardPass, vs$HardCheck, vs$Skipped,
      vs$Informational, result$benchmark_applicable,
      result$build$controls$GammaDemand,
      result$build$controls$GammaTime,
      result$build$controls$GammaCapacity
    )),
    Interpretation = c(
      "Decision Studio build used for the computation.",
      "Validated source workbook.",
      "Contractor-enabled robust multicriteria deployment model.",
      "Sparse mixed-integer optimization engine.",
      "Complete auditable economic criterion.",
      "Latest operational readiness among transportation parts.",
      "Maximum weighted normalized regret of the compromise solution.",
      "Route and contractor security-risk criterion.",
      "Maximum-contractor-share dependence criterion.",
      "Strategic transportation unit-days.",
      "Contractors activated by the optimized plan.",
      "Should normally be zero.",
      "Hard computational gates considered applicable.",
      "Hard gates satisfied.",
      "Any value above zero requires review.",
      "Reference checks intentionally skipped under a changed control profile.",
      "Solver-specific contextual comparisons.",
      "Whether embedded expected values are directly comparable.",
      "Demand-uncertainty protection level.",
      "Travel-time uncertainty protection level.",
      "Capacity-loss protection level."
    ),
    stringsAsFactors = FALSE
  )
}

build_excel_figure_index <- function(figure_files = NULL) {
  titles <- c(
    "Robust deployment Gantt schedule",
    "Selected deployment and contractor-support network",
    "Entropy, doctrine and integrated criterion weights",
    "Normalized criterion regret",
    "Contractor sourcing entropy",
    "Economic-cost decomposition"
  )

  locations <- if (is.null(figure_files) || length(figure_files) == 0) {
    rep("Displayed interactively in PRAETOR-EMC Decision Studio", length(titles))
  } else {
    values <- basename(unname(figure_files))
    length(values) <- length(titles)
    values[is.na(values)] <- "Displayed interactively in PRAETOR-EMC Decision Studio"
    values
  }

  data.frame(
    Figure = seq_along(titles),
    Title = titles,
    File_or_location = locations,
    Note = "Underlying numerical data are included in the workbook sheets.",
    stringsAsFactors = FALSE
  )
}

build_excel_result_sheets <- function(result, obj, figure_files = NULL, sensitivity = NULL) {
  schedule_export <- result$schedule %>% select(
    PartID, PartName, RouteID, Mode, Start, POEArrival, StrategicStart,
    PODArrival, FDArrival, Readiness, LateDays, STUAllocation
  )

  verification_summary <- data.frame(
    Measure = c(
      "Applicable hard checks", "Passed hard checks",
      "Hard checks requiring attention", "Skipped benchmark checks",
      "Informational comparisons", "Benchmark profile applicable"
    ),
    Value = c(
      result$verification_summary$HardTotal,
      result$verification_summary$HardPass,
      result$verification_summary$HardCheck,
      result$verification_summary$Skipped,
      result$verification_summary$Informational,
      result$benchmark_applicable
    ),
    stringsAsFactors = FALSE
  )

  sheets <- list(
    Dashboard = build_excel_dashboard(result, obj),
    Figures = build_excel_figure_index(figure_files),
    `Verification Summary` = verification_summary,
    `Benchmark Profile` = result$benchmark_profile,
    Schedule = schedule_export,
    `Gantt Data` = result$gantt,
    `Cargo Plan` = result$cargo,
    Procurement = result$procurement,
    `STU Plan` = result$stu_plan,
    Criteria = result$criterion_performance,
    `Payoff Matrix` = result$payoff,
    `Anchor Diagnostics` = result$anchor_diagnostics,
    `Contractor Entropy` = result$contractor_entropy,
    `Mode Entropy` = result$mode_entropy,
    `Cost Breakdown` = result$cost_breakdown,
    `Requirement Audit` = result$requirement_audit,
    `Lift Audit` = result$lift_audit,
    `Contractor Audit` = result$contractor_audit,
    `Dependence Audit` = result$dependence_audit,
    `Timeline Audit` = result$timeline_audit,
    `Capacity Audit` = result$capacity_audit,
    Feasibility = result$feasibility,
    Verification = result$verification,
    `Settings Used` = data.frame(
      Parameter = names(result$build$controls),
      Value = as.character(unlist(result$build$controls)),
      stringsAsFactors = FALSE
    ),
    `Solver Diagnostics` = data.frame(
      Field = names(result$solver),
      Value = as.character(unlist(result$solver)),
      stringsAsFactors = FALSE
    ),
    Provenance = data.frame(
      Field = c(
        "InputWorkbook", "InputMD5", "ApplicationVersion", "GeneratedAt",
        "Model", "Solver", "BenchmarkApplicable",
        "EntropyReferenceComparable", "AnchorMethod",
        "DependenceFormulation", "WorkbookArchitecture"
      ),
      Value = c(
        obj$name, obj$fingerprint, PRAETOR_EMC_VERSION,
        format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z"),
        "PRAETOR-EMC robust entropy-calibrated MILP",
        "HiGHS sparse MILP",
        result$benchmark_applicable,
        result$entropy_reference_match,
        result$solver$AnchorMethod,
        "Exact integer maximum-contractor quantity with discrete objective certificate",
        "Excel-compatible multi-sheet tables; charts remain in Decision Studio"
      ),
      stringsAsFactors = FALSE
    )
  )

  if (!is.null(sensitivity)) {
    sheets[["Sensitivity Summary"]] <- sensitivity$summary
    sheets[["Sensitivity Routes"]] <- sensitivity$routes
    sheets[["Sensitivity Weights"]] <- sensitivity$weights
    sheets[["Sensitivity Criteria"]] <- sensitivity$criteria
    sheets[["Sensitivity Errors"]] <- sensitivity$errors
  }

  lapply(sheets, excel_export_frame)
}

validate_excel_package <- function(path, required_sheets) {
  if (!file.exists(path)) stop("Excel file was not created.")
  file_size <- unname(file.info(path)$size)
  if (!is.finite(file_size) || file_size < 5000) {
    stop("Excel file is unexpectedly small or incomplete.")
  }

  archive_listing <- tryCatch(
    utils::unzip(path, list = TRUE),
    error = function(e) {
      stop("The output is not a readable XLSX/ZIP package: ", conditionMessage(e))
    }
  )

  required_entries <- c(
    "[Content_Types].xml",
    "_rels/.rels",
    "xl/workbook.xml",
    "xl/_rels/workbook.xml.rels"
  )
  missing_entries <- setdiff(required_entries, archive_listing$Name)
  if (length(missing_entries) > 0) {
    stop(
      "The XLSX package is missing internal file(s): ",
      paste(missing_entries, collapse = ", ")
    )
  }

  sheet_names <- tryCatch(
    openxlsx::getSheetNames(path),
    error = function(e) {
      stop("Worksheet-name validation failed: ", conditionMessage(e))
    }
  )
  missing_sheets <- setdiff(required_sheets, sheet_names)
  if (length(missing_sheets) > 0) {
    stop(
      "The workbook is missing worksheet(s): ",
      paste(missing_sheets, collapse = ", ")
    )
  }

  tryCatch(
    {
      loaded_workbook <- openxlsx2::wb_load(path)
      rm(loaded_workbook)
    },
    error = function(e) {
      stop("openxlsx2 could not reopen the workbook: ", conditionMessage(e))
    }
  )

  invisible(list(size = file_size, sheets = sheet_names))
}

write_praetor_emc_results <- function(result, obj, file, figure_files = NULL, sensitivity = NULL) {
  sheets <- build_excel_result_sheets(result, obj, figure_files, sensitivity)
  required_sheets <- c(
    "Dashboard", "Figures", "Schedule", "Criteria",
    "Verification", "Provenance"
  )

  temp_file <- tempfile(pattern = "PRAETOR_EMC_SAFE_", fileext = ".xlsx")
  on.exit(unlink(temp_file, force = TRUE), add = TRUE)

  exporter <- "openxlsx2"
  primary_error <- NULL

  primary_ok <- tryCatch(
    {
      openxlsx2::write_xlsx(
        x = sheets,
        file = temp_file,
        as_table = TRUE,
        grid_lines = FALSE,
        first_row = TRUE,
        na.strings = "",
        overwrite = TRUE,
        creator = "PRAETOR-EMC Decision Studio"
      )
      validate_excel_package(temp_file, required_sheets)
      TRUE
    },
    error = function(e) {
      primary_error <<- conditionMessage(e)
      FALSE
    }
  )

  if (!isTRUE(primary_ok)) {
    unlink(temp_file, force = TRUE)
    exporter <- "writexl compatibility fallback"

    tryCatch(
      writexl::write_xlsx(sheets, path = temp_file),
      error = function(e) {
        stop(
          "Both Excel exporters failed. openxlsx2: ", primary_error,
          " | writexl: ", conditionMessage(e)
        )
      }
    )
    validate_excel_package(temp_file, required_sheets)
  }

  copied <- file.copy(
    from = temp_file,
    to = file,
    overwrite = TRUE,
    copy.mode = TRUE,
    copy.date = TRUE
  )
  if (!isTRUE(copied) || !file.exists(file)) {
    stop("The validated Excel workbook could not be copied to the export location.")
  }

  source_size <- unname(file.info(temp_file)$size)
  destination_size <- unname(file.info(file)$size)
  if (!is.finite(destination_size) || destination_size != source_size) {
    stop("The final Excel copy failed the byte-size integrity check.")
  }

  final_validation <- validate_excel_package(file, required_sheets)

  invisible(list(
    file = normalizePath(file, mustWork = TRUE),
    exporter = exporter,
    bytes = final_validation$size,
    sheets = final_validation$sheets,
    primary_error = primary_error
  ))
}

# =============================================================================
# 8. Public runner and command-line interface
# =============================================================================

run_praetor_emc <- function(input_file, output_dir = NULL, self_test = FALSE) {
  input_file <- normalizePath(input_file, mustWork = TRUE)
  if (is.null(output_dir) || !nzchar(output_dir)) output_dir <- dirname(input_file)
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  prefix <- paste0("PRAETOR_EMC_", format(Sys.time(), "%Y%m%d_%H%M%S"))

  message("Reading and validating: ", input_file)
  obj <- read_praetor_emc_workbook(input_file)
  message("Building sparse robust MILP and entropy payoff table...")
  solution <- solve_praetor_emc(obj)
  result <- assemble_praetor_emc_result(solution, obj)

  message(sprintf(
    "Solved: %s | cost EUR %.2f | makespan day %.0f | %d variables | %d constraints | %.3f seconds.",
    result$solver$Quality,
    result$metrics[["EconomicCost"]],
    result$metrics[["Makespan"]],
    result$solver$Variables,
    result$solver$Constraints,
    result$solver$TotalSeconds
  ))

  figure_files <- save_praetor_emc_figures(result, output_dir, prefix)
  result_file <- file.path(output_dir, paste0(prefix, "_Results.xlsx"))
  write_praetor_emc_results(result, obj, result_file, figure_files)

  if (isTRUE(self_test)) {
    hard_failures <- result$verification$Check[
      result$verification$Severity == "HARD" & result$verification$Status == "CHECK"
    ]
    if (result$solver$Quality != "OPTIMAL" || length(hard_failures) > 0) {
      stop("SELF-TEST FAILED: ", paste(unique(hard_failures), collapse = "; "))
    }
    message("SELF-TEST PASSED: all applicable hard reference and internal integrity checks passed.")
  }

  message("Results workbook: ", result_file)
  message("Figures directory: ", output_dir)
  invisible(list(result = result, result_file = result_file, figure_files = figure_files))
}

print_usage <- function() {
  cat(
    "PRAETOR-EMC v", PRAETOR_EMC_VERSION, "\n",
    "Usage:\n",
    "  Rscript PRAETOR_EMC_Decision_Studio_FINAL_v1.4.2.R input.xlsx\n",
    "  Rscript PRAETOR_EMC_Decision_Studio_FINAL_v1.4.2.R --self-test input.xlsx\n",
    sep = ""
  )
}


# =============================================================================
# 9. PRAETOR-EMC Decision Studio — Shiny interface
# =============================================================================

detect_praetor_emc_script_path <- function() {
  expected_name <- "PRAETOR_EMC_Decision_Studio_FINAL_v1.4.2.R"

  # 1. Explicit environment override used by the standalone launcher.
  env_path <- Sys.getenv("PRAETOR_EMC_SCRIPT", unset = "")
  if (nzchar(env_path) && file.exists(env_path)) {
    return(normalizePath(env_path, mustWork = TRUE))
  }

  # 2. Rscript --file=... invocation.
  file_arg <- grep(
    "^--file=",
    commandArgs(trailingOnly = FALSE),
    value = TRUE
  )
  if (length(file_arg) > 0) {
    candidate <- sub("^--file=", "", file_arg[[1]])
    if (file.exists(candidate)) {
      return(normalizePath(candidate, mustWork = TRUE))
    }
  }

  # 3. Exact active/source document path from RStudio.
  if (
    identical(Sys.getenv("RSTUDIO", unset = "0"), "1") &&
      requireNamespace("rstudioapi", quietly = TRUE) &&
      rstudioapi::isAvailable()
  ) {
    rstudio_candidates <- character(0)

    source_context <- tryCatch(
      rstudioapi::getSourceEditorContext(),
      error = function(e) NULL
    )
    if (!is.null(source_context) && nzchar(source_context$path %||% "")) {
      rstudio_candidates <- c(rstudio_candidates, source_context$path)
    }

    active_context <- tryCatch(
      rstudioapi::getActiveDocumentContext(),
      error = function(e) NULL
    )
    if (!is.null(active_context) && nzchar(active_context$path %||% "")) {
      rstudio_candidates <- c(rstudio_candidates, active_context$path)
    }

    rstudio_candidates <- unique(rstudio_candidates)
    exact <- rstudio_candidates[
      file.exists(rstudio_candidates) &
        basename(rstudio_candidates) == expected_name
    ]
    if (length(exact) > 0) {
      return(normalizePath(exact[[1]], mustWork = TRUE))
    }

    existing <- rstudio_candidates[file.exists(rstudio_candidates)]
    if (length(existing) > 0) {
      return(normalizePath(existing[[1]], mustWork = TRUE))
    }
  }

  # 4. Source-frame path while source() is evaluating the script.
  frames <- rev(sys.frames())
  for (frame in frames) {
    candidate <- frame$ofile %||% ""
    if (length(candidate) > 0 && nzchar(as.character(candidate[[1]]))) {
      candidate <- as.character(candidate[[1]])
      if (file.exists(candidate)) {
        return(normalizePath(candidate, mustWork = TRUE))
      }
    }
  }

  # 5. Exact local candidates only; no expensive recursive search.
  local_candidates <- unique(c(
    file.path(getwd(), expected_name),
    file.path(dirname(getwd()), expected_name),
    file.path(path.expand("~/Downloads"), expected_name),
    file.path(path.expand("~/Documents"), expected_name),
    file.path(path.expand("~/Desktop"), expected_name)
  ))
  local_candidates <- local_candidates[file.exists(local_candidates)]
  if (length(local_candidates) > 0) {
    return(normalizePath(local_candidates[[1]], mustWork = TRUE))
  }

  NA_character_
}

PRAETOR_EMC_SCRIPT_PATH <- detect_praetor_emc_script_path()

PRAETOR_EMC_APP_DIR <- if (
  length(PRAETOR_EMC_SCRIPT_PATH) == 1 &&
    !is.na(PRAETOR_EMC_SCRIPT_PATH) &&
    nzchar(PRAETOR_EMC_SCRIPT_PATH)
) {
  dirname(PRAETOR_EMC_SCRIPT_PATH)
} else {
  normalizePath(getwd(), mustWork = FALSE)
}

find_benchmark_workbook <- function() {
  candidates <- unique(c(
    file.path(PRAETOR_EMC_APP_DIR, "..", "data", "PRAETOR_EMC_Case_Study_Input_v1.4.2.xlsx"),
    file.path(
      PRAETOR_EMC_APP_DIR,
      "PRAETOR_EMC_Case_Study_Input_v1.4.2.xlsx"
    ),
    if (
      length(PRAETOR_EMC_SCRIPT_PATH) == 1 &&
        !is.na(PRAETOR_EMC_SCRIPT_PATH)
    ) {
      file.path(
        dirname(PRAETOR_EMC_SCRIPT_PATH),
        "PRAETOR_EMC_Case_Study_Input_v1.4.2.xlsx"
      )
    } else {
      NA_character_
    },
    file.path(
      getwd(),
      "PRAETOR_EMC_Case_Study_Input_v1.4.2.xlsx"
    )
  ))
  candidates <- candidates[!is.na(candidates)]
  hit <- candidates[file.exists(candidates)]
  if (length(hit) == 0) NA_character_ else normalizePath(hit[[1]], mustWork = TRUE)
}

praetor_emc_dt <- function(data, page_length = 12, digits = 3) {
  data <- excel_safe(data)
  if (ncol(data) == 0) {
    data <- data.frame(Information = "No rows are available for this output.", stringsAsFactors = FALSE)
  }
  numeric_cols <- names(data)[vapply(data, is.numeric, logical(1))]
  out <- DT::datatable(
    data,
    extensions = c("Buttons"),
    options = list(
      scrollX = TRUE,
      pageLength = page_length,
      dom = "Bfrtip",
      buttons = c("copy", "csv"),
      lengthMenu = c(10, 25, 50, 100)
    ),
    rownames = FALSE,
    class = "stripe hover compact"
  )
  if (length(numeric_cols) > 0) {
    out <- DT::formatRound(out, numeric_cols, digits = digits)
  }
  out
}

metric_card <- function(icon_name, title, value, subtitle, accent = "#1F4E79") {
  div(
    class = "metric-card",
    style = paste0("border-top:4px solid ", accent, ";"),
    div(class = "metric-icon", icon(icon_name)),
    div(class = "metric-title", title),
    div(class = "metric-value", value),
    div(class = "metric-subtitle", subtitle)
  )
}

viz_card <- function(...) div(class = "viz-card", ...)

app_css <- "
body {
  background:#F4F7FB;
  font-family:'Inter','Aptos','Segoe UI',Arial,sans-serif;
  color:#102A43;
}
.container-fluid { max-width:1920px; }
.hero {
  background:linear-gradient(135deg,#071C33 0%,#17365D 52%,#0E7490 100%);
  color:#fff; border-radius:22px; padding:24px 28px;
  box-shadow:0 14px 34px rgba(7,28,51,.24);
}
.app-title { font-weight:850; color:#fff; margin:0; letter-spacing:-.3px; }
.app-subtitle { color:#D7E8F7; font-size:14px; margin-top:7px; max-width:1180px; }
.status-pill {
  display:inline-block; padding:6px 10px; border-radius:999px;
  background:rgba(255,255,255,.12); color:#fff; font-weight:700;
  font-size:11px; margin:10px 5px 0 0; border:1px solid rgba(255,255,255,.18);
}
.well {
  background:#fff; border:1px solid #D9E2EC; border-radius:16px;
  box-shadow:0 5px 18px rgba(16,42,67,.07);
}
.metric-card {
  background:#fff; border-radius:18px; padding:17px; margin-bottom:15px;
  box-shadow:0 7px 22px rgba(16,42,67,.09); min-height:132px;
  border:1px solid #E6EEF7;
}
.metric-icon { float:right; color:#829AB1; font-size:25px; }
.metric-title {
  color:#52606D; font-size:11px; text-transform:uppercase;
  font-weight:800; letter-spacing:.8px;
}
.metric-value { color:#102A43; font-size:27px; font-weight:850; margin-top:8px; line-height:1.1; }
.metric-subtitle { color:#627D98; font-size:12px; margin-top:7px; }
.viz-card {
  background:#fff; border:1px solid #D9E2EC; border-radius:18px;
  padding:17px; margin-bottom:18px; box-shadow:0 7px 22px rgba(16,42,67,.07);
}
.help-box {
  background:#EEF6FA; border-left:5px solid #0E7490;
  padding:14px 15px; border-radius:11px; color:#334E68;
}
.warning-box {
  background:#FFF8E6; border-left:5px solid #D97706;
  padding:14px 15px; border-radius:11px; color:#7C2D12;
}
.success-box {
  background:#ECFDF5; border-left:5px solid #15803D;
  padding:14px 15px; border-radius:11px; color:#14532D;
}
.control-label { font-weight:700; color:#243B53; }
.nav-tabs > li > a { font-weight:700; }
.btn-primary { background:#17365D; border-color:#17365D; }
.btn-success { background:#15803D; border-color:#15803D; }
.small-muted { color:#D7E8F7; font-size:12px; }
.hero .checkbox label { color:#FFFFFF; font-weight:700; }
body.dark-mode { background:#090F1C; color:#E5E7EB; }
body.dark-mode .hero { background:linear-gradient(135deg,#020617 0%,#0F172A 58%,#075985 100%); }
body.dark-mode .well,
body.dark-mode .metric-card,
body.dark-mode .viz-card { background:#111827; border-color:#334155; box-shadow:0 7px 24px rgba(0,0,0,.34); }
body.dark-mode .metric-title,
body.dark-mode .metric-subtitle,
body.dark-mode .metric-icon { color:#94A3B8; }
body.dark-mode .metric-value { color:#F8FAFC; }
body.dark-mode .help-box { background:#0F172A; border-left-color:#38BDF8; color:#DBEAFE; }
body.dark-mode .warning-box { background:#1C1917; color:#FED7AA; }
body.dark-mode .success-box { background:#052E2B; color:#A7F3D0; }
body.dark-mode .nav-tabs > li > a { background:#0F172A; color:#CBD5E1; border-color:#334155; }
body.dark-mode .nav-tabs > li.active > a { background:#1E293B; color:#FFFFFF; border-color:#475569; }
body.dark-mode .form-control,
body.dark-mode input,
body.dark-mode textarea,
body.dark-mode select { background:#0F172A !important; color:#E5E7EB !important; border-color:#475569 !important; }
body.dark-mode .control-label { color:#CBD5E1; }
body.dark-mode .dataTables_wrapper,
body.dark-mode table.dataTable,
body.dark-mode .dataTables_info,
body.dark-mode .dataTables_length,
body.dark-mode .dataTables_filter,
body.dark-mode .paginate_button { color:#E5E7EB !important; }
body.dark-mode table.dataTable tbody tr { background-color:#111827 !important; color:#E5E7EB !important; }
body.dark-mode table.dataTable thead th { background-color:#1E293B !important; color:#F8FAFC !important; }
"

ui <- fluidPage(
  theme = shinythemes::shinytheme("flatly"),
  tags$head(
    tags$meta(name = "viewport", content = "width=device-width, initial-scale=1"),
    tags$style(HTML(app_css)),
    tags$script(HTML("
      Shiny.addCustomMessageHandler('toggleDarkMode', function(enabled) {
        $('body').toggleClass('dark-mode', enabled);
      });
      Shiny.addCustomMessageHandler('closeStandaloneWindow', function(message) {
        window.open('', '_self');
        window.close();
      });
    "))
  ),
  br(),
  div(
    class = "hero",
    fluidRow(
      column(
        9,
        h2(class = "app-title", tagList(icon("route"), " PRAETOR-EMC Decision Studio")),
        div(
          class = "app-subtitle",
          "Entropy-calibrated, interval-robust multicriteria military deployment planning with contractor sourcing, strategic-lift allocation, operational scheduling and post-solution audit."
        ),
        div(
          span(class = "status-pill", tagList(icon("project-diagram"), " HB–POE–POD–FD routing")),
          span(class = "status-pill", tagList(icon("file-contract"), " HB and AOO contracting")),
          span(class = "status-pill", tagList(icon("balance-scale"), " entropy-calibrated MCDM")),
          span(class = "status-pill", tagList(icon("shield-alt"), " robust MILP")),
          span(class = "status-pill", tagList(icon("check-double"), " auditable outputs"))
        )
      ),
      column(
        3, align = "right", br(),
        checkboxInput("darkMode", "Black mode", value = FALSE),
        actionButton(
          "closeApp", "Close application",
          icon = icon("power-off"),
          class = "btn-danger btn-sm",
          style = "margin-bottom:8px;"
        ),
        br(),
        tags$span(
          class = "small-muted",
          tagList(
            icon("flask"),
            paste0(" research platform v", PRAETOR_EMC_VERSION),
            " | ",
            uiOutput("engineState", inline = TRUE)
          )
        )
      )
    )
  ),
  br(),
  tabsetPanel(
    id = "mainTabs",
    tabPanel(
      title = tagList(icon("tachometer-alt"), " Command Overview"),
      br(),
      fluidRow(
        column(3, uiOutput("cardStatus")),
        column(3, uiOutput("cardCost")),
        column(3, uiOutput("cardMakespan")),
        column(3, uiOutput("cardEta"))
      ),
      fluidRow(
        column(7, viz_card(plotOutput("plotGanttOverview", height = "420px"))),
        column(5, viz_card(plotOutput("plotWeightsOverview", height = "420px")))
      ),
      fluidRow(
        column(12, viz_card(plotOutput("plotNetworkOverview", height = "590px")))
      ),
      fluidRow(column(12, viz_card(DTOutput("tableScheduleOverview"))))
    ),
    tabPanel(
      title = tagList(icon("sliders-h"), " Data & Controls"),
      br(),
      sidebarLayout(
        sidebarPanel(
          width = 3,
          fileInput(
            "file", "Upload PRAETOR-EMC input workbook",
            accept = c(".xlsx")
          ),
          actionButton(
            "run", "Run PRAETOR-EMC",
            icon = icon("play"), class = "btn-primary", width = "100%"
          ),
          br(), br(),
          downloadButton(
            "downloadCase", "Download benchmark input",
            class = "btn-info", style = "width:100%;"
          ),
          hr(),
          numericInput("gammaDemand", "Demand robustness ΓD", 0.40, min = 0, max = 1, step = 0.05),
          numericInput("gammaTime", "Travel-time robustness ΓT", 0.35, min = 0, max = 1, step = 0.05),
          numericInput("gammaCapacity", "Capacity robustness ΓC", 0.30, min = 0, max = 1, step = 0.05),
          numericInput("contractorShare", "Maximum single-contractor share", 0.65, min = 0.05, max = 1, step = 0.05),
          checkboxInput("allowShortage", "Permit penalized shortages", FALSE),
          hr(),
          numericInput("entropyFloor", "Entropy-weight floor", 0.01, min = 0.0001, max = 0.20, step = 0.005),
          numericInput("augmentationRho", "Tchebycheff augmentation ρ", 0.02, min = 0, max = 0.50, step = 0.01),
          numericInput("readinessMeanWeight", "Mean-readiness weight", 0.25, min = 0, max = 2, step = 0.05),
          numericInput("securityBlend", "Security-risk blend", 0.55, min = 0, max = 1, step = 0.05),
          hr(),
          h5("Operational data multipliers"),
          numericInput("itemWeightMultiplier", "Cargo weight multiplier", 1.00, min = 0.10, max = 3, step = 0.05),
          numericInput("itemVolumeMultiplier", "Cargo volume multiplier", 1.00, min = 0.10, max = 3, step = 0.05),
          numericInput("travelTimeMultiplier", "Route-time multiplier", 1.00, min = 0.10, max = 3, step = 0.05),
          numericInput("stuWeightCapacityMultiplier", "STU weight-capacity multiplier", 1.00, min = 0.10, max = 3, step = 0.05),
          numericInput("stuVolumeCapacityMultiplier", "STU volume-capacity multiplier", 1.00, min = 0.10, max = 3, step = 0.05),
          hr(),
          h5("Doctrine weights"),
          numericInput("weightCOST", "COST", 0.30, min = 0, max = 1, step = 0.05),
          numericInput("weightREADINESS", "READINESS", 0.25, min = 0, max = 1, step = 0.05),
          numericInput("weightEXPOSURE", "EXPOSURE", 0.20, min = 0, max = 1, step = 0.05),
          numericInput("weightDEPENDENCE", "DEPENDENCE", 0.15, min = 0, max = 1, step = 0.05),
          numericInput("weightLIFT", "LIFT", 0.10, min = 0, max = 1, step = 0.05),
          hr(),
          numericInput("anchorTime", "Initial time per anchor stage (s)", 20, min = 1, max = 600, step = 5),
          numericInput("anchorRetryTime", "Retry time for non-optimal anchor (s)", 90, min = 1, max = 3600, step = 10),
          numericInput("anchorMaxRetries", "Maximum automatic anchor retries", 1, min = 0, max = 5, step = 1),
          checkboxInput("requireOptimalAnchors", "Require solver-accepted payoff anchors", TRUE),
          numericInput("solverTime", "Final solve time limit (s)", 60, min = 1, max = 3600, step = 10),
          numericInput("mipGapPercent", "Accepted MIP gap (%)", 0.01, min = 0, max = 10, step = 0.01)
        ),
        mainPanel(
          width = 9,
          uiOutput("solverNotice"),
          br(),
          div(
            class = "help-box",
            strong(tagList(icon("info-circle"), " Workflow: ")),
            "Load an input workbook, adjust robustness and multicriteria controls if required, and press Run PRAETOR-EMC. The engine computes strict criterion ideals, refines every payoff anchor in a fixed order over the remaining criteria, uses an integer contractor-dependence epigraph, derives Shannon-entropy weights, integrates them with doctrine weights and solves the final augmented Tchebycheff MILP."
          ),
          br(),
          tabsetPanel(
            tabPanel("Input summary", br(), DTOutput("tableInputSummary")),
            tabPanel("Criteria", br(), DTOutput("tableInputCriteria")),
            tabPanel("Transportation parts", br(), DTOutput("tableInputParts")),
            tabPanel("Requirements", br(), DTOutput("tableInputRequirements")),
            tabPanel("Routes", br(), DTOutput("tableInputRoutes")),
            tabPanel("STU types", br(), DTOutput("tableInputSTU")),
            tabPanel("Contractors", br(), DTOutput("tableInputContractors")),
            tabPanel("Offers", br(), DTOutput("tableInputOffers")),
            tabPanel("Sensitivity scenarios", br(), DTOutput("tableInputSensitivity"))
          )
        )
      )
    ),
    tabPanel(
      title = tagList(icon("calendar-alt"), " Deployment"),
      br(),
      viz_card(plotOutput("plotGantt", height = "500px")),
      viz_card(plotOutput("plotNetwork", height = "640px")),
      viz_card(DTOutput("tableSchedule")),
      viz_card(DTOutput("tableTimelineAudit"))
    ),
    tabPanel(
      title = tagList(icon("balance-scale"), " Entropy & Criteria"),
      br(),
      fluidRow(
        column(6, viz_card(plotOutput("plotWeights", height = "470px"))),
        column(6, viz_card(plotOutput("plotRegrets", height = "470px")))
      ),
      viz_card(DTOutput("tableCriteria")),
      viz_card(DTOutput("tablePayoff"))
    ),
    tabPanel(
      title = tagList(icon("file-contract"), " Contracting & Cargo"),
      br(),
      fluidRow(
        column(6, viz_card(plotOutput("plotContractorEntropy", height = "570px"))),
        column(6, viz_card(plotOutput("plotCost", height = "570px")))
      ),
      fluidRow(
        column(6, viz_card(DTOutput("tableProcurement"))),
        column(6, viz_card(DTOutput("tableCargo")))
      ),
      viz_card(DTOutput("tableContractorEntropy")),
      viz_card(DTOutput("tableRequirementAudit"))
    ),
    tabPanel(
      title = tagList(icon("shield-alt"), " Capacity & Verification"),
      br(),
      fluidRow(
        column(4, uiOutput("cardFeasibility")),
        column(4, uiOutput("cardVerification")),
        column(4, uiOutput("cardShortage"))
      ),
      fluidRow(
        column(5, viz_card(DTOutput("tableFeasibility"))),
        column(7, viz_card(DTOutput("tableVerification")))
      ),
      viz_card(DTOutput("tableBenchmarkProfile")),
      fluidRow(
        column(6, viz_card(DTOutput("tableLiftAudit"))),
        column(6, viz_card(DTOutput("tableContractorAudit")))
      ),
      viz_card(DTOutput("tableCapacityAudit"))
    ),
    tabPanel(
      title = tagList(icon("chart-line"), " Sensitivity Analysis"),
      br(),
      sidebarLayout(
        sidebarPanel(
          width = 3,
          selectInput(
            "sensitivitySource", "Scenario source",
            choices = c(
              "Workbook scenarios" = "WORKBOOK",
              "One-at-a-time sweep" = "OAT"
            )
          ),
          selectInput(
            "sensitivityMode", "Calibration mode",
            choices = c(
              "Full recalibration (scientifically preferred)" = "FULL",
              "Fixed baseline payoff/entropy (fast exploratory)" = "FIXED_BASELINE"
            )
          ),
          uiOutput("sensitivityScenarioSelector"),
          conditionalPanel(
            condition = "input.sensitivitySource == 'OAT'",
            selectInput(
              "sensitivityParameter", "Parameter to sweep",
              choices = c(
                "Cargo weight multiplier" = "ItemWeightMultiplier",
                "Cargo volume multiplier" = "ItemVolumeMultiplier",
                "Route-time multiplier" = "TravelTimeMultiplier",
                "STU weight-capacity multiplier" = "STUWeightCapacityMultiplier",
                "STU volume-capacity multiplier" = "STUVolumeCapacityMultiplier",
                "Demand robustness ΓD" = "GammaDemand",
                "Travel-time robustness ΓT" = "GammaTime",
                "Capacity robustness ΓC" = "GammaCapacity",
                "Maximum contractor share" = "ContractorShareLimit",
                "Doctrine weight: COST" = "COSTWeight",
                "Doctrine weight: READINESS" = "READINESSWeight",
                "Doctrine weight: EXPOSURE" = "EXPOSUREWeight",
                "Doctrine weight: DEPENDENCE" = "DEPENDENCEWeight",
                "Doctrine weight: LIFT" = "LIFTWeight"
              )
            ),
            numericInput("sensitivityMin", "Minimum", 0.90, step = 0.05),
            numericInput("sensitivityMax", "Maximum", 1.10, step = 0.05),
            numericInput("sensitivityPoints", "Number of points", 5, min = 2, max = 12, step = 1)
          ),
          actionButton(
            "runSensitivity", "Run sensitivity analysis",
            icon = icon("project-diagram"),
            class = "btn-primary", width = "100%"
          ),
          br(), br(),
          div(
            class = "help-box",
            strong("FULL mode "),
            "rebuilds the deterministic payoff matrix and entropy weights in every scenario. FIXED_BASELINE is faster but is intended only for exploratory comparison."
          )
        ),
        mainPanel(
          width = 9,
          uiOutput("sensitivityNotice"),
          fluidRow(
            column(7, viz_card(plotOutput("plotSensitivityNormalized", height = "460px"))),
            column(5, viz_card(plotOutput("plotSensitivityTradeoff", height = "460px")))
          ),
          viz_card(plotOutput("plotSensitivityWeights", height = "430px")),
          tabsetPanel(
            tabPanel("Scenario summary", br(), DTOutput("tableSensitivitySummary")),
            tabPanel("Route stability", br(), DTOutput("tableSensitivityRoutes")),
            tabPanel("Criterion weights", br(), DTOutput("tableSensitivityWeights")),
            tabPanel("Errors", br(), DTOutput("tableSensitivityErrors"))
          )
        )
      )
    ),
    tabPanel(
      title = tagList(icon("download"), " Export"),
      br(),
      fluidRow(
        column(
          5,
          viz_card(
            h4("Export the complete auditable result package"),
            p(
              "The generated Excel workbook contains the optimized schedule, payoff matrix, entropy and integrated weights, normalized regrets, cargo and procurement plans, STU allocation, cost decomposition, contractor-sourcing entropy and all feasibility checks."
            ),
            uiOutput("exportActions")
          )
        ),
        column(7, uiOutput("exportStatus"))
      )
    )
  )
)

server <- function(input, output, session) {
  session_export_dir <- tempfile("praetor_emc_export_session_")
  dir.create(session_export_dir, recursive = TRUE, showWarnings = FALSE)

  session$onSessionEnded(function() {
    unlink(session_export_dir, recursive = TRUE, force = TRUE)
    shiny::stopApp()
  })

  rv <- reactiveValues(
    input = NULL,
    result = NULL,
    solution = NULL,
    error = NULL,
    running = FALSE,
    export_file = NULL,
    export_name = NULL,
    export_error = NULL,
    export_ready = FALSE,
    export_bytes = NA_real_,
    export_engine = NULL,
    export_running = FALSE,
    sensitivity = NULL,
    sensitivity_running = FALSE,
    engine_state = "READY"
  )

  clear_export_cache <- function() {
    if (!is.null(rv$export_file) && file.exists(rv$export_file)) {
      unlink(rv$export_file, force = TRUE)
    }
    figure_dirs <- list.dirs(
      session_export_dir, recursive = FALSE, full.names = TRUE
    )
    if (length(figure_dirs) > 0) {
      unlink(figure_dirs, recursive = TRUE, force = TRUE)
    }
    rv$export_file <- NULL
    rv$export_name <- NULL
    rv$export_error <- NULL
    rv$export_ready <- FALSE
    rv$export_bytes <- NA_real_
    rv$export_engine <- NULL
    rv$export_running <- FALSE
    invisible(TRUE)
  }

  prepare_export_cache <- function(result, obj, sensitivity = NULL) {
    clear_export_cache()

    stamp <- format(Sys.time(), "%Y%m%d_%H%M%S")
    export_name <- paste0(
      "PRAETOR_EMC_v", PRAETOR_EMC_VERSION,
      "_Results_", stamp, ".xlsx"
    )
    export_file <- file.path(session_export_dir, export_name)

    export_result <- write_praetor_emc_results(
      result = result,
      obj = obj,
      file = export_file,
      figure_files = NULL,
      sensitivity = sensitivity
    )

    if (!file.exists(export_file) || file.info(export_file)$size < 5000) {
      stop("The cached Excel export was not created correctly.")
    }

    list(
      file = normalizePath(export_file, mustWork = TRUE),
      name = export_name,
      bytes = unname(file.info(export_file)$size),
      exporter = export_result$exporter
    )
  }

  observeEvent(input$darkMode, {
    session$sendCustomMessage("toggleDarkMode", isTRUE(input$darkMode))
  }, ignoreNULL = FALSE)

  load_case <- function(path, display_name = basename(path)) {
    obj <- read_praetor_emc_workbook(path)
    obj$name <- display_name
    clear_export_cache()
    rv$input <- obj
    rv$result <- NULL
    rv$solution <- NULL
    rv$sensitivity <- NULL
    rv$error <- NULL
    rv$engine_state <- "READY"

    updateNumericInput(session, "gammaDemand", value = setting_num(obj$settings, "GammaDemand", 0.40))
    updateNumericInput(session, "gammaTime", value = setting_num(obj$settings, "GammaTime", 0.35))
    updateNumericInput(session, "gammaCapacity", value = setting_num(obj$settings, "GammaCapacity", 0.30))
    updateNumericInput(session, "contractorShare", value = setting_num(obj$settings, "ContractorShareLimit", 0.65))
    updateCheckboxInput(session, "allowShortage", value = setting_num(obj$settings, "AllowShortage", 0) > 0.5)
    updateNumericInput(session, "entropyFloor", value = setting_num(obj$settings, "EntropyWeightFloor", 0.01))
    updateNumericInput(session, "augmentationRho", value = setting_num(obj$settings, "AugmentationRho", 0.02))
    updateNumericInput(session, "readinessMeanWeight", value = setting_num(obj$settings, "ReadinessMeanWeight", 0.25))
    updateNumericInput(session, "securityBlend", value = setting_num(obj$settings, "ContractorSecurityBlend", 0.55))
    updateNumericInput(session, "anchorTime", value = setting_num(obj$settings, "AnchorTimeLimit", 20))
    updateNumericInput(session, "anchorRetryTime", value = setting_num(obj$settings, "AnchorRetryTimeLimit", 90))
    updateNumericInput(session, "anchorMaxRetries", value = setting_num(obj$settings, "AnchorMaxRetries", 1))
    updateCheckboxInput(session, "requireOptimalAnchors", value = setting_num(obj$settings, "RequireOptimalAnchors", 1) > 0.5)
    updateNumericInput(session, "solverTime", value = setting_num(obj$settings, "SolverTimeLimit", 60))
    updateNumericInput(session, "mipGapPercent", value = 100 * setting_num(obj$settings, "MIPGap", 0.0001))
    updateNumericInput(session, "itemWeightMultiplier", value = 1)
    updateNumericInput(session, "itemVolumeMultiplier", value = 1)
    updateNumericInput(session, "travelTimeMultiplier", value = 1)
    updateNumericInput(session, "stuWeightCapacityMultiplier", value = 1)
    updateNumericInput(session, "stuVolumeCapacityMultiplier", value = 1)
    active_criteria <- obj$data$Criteria[obj$data$Criteria$Active > 0.5, , drop = FALSE]
    for (id in c("COST", "READINESS", "EXPOSURE", "DEPENDENCE", "LIFT")) {
      value <- active_criteria$SubjectiveWeight[active_criteria$CriterionID == id]
      if (length(value) == 1) updateNumericInput(session, paste0("weight", id), value = value)
    }
    invisible(obj)
  }

  session$onFlushed(function() {
    benchmark <- find_benchmark_workbook()
    if (!is.na(benchmark)) {
      tryCatch(
        load_case(benchmark, basename(benchmark)),
        error = function(e) rv$error <- conditionMessage(e)
      )
    }
  }, once = TRUE)

  observeEvent(input$file, {
    req(input$file$datapath)
    tryCatch({
      load_case(input$file$datapath, input$file$name)
      showNotification("PRAETOR-EMC workbook loaded and validated.", type = "message", duration = 4)
    }, error = function(e) {
      clear_export_cache()
      rv$input <- NULL
      rv$result <- NULL
      rv$solution <- NULL
      rv$error <- conditionMessage(e)
      rv$engine_state <- "ERROR"
      showNotification(rv$error, type = "error", duration = NULL)
    })
  })

  observeEvent(input$run, {
    req(rv$input)
    if (isTRUE(rv$running) || isTRUE(rv$export_running) || isTRUE(rv$sensitivity_running)) return(invisible(NULL))

    clear_export_cache()
    rv$sensitivity <- NULL
    rv$running <- TRUE
    rv$engine_state <- "SOLVING"
    rv$error <- NULL
    on.exit({
      rv$running <- FALSE
      if (identical(rv$engine_state, "SOLVING")) rv$engine_state <- "IDLE"
    }, add = TRUE)

    withProgress(message = "Solving PRAETOR-EMC...", value = 0, {
      ans <- tryCatch({
        incProgress(0.08, detail = "Building the robust sparse MILP")
        overrides <- list(
          gamma_demand = input$gammaDemand,
          gamma_time = input$gammaTime,
          gamma_capacity = input$gammaCapacity,
          contractor_share = input$contractorShare,
          allow_shortage = as.numeric(isTRUE(input$allowShortage)),
          entropy_floor = input$entropyFloor,
          augmentation_rho = input$augmentationRho,
          readiness_mean_weight = input$readinessMeanWeight,
          security_blend = input$securityBlend,
          item_weight_multiplier = input$itemWeightMultiplier,
          item_volume_multiplier = input$itemVolumeMultiplier,
          travel_time_multiplier = input$travelTimeMultiplier,
          stu_weight_capacity_multiplier = input$stuWeightCapacityMultiplier,
          stu_volume_capacity_multiplier = input$stuVolumeCapacityMultiplier,
          doctrine_weights = c(
            COST = input$weightCOST,
            READINESS = input$weightREADINESS,
            EXPOSURE = input$weightEXPOSURE,
            DEPENDENCE = input$weightDEPENDENCE,
            LIFT = input$weightLIFT
          ),
          calibration_time_limit = input$anchorTime,
          anchor_time_limit = input$anchorTime,
          anchor_retry_time_limit = input$anchorRetryTime,
          anchor_max_retries = input$anchorMaxRetries,
          require_optimal_anchors = as.numeric(isTRUE(input$requireOptimalAnchors)),
          solver_time_limit = input$solverTime,
          mip_gap = input$mipGapPercent / 100
        )
        incProgress(0.25, detail = "Computing ideals and tolerance-refined payoff anchors")
        solution <- solve_praetor_emc(rv$input, overrides)
        incProgress(0.82, detail = "Reconstructing schedules, entropy metrics and audits")
        result <- assemble_praetor_emc_result(solution, rv$input)
        list(solution = solution, result = result)
      }, error = function(e) {
        rv$error <- conditionMessage(e)
        NULL
      })
      if (!is.null(ans)) {
        rv$solution <- ans$solution
        rv$result <- ans$result
      }
    })

    if (is.null(rv$result)) {
      rv$engine_state <- "ERROR"
      showNotification(
        rv$error %||% "PRAETOR-EMC computation failed.",
        type = "error", duration = NULL
      )
    } else {
      rv$engine_state <- "IDLE"
      showNotification(
        sprintf(
          "PRAETOR-EMC computation completed: %s in %.2f seconds. The engine is now idle.",
          rv$result$solver$Quality,
          rv$result$solver$TotalSeconds
        ),
        type = "message", duration = 8
      )
    }
  })

  observeEvent(input$prepareExport, {
    req(rv$result, rv$input)
    if (isTRUE(rv$running) || isTRUE(rv$export_running)) return(invisible(NULL))

    rv$export_running <- TRUE
    rv$engine_state <- "EXPORTING"
    rv$export_error <- NULL
    on.exit({
      rv$export_running <- FALSE
      if (identical(rv$engine_state, "EXPORTING")) rv$engine_state <- "IDLE"
    }, add = TRUE)

    export_info <- tryCatch(
      withProgress(
        message = "Preparing validated Excel result package...",
        value = 0,
        {
          incProgress(0.12, detail = "Rendering publication-quality figures")
          info <- prepare_export_cache(rv$result, rv$input, rv$sensitivity)
          incProgress(0.88, detail = "Validating XLSX structure and archive integrity")
          info
        }
      ),
      error = function(e) {
        rv$export_error <- conditionMessage(e)
        NULL
      }
    )

    if (is.null(export_info)) {
      rv$export_ready <- FALSE
      rv$engine_state <- "ERROR"
      showNotification(
        paste0("Excel preparation failed: ", rv$export_error),
        type = "error", duration = NULL
      )
    } else {
      rv$export_file <- export_info$file
      rv$export_name <- export_info$name
      rv$export_bytes <- export_info$bytes
      rv$export_engine <- export_info$exporter
      rv$export_ready <- TRUE
      rv$export_error <- NULL
      rv$engine_state <- "IDLE"

      showNotification(
        sprintf(
          "Validated Excel export prepared successfully (%.2f MB, %s). The engine is idle.",
          rv$export_bytes / 1024^2,
          rv$export_engine
        ),
        type = "message", duration = 8
      )
    }
  }, ignoreInit = TRUE)

  observeEvent(input$closeApp, {
    session$sendCustomMessage("closeStandaloneWindow", TRUE)
    session$onFlushed(function() {
      unlink(session_export_dir, recursive = TRUE, force = TRUE)
      shiny::stopApp()
    }, once = TRUE)
  }, ignoreInit = TRUE)

  input_summary <- reactive({
    req(rv$input)
    d <- rv$input$data
    data.frame(
      Entity = c(
        "Active criteria", "Transportation parts", "Requirements",
        "Candidate routes", "Shared arcs", "POE/POD nodes",
        "STU types", "Contractors", "Contractor offers"
      ),
      Count = c(
        sum(d$Criteria$Active > 0.5),
        nrow(d$TransportationParts),
        nrow(d$Requirements),
        sum(d$Routes$Active > 0.5),
        sum(d$Arcs$Active > 0.5),
        sum(d$NodeCapacities$Active > 0.5),
        sum(d$STUTypes$Active > 0.5),
        sum(d$Contractors$Active > 0.5),
        sum(d$ContractorOffers$Active > 0.5)
      ),
      stringsAsFactors = FALSE
    )
  })

  output$sensitivityScenarioSelector <- renderUI({
    req(rv$input)
    if (!identical(input$sensitivitySource, "WORKBOOK")) return(NULL)
    scenarios <- rv$input$data$SensitivityScenarios %||% data.frame()
    if (nrow(scenarios) == 0) {
      return(div(class = "warning-box", "No workbook scenarios are available."))
    }
    active <- scenarios$ScenarioID[scenarios$Active > 0.5]
    selectInput(
      "selectedSensitivityScenarios",
      "Workbook scenarios",
      choices = setNames(scenarios$ScenarioID, scenarios$ScenarioName),
      selected = active,
      multiple = TRUE
    )
  })

  observeEvent(input$runSensitivity, {
    req(rv$input, rv$solution, rv$result)
    if (isTRUE(rv$running) || isTRUE(rv$export_running) || isTRUE(rv$sensitivity_running)) {
      return(invisible(NULL))
    }

    scenario_table <- tryCatch({
      if (identical(input$sensitivitySource, "WORKBOOK")) {
        scenarios <- rv$input$data$SensitivityScenarios %||% data.frame()
        selected <- input$selectedSensitivityScenarios %||% character(0)
        scenarios <- scenarios[scenarios$ScenarioID %in% selected, , drop = FALSE]
        if (nrow(scenarios) == 0) stop("Select at least one workbook sensitivity scenario.")
        scenarios$AnalysisMode <- input$sensitivityMode
        scenarios
      } else {
        baseline_weights <- setNames(
          rv$result$criterion_performance$SubjectiveWeight,
          rv$result$criterion_performance$CriterionID
        )
        oat <- generate_oat_scenarios(
          input$sensitivityParameter,
          input$sensitivityMin,
          input$sensitivityMax,
          input$sensitivityPoints,
          baseline_weights
        )
        oat$AnalysisMode <- input$sensitivityMode
        oat
      }
    }, error = function(e) e)

    if (inherits(scenario_table, "error")) {
      showNotification(conditionMessage(scenario_table), type = "error", duration = NULL)
      return(invisible(NULL))
    }

    rv$sensitivity_running <- TRUE
    rv$engine_state <- "SENSITIVITY"
    on.exit({
      rv$sensitivity_running <- FALSE
      if (identical(rv$engine_state, "SENSITIVITY")) rv$engine_state <- "IDLE"
    }, add = TRUE)

    analysis <- tryCatch(
      withProgress(message = "Running sensitivity analysis...", value = 0, {
        run_praetor_emc_sensitivity(
          rv$input,
          rv$solution,
          scenario_table,
          default_mode = input$sensitivityMode,
          progress_callback = function(i, n, name) {
            setProgress(
              value = (i - 1) / max(1, n),
              detail = paste0("Scenario ", i, "/", n, ": ", name)
            )
          }
        )
      }),
      error = function(e) e
    )

    if (inherits(analysis, "error")) {
      rv$engine_state <- "ERROR"
      showNotification(
        paste0("Sensitivity analysis failed: ", conditionMessage(analysis)),
        type = "error", duration = NULL
      )
    } else {
      rv$sensitivity <- analysis
      clear_export_cache()
      rv$engine_state <- "IDLE"
      showNotification(
        sprintf(
          "Sensitivity analysis completed: %d successful scenario(s), %d error(s).",
          nrow(analysis$summary), nrow(analysis$errors)
        ),
        type = "message", duration = 8
      )
    }
  }, ignoreInit = TRUE)

  output$sensitivityNotice <- renderUI({
    if (is.null(rv$result)) {
      return(div(class = "warning-box", strong("Run the baseline model first.")))
    }
    if (isTRUE(rv$sensitivity_running)) {
      return(div(class = "warning-box", strong("Sensitivity analysis is running.")))
    }
    if (is.null(rv$sensitivity)) {
      return(div(
        class = "help-box",
        strong("Ready. "),
        "Choose workbook scenarios or an OAT sweep. FULL mode recalibrates the payoff matrix and entropy weights in every scenario."
      ))
    }
    div(
      class = "success-box",
      strong("Sensitivity analysis complete. "),
      paste0(
        nrow(rv$sensitivity$summary), " successful scenario(s); ",
        nrow(rv$sensitivity$errors), " error(s). Results will be included in the Excel export."
      )
    )
  })

  output$plotSensitivityNormalized <- renderPlot({
    req(rv$sensitivity)
    plot_sensitivity_normalized(rv$sensitivity, isTRUE(input$darkMode))
  })
  output$plotSensitivityTradeoff <- renderPlot({
    req(rv$sensitivity)
    plot_sensitivity_tradeoff(rv$sensitivity, isTRUE(input$darkMode))
  })
  output$plotSensitivityWeights <- renderPlot({
    req(rv$sensitivity)
    plot_sensitivity_weights(rv$sensitivity, isTRUE(input$darkMode))
  })
  output$tableSensitivitySummary <- renderDT({
    req(rv$sensitivity)
    praetor_emc_dt(rv$sensitivity$summary, 20)
  })
  output$tableSensitivityRoutes <- renderDT({
    req(rv$sensitivity)
    praetor_emc_dt(rv$sensitivity$routes, 30)
  })
  output$tableSensitivityWeights <- renderDT({
    req(rv$sensitivity)
    praetor_emc_dt(rv$sensitivity$weights, 30)
  })
  output$tableSensitivityErrors <- renderDT({
    req(rv$sensitivity)
    praetor_emc_dt(rv$sensitivity$errors, 20)
  })

  output$engineState <- renderUI({
    state <- rv$engine_state %||% "READY"
    labels <- c(
      READY = "ready",
      SOLVING = "solving",
      EXPORTING = "preparing export",
      SENSITIVITY = "sensitivity analysis",
      IDLE = "idle",
      ERROR = "attention required"
    )
    colour <- switch(
      state,
      READY = "#D7E8F7",
      SOLVING = "#FDE68A",
      EXPORTING = "#FDE68A",
      SENSITIVITY = "#FDE68A",
      IDLE = "#A7F3D0",
      ERROR = "#FECACA",
      "#D7E8F7"
    )
    tags$span(
      style = paste0("color:", colour, ";font-weight:700;"),
      labels[[state]] %||% tolower(state)
    )
  })

  output$exportActions <- renderUI({
    if (is.null(rv$result)) {
      return(actionButton(
        "prepareExport",
        "Run PRAETOR-EMC before preparing Excel",
        icon = icon("ban"),
        class = "btn-default",
        style = "width:100%;",
        disabled = "disabled"
      ))
    }

    if (isTRUE(rv$export_running)) {
      return(actionButton(
        "prepareExportBusy",
        "Preparing and validating Excel...",
        icon = icon("spinner", class = "fa-spin"),
        class = "btn-warning",
        style = "width:100%;",
        disabled = "disabled"
      ))
    }

    if (isTRUE(rv$export_ready) &&
        !is.null(rv$export_file) &&
        file.exists(rv$export_file)) {
      return(tagList(
        downloadButton(
          "downloadResults",
          "Download validated PRAETOR-EMC results (.xlsx)",
          class = "btn-success",
          style = "width:100%;"
        ),
        br(), br(),
        actionButton(
          "prepareExport",
          "Rebuild Excel package",
          icon = icon("sync-alt"),
          class = "btn-default",
          style = "width:100%;"
        )
      ))
    }

    actionButton(
      "prepareExport",
      "Prepare and validate Excel package",
      icon = icon("file-excel"),
      class = "btn-primary",
      style = "width:100%;"
    )
  })

  output$solverNotice <- renderUI({
    if (!is.null(rv$error)) {
      return(div(class = "warning-box", strong("Error: "), rv$error))
    }
    if (is.null(rv$input)) {
      return(div(class = "warning-box", strong("No workbook loaded. "), "Upload the PRAETOR-EMC input workbook."))
    }
    if (is.null(rv$result)) {
      return(div(
        class = "success-box",
        strong(tagList(icon("check-circle"), " Input ready. ")),
        paste0("Loaded workbook: ", rv$input$name, ". Press Run PRAETOR-EMC to start the multicriteria solution.")
      ))
    }
    div(
      class = "success-box",
      strong(tagList(icon("check-circle"), " Computation complete. ")),
      sprintf(
        "%s | %s variables | %s constraints | %.3f s total | MIP gap %.4f%% | engine idle.",
        rv$result$solver$Quality,
        format(rv$result$solver$Variables, big.mark = ","),
        format(rv$result$solver$Constraints, big.mark = ","),
        rv$result$solver$TotalSeconds,
        100 * rv$result$solver$MIPGap
      )
    )
  })

  output$tableInputSummary <- renderDT({ req(rv$input); praetor_emc_dt(input_summary(), 15, 0) })
  output$tableInputCriteria <- renderDT({ req(rv$input); praetor_emc_dt(rv$input$data$Criteria, 15) })
  output$tableInputParts <- renderDT({ req(rv$input); praetor_emc_dt(rv$input$data$TransportationParts, 15) })
  output$tableInputRequirements <- renderDT({ req(rv$input); praetor_emc_dt(rv$input$data$Requirements, 25) })
  output$tableInputRoutes <- renderDT({ req(rv$input); praetor_emc_dt(rv$input$data$Routes, 20) })
  output$tableInputSTU <- renderDT({ req(rv$input); praetor_emc_dt(rv$input$data$STUTypes, 15) })
  output$tableInputContractors <- renderDT({ req(rv$input); praetor_emc_dt(rv$input$data$Contractors, 15) })
  output$tableInputOffers <- renderDT({ req(rv$input); praetor_emc_dt(rv$input$data$ContractorOffers, 25) })
  output$tableInputSensitivity <- renderDT({
    req(rv$input)
    data <- rv$input$data$SensitivityScenarios %||% data.frame(
      Information = "No SensitivityScenarios sheet is present."
    )
    praetor_emc_dt(data, 20)
  })

  output$cardStatus <- renderUI({
    if (is.null(rv$result)) {
      metric_card("hourglass-half", "Status", "Awaiting run", "Load the benchmark and press Run", "#64748B")
    } else {
      metric_card(
        ifelse(rv$result$solver$Quality == "OPTIMAL", "check-circle", "stopwatch"),
        "Status", rv$result$solver$Quality,
        sprintf("%.2f s total | gap %.4f%%", rv$result$solver$TotalSeconds, 100 * rv$result$solver$MIPGap),
        ifelse(rv$result$solver$Quality == "OPTIMAL", "#15803D", "#D97706")
      )
    }
  })

  output$cardCost <- renderUI({
    value <- if (is.null(rv$result)) "—" else scales::label_currency(prefix = "€", accuracy = 1)(rv$result$metrics[["EconomicCost"]])
    metric_card("coins", "Economic cost", value, "Movement, lift and contracting", "#0E7490")
  })

  output$cardMakespan <- renderUI({
    value <- if (is.null(rv$result)) "—" else paste0("Day ", sprintf("%.0f", rv$result$metrics[["Makespan"]]))
    metric_card("clock", "Force readiness", value, "Latest operational readiness", "#7C3AED")
  })

  output$cardEta <- renderUI({
    value <- if (is.null(rv$result)) "—" else sprintf("%.4f", rv$result$metrics[["AchievementEta"]])
    metric_card("balance-scale", "Achievement η", value, "Maximum weighted normalized regret", "#D97706")
  })

  output$cardFeasibility <- renderUI({
    if (is.null(rv$result)) {
      return(metric_card("shield-alt", "Feasibility", "—", "Awaiting solution", "#64748B"))
    }
    f <- rv$result$feasibility
    metric_card(
      "shield-alt", "Feasibility",
      paste0(sum(f$Status == "PASS"), "/", nrow(f)),
      "Independent constraint reconstruction",
      ifelse(all(f$Status == "PASS"), "#15803D", "#B91C1C")
    )
  })

  output$cardVerification <- renderUI({
    if (is.null(rv$result)) {
      return(metric_card("clipboard-check", "Hard checks", "—", "Awaiting solution", "#64748B"))
    }
    vs <- rv$result$verification_summary
    metric_card(
      "clipboard-check", "Hard checks",
      paste0(vs$HardPass, "/", vs$HardTotal),
      if (rv$result$benchmark_applicable) "Applicable reference + internal checks" else "Internal checks; benchmark profile skipped",
      ifelse(isTRUE(vs$OK), "#15803D", "#B91C1C")
    )
  })
  output$cardShortage <- renderUI({
    value <- if (is.null(rv$result)) "—" else sprintf("%.0f", rv$result$metrics[["TotalShortage"]])
    metric_card(
      "exclamation-triangle", "Unmet requirement", value,
      "Robust-demand modules",
      ifelse(is.null(rv$result) || rv$result$metrics[["TotalShortage"]] <= EPS, "#15803D", "#B91C1C")
    )
  })

  output$plotGanttOverview <- renderPlot({ req(rv$result); plot_gantt(rv$result, input$darkMode) }, res = 96)
  output$plotWeightsOverview <- renderPlot({ req(rv$result); plot_weights(rv$result, input$darkMode) }, res = 96)
  output$plotNetworkOverview <- renderPlot({ req(rv$result); plot_network(rv$result, input$darkMode) }, res = 96)
  output$plotGantt <- renderPlot({ req(rv$result); plot_gantt(rv$result, input$darkMode) }, res = 96)
  output$plotNetwork <- renderPlot({ req(rv$result); plot_network(rv$result, input$darkMode) }, res = 96)
  output$plotWeights <- renderPlot({ req(rv$result); plot_weights(rv$result, input$darkMode) }, res = 96)
  output$plotRegrets <- renderPlot({ req(rv$result); plot_regrets(rv$result, input$darkMode) }, res = 96)
  output$plotContractorEntropy <- renderPlot({ req(rv$result); plot_contractor_entropy(rv$result, input$darkMode) }, res = 96)
  output$plotCost <- renderPlot({ req(rv$result); plot_cost_breakdown(rv$result, input$darkMode) }, res = 96)

  output$tableScheduleOverview <- renderDT({
    req(rv$result)
    praetor_emc_dt(
      rv$result$schedule %>%
        select(PartID, RouteID, Mode, Start, FDArrival, Readiness, STUAllocation),
      10
    )
  })
  output$tableSchedule <- renderDT({ req(rv$result); praetor_emc_dt(rv$result$schedule, 15) })
  output$tableTimelineAudit <- renderDT({ req(rv$result); praetor_emc_dt(rv$result$timeline_audit, 15) })
  output$tableCriteria <- renderDT({ req(rv$result); praetor_emc_dt(rv$result$criterion_performance, 15, 6) })
  output$tablePayoff <- renderDT({ req(rv$result); praetor_emc_dt(rv$result$payoff, 15, 6) })
  output$tableProcurement <- renderDT({ req(rv$result); praetor_emc_dt(rv$result$procurement, 25) })
  output$tableCargo <- renderDT({ req(rv$result); praetor_emc_dt(rv$result$cargo, 25) })
  output$tableContractorEntropy <- renderDT({ req(rv$result); praetor_emc_dt(rv$result$contractor_entropy, 25, 6) })
  output$tableRequirementAudit <- renderDT({ req(rv$result); praetor_emc_dt(rv$result$requirement_audit, 25) })
  output$tableFeasibility <- renderDT({ req(rv$result); praetor_emc_dt(rv$result$feasibility, 15) })
  output$tableVerification <- renderDT({ req(rv$result); praetor_emc_dt(rv$result$verification, 30, 6) })
  output$tableBenchmarkProfile <- renderDT({ req(rv$result); praetor_emc_dt(rv$result$benchmark_profile, 15, 8) })
  output$tableLiftAudit <- renderDT({ req(rv$result); praetor_emc_dt(rv$result$lift_audit, 20) })
  output$tableContractorAudit <- renderDT({ req(rv$result); praetor_emc_dt(rv$result$contractor_audit, 25) })
  output$tableCapacityAudit <- renderDT({ req(rv$result); praetor_emc_dt(rv$result$capacity_audit, 30) })

  output$downloadCase <- downloadHandler(
    filename = function() "PRAETOR_EMC_Case_Study_Input_v1.4.2.xlsx",
    contentType = "application/vnd.openxmlformats-officedocument.spreadsheetml.sheet",
    content = function(file) {
      source <- find_benchmark_workbook()
      if (is.na(source)) {
        stop("The benchmark workbook was not found beside the Decision Studio script.")
      }
      copied <- file.copy(source, file, overwrite = TRUE, copy.mode = TRUE)
      if (!isTRUE(copied) || !file.exists(file)) {
        stop("Could not copy the benchmark workbook.")
      }
    }
  )

  output$downloadResults <- downloadHandler(
    filename = function() {
      rv$export_name %||% paste0(
        "PRAETOR_EMC_v", PRAETOR_EMC_VERSION,
        "_Results_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".xlsx"
      )
    },
    contentType = "application/vnd.openxmlformats-officedocument.spreadsheetml.sheet",
    content = function(file) {
      req(
        isTRUE(rv$export_ready),
        !is.null(rv$export_file),
        file.exists(rv$export_file)
      )

      source_size <- unname(file.info(rv$export_file)$size)
      if (!is.finite(source_size) || source_size < 10000) {
        stop("The prevalidated Excel export is unavailable or incomplete.")
      }

      copied <- file.copy(
        rv$export_file, file,
        overwrite = TRUE, copy.mode = TRUE
      )
      if (!isTRUE(copied) || !file.exists(file)) {
        stop("The Excel export could not be transferred to the download stream.")
      }

      destination_size <- unname(file.info(file)$size)
      if (!identical(as.numeric(destination_size), as.numeric(source_size))) {
        stop("The downloaded file failed the final byte-for-byte size check.")
      }
    }
  )

  output$exportStatus <- renderUI({
    if (is.null(rv$result)) {
      return(div(
        class = "warning-box",
        strong("No result is available yet. "),
        "Run PRAETOR-EMC before exporting."
      ))
    }

    if (!is.null(rv$export_error) && !isTRUE(rv$export_ready)) {
      return(div(
        class = "warning-box",
        strong("Excel preparation failed. "),
        rv$export_error
      ))
    }

    if (!isTRUE(rv$export_ready) || is.null(rv$export_file)) {
      return(div(
        class = "warning-box",
        strong("The optimization result is complete and the engine is idle. "),
        "Press 'Prepare and validate Excel package' to build the professional workbook once."
      ))
    }

    vs <- rv$result$verification_summary
    if (isTRUE(vs$OK)) {
      div(
        class = "success-box",
        strong("Validated Excel export ready. "),
        paste0(
          rv$export_name,
          " | ",
          sprintf("%.2f MB", rv$export_bytes / 1024^2),
          " | exporter: ", rv$export_engine,
          " | ",
          vs$HardPass, "/", vs$HardTotal,
          " hard checks passed. The file has passed worksheet, ZIP/XLSX ",
          "structure and byte-size integrity checks."
        )
      )
    } else {
      div(
        class = "warning-box",
        strong("Validated Excel export ready with verification warnings. "),
        paste0(
          rv$export_name,
          " | ",
          sprintf("%.2f MB", rv$export_bytes / 1024^2),
          " | exporter: ", rv$export_engine,
          " | ",
          vs$HardCheck, " of ", vs$HardTotal,
          " hard checks require attention."
        )
      )
    }
  })
}

# =============================================================================
# 10. Standalone application-window launcher
# =============================================================================

find_praetor_app_browser <- function() {
  candidates <- unique(c(
    Sys.getenv("PRAETOR_EMC_BROWSER", unset = ""),
    file.path(Sys.getenv("PROGRAMFILES", unset = ""), "Microsoft", "Edge", "Application", "msedge.exe"),
    file.path(Sys.getenv("PROGRAMFILES(X86)", unset = ""), "Microsoft", "Edge", "Application", "msedge.exe"),
    file.path(Sys.getenv("LOCALAPPDATA", unset = ""), "Microsoft", "Edge", "Application", "msedge.exe"),
    file.path(Sys.getenv("PROGRAMFILES", unset = ""), "Google", "Chrome", "Application", "chrome.exe"),
    file.path(Sys.getenv("PROGRAMFILES(X86)", unset = ""), "Google", "Chrome", "Application", "chrome.exe"),
    file.path(Sys.getenv("LOCALAPPDATA", unset = ""), "Google", "Chrome", "Application", "chrome.exe")
  ))
  candidates <- candidates[nzchar(candidates) & file.exists(candidates)]
  if (length(candidates) == 0) NA_character_ else normalizePath(candidates[[1]], mustWork = TRUE)
}

launch_praetor_standalone_window <- function(url) {
  browser <- find_praetor_app_browser()

  if (is.na(browser)) {
    warning(
      "Microsoft Edge or Google Chrome was not found for standalone app mode. ",
      "The system default browser will be used as a fallback."
    )
    utils::browseURL(url)
    return(invisible(FALSE))
  }

  args <- c(
    paste0("--app=", url),
    "--new-window",
    "--start-maximized",
    "--no-first-run",
    "--disable-extensions"
  )

  tryCatch(
    {
      system2(
        browser,
        args = args,
        wait = FALSE,
        stdout = FALSE,
        stderr = FALSE
      )
      invisible(TRUE)
    },
    error = function(e) {
      warning(
        "The standalone window could not be opened: ", conditionMessage(e),
        ". Falling back to the system browser."
      )
      utils::browseURL(url)
      invisible(FALSE)
    }
  )
}

resolve_praetor_script_path <- function() {
  candidates <- unique(c(
    PRAETOR_EMC_SCRIPT_PATH,
    Sys.getenv("PRAETOR_EMC_SCRIPT", unset = ""),
    file.path(
      PRAETOR_EMC_APP_DIR,
      "PRAETOR_EMC_Decision_Studio_FINAL_v1.4.2.R"
    ),
    file.path(
      getwd(),
      "PRAETOR_EMC_Decision_Studio_FINAL_v1.4.2.R"
    )
  ))

  candidates <- candidates[
    !is.na(candidates) &
      nzchar(candidates) &
      file.exists(candidates)
  ]

  if (length(candidates) == 0) {
    return(NA_character_)
  }

  normalizePath(candidates[[1]], mustWork = TRUE)
}

launch_praetor_detached_process <- function() {
  script_path <- resolve_praetor_script_path()

  if (is.na(script_path)) {
    stop(
      paste0(
        "The exact PRAETOR-EMC script path could not be resolved. ",
        "Save the file as ",
        "'PRAETOR_EMC_Decision_Studio_FINAL_v1.4.2.R' and launch it ",
        "or use Rscript with the input-workbook path."
      )
    )
  }

  working_dir <- dirname(script_path)

  # Preferred RStudio path: a true background job. This immediately
  # releases the Console and does not depend on getwd().
  if (
    identical(Sys.getenv("RSTUDIO", unset = "0"), "1") &&
      requireNamespace("rstudioapi", quietly = TRUE) &&
      rstudioapi::isAvailable() &&
      "jobRunScript" %in% getNamespaceExports("rstudioapi")
  ) {
    job_id <- rstudioapi::jobRunScript(
      path = script_path,
      name = paste0("PRAETOR-EMC v", PRAETOR_EMC_VERSION),
      encoding = "UTF-8",
      workingDir = working_dir,
      importEnv = FALSE,
      exportEnv = ""
    )

    message(
      "PRAETOR-EMC started as an RStudio Background Job (", job_id, "). ",
      "The Console is free. Use 'Close application' to stop the standalone app."
    )
    return(invisible(TRUE))
  }

  # Portable fallback outside/without RStudio Jobs.
  rscript_bin <- file.path(
    R.home("bin"),
    if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript"
  )
  if (!file.exists(rscript_bin)) {
    stop("Rscript executable not found: ", rscript_bin)
  }

  old_script_env <- Sys.getenv("PRAETOR_EMC_SCRIPT", unset = NA_character_)
  on.exit({
    if (is.na(old_script_env)) {
      Sys.unsetenv("PRAETOR_EMC_SCRIPT")
    } else {
      Sys.setenv(PRAETOR_EMC_SCRIPT = old_script_env)
    }
  }, add = TRUE)

  Sys.setenv(PRAETOR_EMC_SCRIPT = script_path)

  system2(
    command = rscript_bin,
    args = c(
      shQuote(script_path),
      "--standalone"
    ),
    wait = FALSE,
    stdout = FALSE,
    stderr = FALSE
  )

  message(
    "PRAETOR-EMC started in a separate R process from: ", script_path,
    ". The current R session is free."
  )
  invisible(TRUE)
}

options(shiny.autoreload = FALSE)
praetor_args <- commandArgs(trailingOnly = TRUE)
self_test_requested <- "--self-test" %in% praetor_args
standalone_requested <- "--standalone" %in% praetor_args
xlsx_args <- praetor_args[grepl("\\.xlsx$", praetor_args, ignore.case = TRUE)]

if (length(xlsx_args) > 0) {
  run_praetor_emc(xlsx_args[[1]], self_test = self_test_requested)
} else if (!isTRUE(getOption("praetor.emc.no_launch", FALSE))) {
  running_inside_rstudio <- interactive() &&
    identical(Sys.getenv("RSTUDIO", unset = "0"), "1")

  if (running_inside_rstudio && !standalone_requested) {
    launch_praetor_detached_process()
  } else {
    praetor_emc_app <- shinyApp(ui = ui, server = server)
    shiny::runApp(
      praetor_emc_app,
      host = "127.0.0.1",
      launch.browser = launch_praetor_standalone_window
    )
  }
}
