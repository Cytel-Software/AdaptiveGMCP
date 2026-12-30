# Examples for analysis in the population enrichment case
library(AdaptGMCP)

# EXAMPLE 1 #############################################
# Severe oral mucositis example
# H1: high dose, full population
# H2: low dose, full population
# H3: high dose, HPV+ subgroup
# H4: low dose, HPV+ subgroup
# Single endpoint
# Total sample size = 300, balanced allocation to all arms
# Subpopulation is 50% of full population
# One interim look at 50% information fraction
# Ref: CIT\MAMS\adaptgmcp-resources\GMCP papers, etc\Cyrus' Talk - AdaptGMCP - Sep 2025.pdf

# Setting input parameters for the function
# Weights
wi <- rep(0.25, 4) # Initial weights for the 4 hypotheses

# Transition matrix
g <- matrix(c(0, 0, 1, 0,
              0, 0, 0, 1,
              0, 1, 0, 0,
              1, 0, 0, 0), byrow = TRUE, nrow = 4)

# Test type
test <- "Parametric"

# Type I error
alp <- 0.025

design <- SetupAnalysisCER(
    nArms = 3, nEps = 1, lEpTypes = list(EP1 = "Continuous"),
    lSigma = list(EP1 = c(1, 1, 1)),
    vWeights = wi, mGMatrix = g, strTestType = test,
    dAlpha = alp, vInfoFracts = c(1), bPlotGraphs = TRUE,
    vFullPopulationSampleSizes = c(100, 100, 100),
    vSubpopulationSampleSizes = c(50, 50, 50))

print(design)

# EXAMPLE 2 #############################################
# Weights
wi <- rep(0.25, 4) # Initial weights for the 4 hypotheses

# Transition matrix
g <- matrix(c(0, 0, 1, 0,
              0, 0, 0, 1,
              0, 1, 0, 0,
              1, 0, 0, 0), byrow = TRUE, nrow = 4)

design <- SetupAnalysisCER(
  nArms = 3, nEps = 1, lEpTypes = list( EP1 = "Continuous" ),
  lSigma = list(EP1 = c(1, 1, 1)), bCommonStdDev = TRUE,
  lCtrlProps = list(EP1 = NA), vAllocRatios = c(1, 1, 1),
  vWeights = wi, mGMatrix = g, strTestType = "Parametric", 
  bPlotGraphs = TRUE, dAlpha = alp, vInfoFracts = c(0.6, 1), 
  vFullPopulationSampleSizes = c(100, 100, 100),
  vSubpopulationSampleSizes = c(50, 50, 50)
)

cat("\nDesign:")
print(design)
