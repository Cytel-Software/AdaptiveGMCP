# Examples for analysis in the population enrichment case
library(AdaptGMCP)

# EXAMPLE 4 #############################################
# Example: Clinical Trial with Two Doses, Two Endpoints, and a Subpopulation
# Sec 8.4.2 of Cyrus' book
# Ref: CIT\MAMS\adaptgmcp-resources\GMCP papers, etc\Chapter 8  Oct 2026.pdf
# 2-look design

# Setting input parameters for the function
# Weights
wi <- c(0.35, 0.35, 0, 0, 0.15, 0.15, 0, 0)
names(wi) <- c("H1", "H2", "H3", "H4", "H5", "H6", "H7", "H8")

# Transition matrix for the graph:
g <- matrix(
  c(
    # H1    H2    H3    H4    H5    H6    H7    H8
    0,    0.2,  0.4,  0,    0.2,  0.2,  0,    0,    # H1
    0.2,  0,    0,    0.4,  0.2,  0.2,  0,    0,    # H2
    0,    1/3,  0,    0,    1/3,  1/3,  0,    0,    # H3
    1/3,  0,    0,    0,    1/3,  1/3,  0,    0,    # H4
    0.2,  0.2,  0,    0,    0,    0.2,  0.4,  0,    # H5
    0.2,  0.2,  0,    0,    0.2,  0,    0,    0.4,  # H6
    1/3,  1/3,  0,    0,    0,    1/3,  0,    0,    # H7
    1/3,  1/3,  0,    0,    1/3,  0,    0,    0     # H8
  ),
  nrow = 8, byrow = TRUE,
  dimnames = list(
    c("H1","H2","H3","H4","H5","H6","H7","H8"),
    c("H1","H2","H3","H4","H5","H6","H7","H8")
  )
)

# Test type
test <- "Parametric"

# Type I error
alp <- 0.025

design <- SetupAnalysisCER(
    nArms = 3, nEps = 2, lEpTypes = list(EP1 = "Continuous", EP2 = "Continuous"),
    lSigma = list(EP1 = c(1, 1, 1), EP2 = c(1, 1, 1)),
    vWeights = wi, mGMatrix = g, strTestType = test,
    dAlpha = alp, vInfoFracts = c(0.5, 1), bPlotGraphs = TRUE,
    vFullPopulationSampleSizes = c(100, 100, 100),
    vSubpopulationSampleSizes = c(40, 40, 40))

print(design)

cLook1 <- AnalyzeLookCER( cState = design, vRawPVals = c(0.21, 0.04, 0.01, 0.0155, 0.02, 0.01, 0.009, 0.003) )
print(cLook1)

cLook2 <- AnalyzeLookCER( cState = cLook1, vRawPVals = 
      c( H1 = 0.0021, H2 = 0.04, H3 = 0.001, H4 = 0.0155, H5 = 0.002, H6 = 0.01, H7 = 0.009, H8 = 0.003) )
print(cLook2)


# EXAMPLE 3 #############################################
# Example: Clinical Trial with Two Doses, Two Endpoints, and a Subpopulation
# Sec 8.4.2 of Cyrus' book
# Ref: CIT\MAMS\adaptgmcp-resources\GMCP papers, etc\Chapter 8  Oct 2026.pdf
# Fixed sample design

# Setting input parameters for the function
# Weights
wi <- c(0.35, 0.35, 0, 0, 0.15, 0.15, 0, 0)
names(wi) <- c("H1", "H2", "H3", "H4", "H5", "H6", "H7", "H8")

# Transition matrix for the graph:
g <- matrix(
  c(
    # H1    H2    H3    H4    H5    H6    H7    H8
    0,    0.2,  0.4,  0,    0.2,  0.2,  0,    0,    # H1
    0.2,  0,    0,    0.4,  0.2,  0.2,  0,    0,    # H2
    0,    1/3,  0,    0,    1/3,  1/3,  0,    0,    # H3
    1/3,  0,    0,    0,    1/3,  1/3,  0,    0,    # H4
    0.2,  0.2,  0,    0,    0,    0.2,  0.4,  0,    # H5
    0.2,  0.2,  0,    0,    0.2,  0,    0,    0.4,  # H6
    1/3,  1/3,  0,    0,    0,    1/3,  0,    0,    # H7
    1/3,  1/3,  0,    0,    1/3,  0,    0,    0     # H8
  ),
  nrow = 8, byrow = TRUE,
  dimnames = list(
    c("H1","H2","H3","H4","H5","H6","H7","H8"),
    c("H1","H2","H3","H4","H5","H6","H7","H8")
  )
)

# Test type
test <- "Parametric"

# Type I error
alp <- 0.025

design <- SetupAnalysisCER(
    nArms = 3, nEps = 2, lEpTypes = list(EP1 = "Continuous", EP2 = "Continuous"),
    lSigma = list(EP1 = c(1, 1, 1), EP2 = c(1, 1, 1)),
    vWeights = wi, mGMatrix = g, strTestType = test,
    dAlpha = alp, vInfoFracts = c(1), bPlotGraphs = TRUE,
    vFullPopulationSampleSizes = c(100, 100, 100),
    vSubpopulationSampleSizes = c(40, 40, 40))

print(design)

cLook1 <- AnalyzeLookCER( cState = design, vRawPVals = c(0.21, 0.04, 0.01, 0.0155, 0.02, 0.01, 0.009, 0.003) )
print(cLook1)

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
  bPlotGraphs = TRUE, dAlpha = 0.025, vInfoFracts = c(0.6, 1), 
  vFullPopulationSampleSizes = c(100, 100, 100),
  vSubpopulationSampleSizes = c(50, 50, 50)
)

cat("\nDesign:")
print(design)

vP1 <- c( H1 = 0.1, H2 = 0.2, H3 = 0.15, H4 = 0.09 )
cLook1 <- AnalyzeLookCER( design, vP1 )
print(cLook1)

vP2 <- c( H1 = 0.004, H2 = 0.1, H3 = 0.015, H4 = 0.03 )
cLook2 <- AnalyzeLookCER( cLook1, vP2 )
print(cLook2)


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

vP1 <- c( H1 = 0.1, H2 = 0.002, H3 = 0.15, H4 = 0.009 )
cLook1 <- AnalyzeLookCER( design, vP1 )
print(cLook1)
