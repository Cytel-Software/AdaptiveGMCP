# Single-look tests for the non-interactive CER analysis API.

# Build a fixed-sample CER state using `strTestType` and any overridden
# setup arguments in `...`. Return the initialized analysis state.
BuildSingleLookCerState <- function( strTestType = "Non-Parametric", ... )
{
  lArguments <- list(
    nArms = 3L,
    nEps = 1L,
    nSampleSize = 300,
    lEpTypes = list( EP1 = "Continuous" ),
    lSigma = list( EP1 = c( 1, 1, 1 ) ),
    bCommonStdDev = TRUE,
    lCtrlProps = list( EP1 = NA ),
    vAllocRatios = c( 1, 1, 1 ),
    vWeights = c( 0.5, 0.5 ),
    mGMatrix = matrix( c( 0, 1, 1, 0 ), nrow = 2L, byrow = TRUE ),
    strTestType = strTestType,
    dAlpha = 0.025,
    vInfoFracts = c( 1 ),
    bPlotGraphs = FALSE
  )
  lArguments <- utils::modifyList( lArguments, list( ... ), keep.null = TRUE )
  return( do.call( SetupAnalysisCER, lArguments ) )
}

# Fail if the fixed-sample analysis calls the future-look CER calculator.
# The unused arguments are accepted so this can replace the CER helper.
FailSingleLookCerCalculation <- function( ... )
{
  stop( "CER/PCER must not be calculated for a single-look design." )
}

# Fail if the fixed-sample planner calls a second-look crossing calculation.
# The unused arguments are accepted so this can replace either helper.
FailSingleLookStage2Calculation <- function( ... )
{
  stop( "A single-look design must not calculate stage-2 crossing probabilities." )
}

testthat::test_that( "single-look CER plans and closes non-parametric tests", {
  cPlan <- testthat::with_mocked_bindings(
    BuildSingleLookCerState(),
    exitProbStage2 = FailSingleLookStage2Calculation,
    exitProbStage2Nparam2 = FailSingleLookStage2Calculation
  )
  mWeights <- as.matrix(
    cPlan$planned_intersection_weights[ , c( "Weight1", "Weight2" ), drop = FALSE ]
  )

  testthat::expect_equal( cPlan$nLooks, 1L )
  testthat::expect_equal( dim( cPlan$plan_boundary$Stage1Bdry ), c( 3L, 2L ) )
  testthat::expect_equal(
    unname( cPlan$plan_boundary$Stage1Bdry ), unname( 0.025 * mWeights ),
    tolerance = 1e-6
  )
  testthat::expect_null( cPlan$plan_boundary$Stage2Bdry )
  testthat::expect_null( cPlan$plan_boundary$PlanBdryTable$Stage2_Boundary )
  testthat::expect_length( cPlan$plan_boundary$CriticalPoints, 1L )
  testthat::expect_equal( nrow( cPlan$allocation$cumulative ), 1L )

  cResult <- testthat::with_mocked_bindings(
    AnalyzeLookCER( cPlan, vRawPVals = c( H2 = 0.2, H1 = 0.001 ) ),
    .cer_structured_cer = FailSingleLookCerCalculation
  )
  testthat::expect_equal( cResult$completed_looks, 1L )
  testthat::expect_true( cResult$trial_completed )
  testthat::expect_equal( cResult$completion_reason, "final_look" )
  testthat::expect_equal( cResult$current_rejection, c( H1 = TRUE, H2 = FALSE ) )
  testthat::expect_equal( cResult$active_hypotheses, "H2" )
  testthat::expect_equal( cResult$p_stage1, c( H1 = 0.001, H2 = 0.2 ) )
  testthat::expect_equal( length( cResult$look_history ), 1L )
  testthat::expect_equal( nrow( cResult$results$stage1$intersection_rejection ), 3L )
  testthat::expect_null( cResult$results$stage1$cer_pcer )
  testthat::expect_null( cResult$look_history[[ 1L ]]$results$cer_pcer )
  testthat::expect_null( cResult$adaptation )
  testthat::expect_null( cResult$stage2_boundary )
  testthat::expect_null( cResult$adapted_sample_allocation )
  testthat::expect_error(
    AnalyzeLookCER( cResult, vRawPVals = c( H2 = 0.2 ) ),
    "already concluded"
  )
  testthat::expect_error(
    AnalyzeLookCER( cPlan, vRawPVals = c( H1 = 0.1, H2 = 0.2 ), nLook = 2 ),
    "look must be 1"
  )

  cClosed <- AnalyzeLookCER( cPlan, vRawPVals = c( H1 = 0.013, H2 = 0.013 ) )
  dfIntersection <- cClosed$results$stage1$intersection_rejection
  testthat::expect_false(
    dfIntersection$Rejected[ dfIntersection$H1 == 1 & dfIntersection$H2 == 1 ]
  )
  testthat::expect_equal( cClosed$current_rejection, c( H1 = FALSE, H2 = FALSE ) )

  cAll <- AnalyzeLookCER( cPlan, vRawPVals = c( H1 = 0.001, H2 = 0.001 ) )
  testthat::expect_true( all( cAll$current_rejection ) )
  testthat::expect_length( cAll$active_hypotheses, 0L )
  testthat::expect_true( cAll$trial_completed )
  testthat::expect_equal( cAll$completion_reason, "all_hypotheses_dropped" )
} )

testthat::test_that( "single-look CER handles a single elementary hypothesis", {
  cPlan <- BuildSingleLookCerState(
    strTestType = "Parametric",
    nArms = 2L,
    lSigma = list( EP1 = c( 1, 1 ) ),
    vAllocRatios = c( 1, 1 ),
    vWeights = 1,
    mGMatrix = matrix( 0, nrow = 1L, ncol = 1L )
  )
  testthat::expect_equal( dim( cPlan$plan_boundary$Stage1Bdry ), c( 1L, 1L ) )
  testthat::expect_equal( unname( cPlan$plan_boundary$Stage1Bdry[ 1L, 1L ] ), 0.025,
                          tolerance = 1e-6 )
  testthat::expect_equal( dim( cPlan$Sigma$InfoMatrix$EP1 ), c( 1L, 1L ) )
  cResult <- AnalyzeLookCER( cPlan, vRawPVals = c( H1 = 0.01 ) )
  testthat::expect_identical( cResult$current_rejection, c( H1 = TRUE ) )
  testthat::expect_true( cResult$trial_completed )
  testthat::expect_true( cResult$results$stage1$intersection_rejection$Rejected )
} )

testthat::test_that( "zero-weight intersections cannot be rejected", {
  for( strType in c( "Non-Parametric", "Parametric", "Partly-Parametric" ) )
  {
    cPlan <- BuildSingleLookCerState(
      strTestType = strType,
      vWeights = c( 1, 0 ), mGMatrix = matrix( 0, nrow = 2L, ncol = 2L )
    )
    dfWeights <- cPlan$planned_intersection_weights
    iH2Only <- which( dfWeights$H1 == 0 & dfWeights$H2 == 1 )
    testthat::expect_equal( unname( cPlan$plan_boundary$Stage1Bdry[ iH2Only, ] ),
                            c( 0, 0 ), info = strType )
    cResult <- AnalyzeLookCER( cPlan, vRawPVals = c( H1 = 0.001, H2 = 0 ) )
    testthat::expect_identical( cResult$current_rejection, c( H1 = TRUE, H2 = FALSE ),
                                info = strType )
    testthat::expect_false(
      cResult$results$stage1$intersection_rejection$Rejected[ iH2Only ],
      info = strType
    )
    cNoWeight <- BuildSingleLookCerState(
      strTestType = strType,
      vWeights = c( 0, 0 ), mGMatrix = matrix( 0, nrow = 2L, ncol = 2L )
    )
    cNoWeightResult <- AnalyzeLookCER(
      cNoWeight, vRawPVals = c( H1 = 0, H2 = 0 )
    )
    testthat::expect_false( any( cNoWeightResult$current_rejection ), info = strType )
  }
} )

testthat::test_that( "single-look CER handles one treatment across endpoints", {
  cPlan <- BuildSingleLookCerState(
    strTestType = "Partly-Parametric",
    nArms = 2L,
    nEps = 2L,
    lEpTypes = list( EP1 = "Continuous", EP2 = "Binary" ),
    lSigma = list( EP1 = c( 1, 1 ), EP2 = c( NA, NA ) ),
    lCtrlProps = list( EP1 = NA, EP2 = 0.3 ),
    vAllocRatios = c( 1, 1 )
  )
  testthat::expect_equal( dim( cPlan$Sigma$InfoMatrix$EP1 ), c( 1L, 1L ) )
  testthat::expect_equal( dim( cPlan$Sigma$InfoMatrix$EP2 ), c( 1L, 1L ) )
  cResult <- AnalyzeLookCER( cPlan, vRawPVals = c( H1 = 0.001, H2 = 0.2 ) )
  testthat::expect_identical( cResult$current_rejection, c( H1 = TRUE, H2 = FALSE ) )
  testthat::expect_true( cResult$trial_completed )
} )

testthat::test_that( "one-look parametric boundaries attain the local level", {
  for( strEndpoint in c( "Continuous", "Binary" ) )
  {
    cPlan <- BuildSingleLookCerState(
      strTestType = "Parametric",
      lEpTypes = list( EP1 = strEndpoint ),
      lSigma = list( EP1 = if( strEndpoint == "Continuous" ) c( 1, 1, 1 ) else
        c( NA, NA, NA ) ),
      lCtrlProps = list( EP1 = if( strEndpoint == "Binary" ) 0.3 else NA )
    )
    dfWeights <- cPlan$planned_intersection_weights
    iJoint <- which( dfWeights$H1 == 1 & dfWeights$H2 == 1 )
    vBoundary <- cPlan$plan_boundary$Stage1Bdry[ iJoint, ]
    mCorrelation <- matrix( c( 1, 0.5, 0.5, 1 ), nrow = 2L )
    dCrossing <- 1 - as.numeric( mvtnorm::pmvnorm(
      upper = stats::qnorm( 1 - vBoundary ), corr = mCorrelation
    ) )
    testthat::expect_equal( dCrossing, 0.025, tolerance = 1e-6, info = strEndpoint )
    testthat::expect_equal( unname( cPlan$Sigma$SigmaZ$EP1 ),
                            mCorrelation, info = strEndpoint )
    cResult <- AnalyzeLookCER( cPlan, vRawPVals = c( H1 = 0.013, H2 = 0.02 ) )
    testthat::expect_true( cResult$trial_completed )
    testthat::expect_true( all( cResult$current_rejection ) )
  }
} )

testthat::test_that( "single-look mixed endpoint boundaries use all subsets", {
  mGraph <- matrix( 1 / 3, nrow = 4L, ncol = 4L )
  diag( mGraph ) <- 0
  cPlan <- BuildSingleLookCerState(
    strTestType = "Partly-Parametric",
    nEps = 2L,
    lEpTypes = list( EP1 = "Continuous", EP2 = "Binary" ),
    lSigma = list( EP1 = c( 1, 1, 1 ), EP2 = c( NA, NA, NA ) ),
    lCtrlProps = list( EP1 = NA, EP2 = 0.3 ),
    vWeights = rep( 0.25, 4L ),
    mGMatrix = mGraph
  )
  dfWeights <- cPlan$planned_intersection_weights
  iJoint <- which( rowSums( dfWeights[ , paste0( "H", 1:4 ), drop = FALSE ] ) == 4L )
  vBoundary <- cPlan$plan_boundary$Stage1Bdry[ iJoint, ]
  mCorrelation <- matrix( c( 1, 0.5, 0.5, 1 ), nrow = 2L )
  dCrossing1 <- 1 - as.numeric( mvtnorm::pmvnorm(
    upper = stats::qnorm( 1 - vBoundary[ 1:2 ] ), corr = mCorrelation
  ) )
  dCrossing2 <- 1 - as.numeric( mvtnorm::pmvnorm(
    upper = stats::qnorm( 1 - vBoundary[ 3:4 ] ), corr = mCorrelation
  ) )
  testthat::expect_equal( dCrossing1 + dCrossing2, 0.025, tolerance = 1e-6 )
  cResult <- AnalyzeLookCER(
    cPlan, vRawPVals = c( H1 = 0.001, H2 = 0.01, H3 = 0.04, H4 = 0.9 )
  )
  testthat::expect_equal( nrow( cResult$results$stage1$intersection_rejection ), 15L )
  testthat::expect_true( cResult$trial_completed )
  testthat::expect_null( cResult$results$stage1$cer_pcer )
} )

testthat::test_that( "single-look CER agrees with fixed-sample PC decisions", {
  mGraph <- matrix( c( 0, 1, 1, 0 ), nrow = 2L, byrow = TRUE )
  mCorrelation <- matrix( c( 1, 0.5, 0.5, 1 ), nrow = 2L )
  lPValues <- list(
    c( H1 = 0.013, H2 = 0.02 ),
    c( H1 = 0.001, H2 = 0.2 ),
    c( H1 = 0.001, H2 = 0.001 )
  )
  for( strType in c( "Non-Parametric", "Parametric" ) )
  {
    cCer <- BuildSingleLookCerState( strTestType = strType )
    strPcType <- if( strType == "Parametric" ) "Dunnett" else "Bonf"
    testthat::expect_warning(
      cPc <- SetupAnalysisPC(
        vWeights = c( 0.5, 0.5 ), mGMatrix = mGraph,
        strTestType = strPcType, dAlpha = 0.025, vInfoFracts = c( 1 ),
        bPlotGraphs = FALSE
      ),
      "ignored because design is fixed"
    )
    for( vPValues in lPValues )
    {
      cCerResult <- AnalyzeLookCER( cCer, vRawPVals = vPValues )
      cPcResult <- AnalyzeLookPC(
        cPc, vRawPVals = vPValues,
        mCorrelation = if( strType == "Parametric" ) mCorrelation else NULL,
        bPlotGraphs = FALSE
      )
      testthat::expect_equal(
        cCerResult$current_rejection, cPcResult$mcpObj$rej_flag_Curr,
        info = paste( strType, paste( vPValues, collapse = ", " ) )
      )
    }
  }
} )

testthat::test_that( "single-look CER retains calibration after graph weight is lost", {
  mGraph <- matrix( 0, nrow = 2L, ncol = 2L )
  cCer <- BuildSingleLookCerState( mGMatrix = mGraph )
  dfWeights <- cCer$planned_intersection_weights
  iH1Only <- which( dfWeights$H1 == 1 & dfWeights$H2 == 0 )
  testthat::expect_equal( dfWeights$Weight1[ iH1Only ], 0.5 )
  testthat::expect_equal(
    unname( cCer$plan_boundary$Stage1Bdry[ iH1Only, 1L ] ), 0.025,
    tolerance = 1e-8
  )

  testthat::expect_warning(
    cPc <- SetupAnalysisPC(
      vWeights = c( 0.5, 0.5 ), mGMatrix = mGraph,
      strTestType = "Bonf", dAlpha = 0.025, vInfoFracts = c( 1 ),
      bPlotGraphs = FALSE
    ),
    "ignored because design is fixed"
  )
  vPValues <- c( H1 = 0.02, H2 = 0.01 )
  cCerResult <- AnalyzeLookCER( cCer, vRawPVals = vPValues )
  cPcResult <- AnalyzeLookPC( cPc, vRawPVals = vPValues, bPlotGraphs = FALSE )
  testthat::expect_identical( cCerResult$current_rejection, c( H1 = TRUE, H2 = TRUE ) )
  testthat::expect_identical( cPcResult$mcpObj$rej_flag_Curr, c( H1 = FALSE, H2 = TRUE ) )
} )

testthat::test_that( "one-look design warns for ignored sequential parameters", {
  testthat::expect_no_warning( cDefault <- BuildSingleLookCerState() )
  lOverrides <- list(
    strDesignType = list( strDesignType = "noEarlyEfficacy" ),
    asUser = list( strDesignType = "asUser" ),
    dDeltaWT = list( dDeltaWT = 0.5 ),
    dDeltaPT1 = list( dDeltaPT1 = 0.5 ),
    dGammaA = list( dGammaA = 3 ),
    vUserAlphaSpending = list( vUserAlphaSpending = c( 0.01, 0.025 ) )
  )
  for( strArgument in names( lOverrides ) )
  {
    lOverride <- lOverrides[[ strArgument ]]
    strExpected <- names( lOverride )
    testthat::expect_warning(
      cOther <- do.call( BuildSingleLookCerState, lOverride ),
      paste0( "ignored.*", strExpected )
    )
    testthat::expect_equal( cOther$plan_boundary$Stage1Bdry,
                            cDefault$plan_boundary$Stage1Bdry )
  }
  testthat::expect_warning(
    BuildSingleLookCerState( strDesignType = "WT", dGammaA = 3 ),
    "strDesignType, dGammaA"
  )
  testthat::expect_error(
    BuildSingleLookCerState( strDesignType = "unknown" ), "typeOfDesign"
  )
  testthat::expect_error(
    BuildSingleLookCerState( dGammaA = Inf ), "finite scalars"
  )
  testthat::expect_error(
    SetupAnalysisCER( strDesignType = "asUser", vUserAlphaSpending = 0.01 ),
    "two increasing"
  )
} )

testthat::test_that( "two-look states saved before nLooks was added still work", {
  cPlan <- BuildSingleLookCerState( vInfoFracts = c( 0.5, 1 ) )
  cPlan$nLooks <- NULL
  cLook1 <- AnalyzeLookCER( cPlan, vRawPVals = c( H1 = 0.1, H2 = 0.2 ) )
  testthat::expect_false( cLook1$trial_completed )
  testthat::expect_false( is.null( cLook1$results$stage1$cer_pcer ) )
  cLook2 <- AnalyzeLookCER( cLook1, vRawPVals = c( H1 = 0.1, H2 = 0.2 ) )
  testthat::expect_true( cLook2$trial_completed )
  testthat::expect_equal( cLook2$completed_looks, 2L )
} )

testthat::test_that( "CER rejects invalid information fractions", {
  lInvalid <- list(
    numeric( 0 ), 0.5, 0, NA_real_, Inf, c( 1, 1 ), c( 0.5, 0.9 ),
    c( 0.25, 0.5, 1 ), "1"
  )
  for( vFractions in lInvalid )
  {
    testthat::expect_error(
      BuildSingleLookCerState( vInfoFracts = vFractions ), "info_frac"
    )
  }
} )

testthat::test_that( "single-look CER state prints only applicable results", {
  cPlan <- BuildSingleLookCerState()
  vPlanText <- utils::capture.output( print( cPlan ) )
  testthat::expect_true( any( grepl( "Looks completed: 0 of 1", vPlanText ) ) )
  testthat::expect_false( any( grepl( "Stage2", vPlanText ) ) )
  cResult <- AnalyzeLookCER( cPlan, vRawPVals = c( H1 = 0.001, H2 = 0.2 ) )
  vResultText <- utils::capture.output( print( cResult ) )
  testthat::expect_true( any( grepl( "Looks completed: 1 of 1", vResultText ) ) )
  testthat::expect_true( any( grepl( "primary decisions", vResultText ) ) )
  testthat::expect_false( any( grepl( "CER/PCER", vResultText ) ) )
} )

testthat::test_that( "single-look parametric planning preserves RNG state", {
  bHadSeed <- exists( ".Random.seed", envir = .GlobalEnv, inherits = FALSE )
  if( bHadSeed )
  {
    vSeed <- get( ".Random.seed", envir = .GlobalEnv )
    rm( ".Random.seed", envir = .GlobalEnv )
  }
  on.exit( {
    if( bHadSeed )
    {
      assign( ".Random.seed", vSeed, envir = .GlobalEnv )
    } else if( exists( ".Random.seed", envir = .GlobalEnv, inherits = FALSE ) )
    {
      rm( ".Random.seed", envir = .GlobalEnv )
    }
  }, add = TRUE )

  cPlan <- BuildSingleLookCerState( strTestType = "Parametric" )
  testthat::expect_false( exists( ".Random.seed", envir = .GlobalEnv, inherits = FALSE ) )
  testthat::expect_s3_class( cPlan, "CERAnalysisState" )

  set.seed( 1234 )
  vBefore <- .Random.seed
  BuildSingleLookCerState( strTestType = "Parametric" )
  testthat::expect_identical( .Random.seed, vBefore )
} )
