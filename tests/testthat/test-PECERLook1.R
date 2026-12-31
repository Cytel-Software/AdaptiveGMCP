testthat::test_that( "PE look 1 uses planned boundaries and reports conditional errors", {
  testthat::expect_warning(
    cPlan <- SetupAnalysisCER(
      nArms = 2, nEps = 1, lEpTypes = list( EP1 = "Continuous" ),
      vFullPopulationSampleSizes = c( 100, 100 ),
      vSubpopulationSampleSizes = c( 50, 50 ),
      vInfoFracts = c( 0.5, 1 ), strTestType = "Parametric"
    ),
    "PE CER planning is complete"
  )
  cLook1 <- AnalyzeLookCER( cPlan, c( H2 = 0.2, H1 = 0.1 ) )
  testthat::expect_equal( cLook1$p_stage1, c( H1 = 0.1, H2 = 0.2 ) )
  testthat::expect_identical( cLook1$lPlanned, cPlan$lPlanned )
  testthat::expect_identical( cLook1$planned_sample_allocation, cPlan$allocation$cumulative )
  testthat::expect_false( any( cLook1$current_rejection ) )
  testthat::expect_equal( unname( cLook1$current_weights ), cPlan$WI )
  testthat::expect_equal( cLook1$current_G, cPlan$G )
  testthat::expect_false( cLook1$trial_completed )

  dfResult <- cLook1$results$stage1$cer_pcer$data
  iJoint <- which( dfResult$Hypotheses == "H1,H2" )
  iJointPlan <- which(
    cPlan$planned_intersection_weights$H1 == 1 &
      cPlan$planned_intersection_weights$H2 == 1
  )
  vBoundary <- cPlan$plan_boundary$Stage2Bdry[ iJointPlan, ]
  vUpper <- ( qnorm( vBoundary, lower.tail = FALSE ) -
    sqrt( 0.5 ) * qnorm( c( 0.1, 0.2 ), lower.tail = FALSE ) ) / sqrt( 0.5 )
  mCorrelation <- matrix( c( 1, sqrt( 0.5 ), sqrt( 0.5 ), 1 ), 2, 2 )
  dExpected <- 1 - as.numeric( mvtnorm::pmvnorm(
    upper = vUpper, corr = mCorrelation, algorithm = mvtnorm::Miwa( steps = 2048 )
  ) )
  testthat::expect_lt( abs( dfResult$CER[[ iJoint ]] - dExpected ), 1e-5 )
  iSingle <- which( dfResult$Hypotheses == "H1" )
  iSinglePlan <- which(
    cPlan$planned_intersection_weights$H1 == 1 &
      cPlan$planned_intersection_weights$H2 == 0
  )
  dBoundary <- cPlan$plan_boundary$Stage2Bdry[ iSinglePlan, 1 ]
  dExpectedSingle <- pnorm(
    ( qnorm( dBoundary, lower.tail = FALSE ) -
        sqrt( 0.5 ) * qnorm( 0.1, lower.tail = FALSE ) ) / sqrt( 0.5 ),
    lower.tail = FALSE
  )
  testthat::expect_equal( dfResult$PCER[[ iSingle ]], unname( dExpectedSingle ) )
  testthat::expect_error(
    AnalyzeLookCER( cLook1, c( H1 = 0.1, H2 = 0.2 ) ),
    "PE CER look-2 analysis is not yet available"
  )
  cCompleted <- AnalyzeLookCER( cPlan, c( H1 = 0, H2 = 0 ) )
  testthat::expect_true( cCompleted$trial_completed )
  testthat::expect_equal( unname( cCompleted$current_weights ), c( 0, 0 ) )
  testthat::expect_equal( cCompleted$current_G, matrix( 0, 2, 2 ) )
  testthat::expect_equal( cCompleted$completion_reason, "all_hypotheses_dropped" )
  testthat::expect_error(
    AnalyzeLookCER( cCompleted, c( H1 = 0.1, H2 = 0.2 ) ),
    "Trial already concluded"
  )
} )

testthat::test_that( "PE conditional errors preserve future-crossing convention", {
  testthat::expect_warning(
    cPlan <- SetupAnalysisCER(
      nArms = 2, nEps = 1, lEpTypes = list( EP1 = "Continuous" ),
      vFullPopulationSampleSizes = c( 100, 100 ),
      vSubpopulationSampleSizes = c( 50, 50 ),
      strTestType = "Non-Parametric"
    ),
    "PE CER planning is complete"
  )
  dfWeights <- cPlan$planned_intersection_weights
  iSingle <- which( dfWeights$H1 == 1 & dfWeights$H2 == 0 )
  iJoint <- which( dfWeights$H1 == 1 & dfWeights$H2 == 1 )
  dSingleBoundary <- cPlan$plan_boundary$Stage1Bdry[ iSingle, 1 ]
  dJointBoundary <- cPlan$plan_boundary$Stage1Bdry[ iJoint, 1 ]
  dPValue <- unname( ( dSingleBoundary + dJointBoundary ) / 2 )
  testthat::expect_gt( dSingleBoundary, dJointBoundary )
  cLook1 <- AnalyzeLookCER( cPlan, c( H1 = dPValue, H2 = 0.9 ) )
  testthat::expect_false( any( cLook1$current_rejection ) )
  dfLocal <- cLook1$results$stage1$intersection_rejection
  testthat::expect_true( dfLocal$Rejected[ iSingle ] )
  dfResult <- cLook1$results$stage1$cer_pcer$data
  dPCER <- dfResult$PCER[[ which( dfResult$Hypotheses == "H1" ) ]]
  dFinalBoundary <- cPlan$plan_boundary$Stage2Bdry[ iSingle, 1 ]
  dExpected <- pnorm(
    ( qnorm( dFinalBoundary, lower.tail = FALSE ) -
        sqrt( 0.5 ) * qnorm( dPValue, lower.tail = FALSE ) ) / sqrt( 0.5 ),
    lower.tail = FALSE
  )
  testthat::expect_equal( dPCER, unname( dExpected ) )
  testthat::expect_lt( dPCER, 1 )
} )

testthat::test_that( "PE look-1 decisions and graph preserve remaining hypotheses", {
  testthat::expect_warning(
    cPlan <- SetupAnalysisCER(
      nArms = 2, nEps = 1, lEpTypes = list( EP1 = "Continuous" ),
      vFullPopulationSampleSizes = c( 100, 100 ),
      vSubpopulationSampleSizes = c( 50, 50 ),
      vWeights = c( 0.5, 0.5 ),
      mGMatrix = matrix( c( 0, 1, 1, 0 ), 2, byrow = TRUE )
    ),
    "PE CER planning is complete"
  )
  cLook1 <- AnalyzeLookCER( cPlan, c( H1 = 0, H2 = 0.9 ) )
  testthat::expect_equal( cLook1$current_rejection, c( H1 = TRUE, H2 = FALSE ) )
  testthat::expect_equal( cLook1$active_hypotheses, "H2" )
  testthat::expect_equal( cLook1$results$stage1$cer_pcer$data$Hypotheses, "H2" )
  lGraph <- testthat::with_mocked_bindings(
    PlotGraphCER( cLook1 ), plotGraph = function( ... ) list( ... )
  )
  testthat::expect_equal( unname( lGraph$activeStatus ), c( FALSE, TRUE ) )
  testthat::expect_equal( cLook1$current_weights, c( H1 = 0, H2 = 1 ) )
  testthat::expect_equal( cLook1$current_G, matrix( 0, 2, 2 ) )
  testthat::expect_equal( lGraph$w, c( H1 = 0, H2 = 1 ) )
  testthat::expect_equal( lGraph$G, matrix( 0, 2, 2 ) )
} )

testthat::test_that( "PE conditional probabilities handle endpoint indices and limits", {
  dfMap <- GetPECERHypoMap( 2, 2, list( "Continuous", "Binary" ) )
  lSigma <- GetPECERPlannedCorrelation(
    c( 100, 100 ), c( 50, 50 ), c( 0.5, 1 ), 2, dfMap
  )
  vBoundary <- c( 0.02, 0.015 )
  vP <- c( 0.1, 0.3 )
  vUpper <- ( qnorm( vBoundary, lower.tail = FALSE ) -
    sqrt( 0.5 ) * qnorm( vP, lower.tail = FALSE ) ) / sqrt( 0.5 )
  mCorrelation <- matrix( c( 1, sqrt( 0.5 ), sqrt( 0.5 ), 1 ), 2, 2 )
  dExpected <- 1 - as.numeric( mvtnorm::pmvnorm(
    upper = vUpper, corr = mCorrelation, algorithm = mvtnorm::Miwa( steps = 2048 )
  ) )
  testthat::expect_lt( abs(
    GetPECERConditionalProbability( c( 1, 3 ), vBoundary, vP, lSigma, dfMap, 0.5 ) -
      dExpected
  ), 1e-5 )
  testthat::expect_equal(
    GetPECERConditionalProbability( c( 1, 3 ), c( 0, 0.02 ), c( 0, 1 ),
                                    lSigma, dfMap, 0.5 ), 0
  )
  testthat::expect_equal(
    GetPECERConditionalProbability( 1, 0.02, 0, lSigma, dfMap, 0.5 ), 1
  )
  testthat::expect_error(
    PerformStage1Test( bIsPE = TRUE ),
    "PE look-1 analysis requires a precomputed planned design"
  )
} )

testthat::test_that( "PE conditional probability subsets a later endpoint with unequal overlaps", {
  vFullSizes <- c( 120, 100, 160 )
  vSubSizes <- c( 60, 30, 120 )
  dInfoFraction <- 0.4
  dfMap <- GetPECERHypoMap( 3, 2, list( "Continuous", "Binary" ) )
  lSigma <- GetPECERPlannedCorrelation(
    vFullSizes, vSubSizes, c( dInfoFraction, 1 ), 2, dfMap
  )

  # Independent covariance of treatment-control differences under common variance.
  vFullVariance <- 1 / vFullSizes[ 1 ] + 1 / vFullSizes[ -1 ]
  vSubVariance <- 1 / vSubSizes[ 1 ] + 1 / vSubSizes[ -1 ]
  dFullCorrelation <- ( 1 / vFullSizes[ 1 ] ) /
    sqrt( vFullVariance[ 1 ] * vFullVariance[ 2 ] )
  dCrossTreatmentCorrelation <- ( 1 / vFullSizes[ 1 ] ) /
    sqrt( vFullVariance[ 1 ] * vSubVariance[ 2 ] )
  dSameTreatmentCorrelation <- vFullVariance[ 2 ] /
    sqrt( vFullVariance[ 2 ] * vSubVariance[ 2 ] )
  mCorrelation <- matrix(
    c(
      1, dFullCorrelation, dCrossTreatmentCorrelation,
      dFullCorrelation, 1, dSameTreatmentCorrelation,
      dCrossTreatmentCorrelation, dSameTreatmentCorrelation, 1
    ),
    nrow = 3, byrow = TRUE
  )
  vHypotheses <- c( 3, 4, 8 )
  vBoundary <- c( 0.014, 0.009, 0.018 )
  vP <- c( 0.13, 0.28, 0.09 )
  vUpper <- ( qnorm( vBoundary, lower.tail = FALSE ) -
    sqrt( dInfoFraction ) * qnorm( vP, lower.tail = FALSE ) ) /
    sqrt( 1 - dInfoFraction )
  dExpected <- 1 - as.numeric( mvtnorm::pmvnorm(
    upper = vUpper, corr = mCorrelation, algorithm = mvtnorm::Miwa( steps = 2048 )
  ) )
  testthat::expect_lt( abs(
    GetPECERConditionalProbability(
      vHypotheses, vBoundary, vP, lSigma, dfMap, dInfoFraction
    ) - dExpected
  ), 1e-5 )
  vOrder <- c( 3, 1, 2 )
  testthat::expect_lt( abs(
    GetPECERConditionalProbability(
      vHypotheses[ vOrder ], vBoundary[ vOrder ], vP[ vOrder ],
      lSigma, dfMap, dInfoFraction
    ) - dExpected
  ), 1e-5 )
} )

testthat::test_that( "PE look 1 handles mixed endpoints and zero-weight intersections", {
  for( strType in c( "Partly-Parametric", "Non-Parametric" ) )
  {
    testthat::expect_warning(
      cPlan <- SetupAnalysisCER(
        nArms = 2, nEps = 2,
        lEpTypes = list( EP1 = "Continuous", EP2 = "Binary" ),
        lCtrlProps = list( EP1 = NA, EP2 = 0.3 ),
        vFullPopulationSampleSizes = c( 100, 100 ),
        vSubpopulationSampleSizes = c( 50, 50 ),
        vWeights = c( 0.5, 0.5, 0, 0 ),
        strDesignType = "noEarlyEfficacy", strTestType = strType
      ),
      "PE CER planning is complete"
    )
    cLook1 <- AnalyzeLookCER( cPlan, c( H1 = 0, H2 = 1, H3 = 0, H4 = 1 ) )
    testthat::expect_false( any( cLook1$current_rejection ) )
    dfResult <- cLook1$results$stage1$cer_pcer$data
    iZero <- which( dfResult$Hypotheses == "H3" )
    testthat::expect_true(
      length( dfResult$PCER[[ iZero ]] ) == 0L ||
        identical( dfResult$PCER[[ iZero ]], 0 )
    )
    testthat::expect_output( print( cLook1 ), "Stage 1 primary decisions" )
    lGraph <- testthat::with_mocked_bindings(
      PlotGraphCER( cLook1 ), plotGraph = function( ... ) list( ... )
    )
    testthat::expect_equal( unname( lGraph$activeStatus ), rep( TRUE, 4 ) )
  }
} )

testthat::test_that( "PE look 1 keeps endpoint blocks separate in conditional errors", {
  testthat::expect_warning(
    cPlan <- SetupAnalysisCER(
      nArms = 2, nEps = 2,
      lEpTypes = list( EP1 = "Continuous", EP2 = "Binary" ),
      lCtrlProps = list( EP1 = NA, EP2 = 0.3 ),
      vFullPopulationSampleSizes = c( 100, 100 ),
      vSubpopulationSampleSizes = c( 50, 50 ),
      strDesignType = "noEarlyEfficacy", strTestType = "Parametric"
    ),
    "PE CER planning is complete"
  )
  vP <- c( H1 = 0.1, H2 = 0.2, H3 = 0.3, H4 = 0.4 )
  cLook1 <- AnalyzeLookCER( cPlan, vP )
  dfResult <- cLook1$results$stage1$cer_pcer$data
  iJoint <- which( dfResult$Hypotheses == "H1,H2,H3,H4" )
  iPlan <- which( rowSums( cPlan$planned_intersection_weights[ , 1:4 ] ) == 4 )
  vBoundary <- cPlan$plan_boundary$Stage2Bdry[ iPlan, ]
  mCorrelation <- matrix( c( 1, sqrt( 0.5 ), sqrt( 0.5 ), 1 ), 2, 2 )
  vExpected <- vapply( list( c( 1, 3 ), c( 2, 4 ) ), function( vIndices )
  {
    vUpper <- ( qnorm( vBoundary[ vIndices ], lower.tail = FALSE ) -
      sqrt( 0.5 ) * qnorm( vP[ vIndices ], lower.tail = FALSE ) ) / sqrt( 0.5 )
    return( 1 - as.numeric( mvtnorm::pmvnorm(
      upper = vUpper, corr = mCorrelation, algorithm = mvtnorm::Miwa( steps = 2048 )
    ) ) )
  }, numeric( 1 ) )
  testthat::expect_identical( dfResult$SubSets[ iJoint ], "P :1,3,2,4,NP:" )
  testthat::expect_gt( abs( diff( vExpected ) ), 1e-5 )
  testthat::expect_equal( length( dfResult$CER[[ iJoint ]] ), 2L )
  testthat::expect_lt( max( abs(
    dfResult$CER[[ iJoint ]] - vExpected
  ) ), 1e-5 )
  testthat::expect_match(
    paste( as.character( cLook1$results$stage1$cer_pcer$table ), collapse = "\n" ),
    paste0( "CER :", paste( round( vExpected, 5 ), collapse = "," ) ),
    fixed = TRUE
  )
  testthat::expect_true( is.na( cLook1$Sigma$correlation[ "H1", "H2" ] ) )
} )
