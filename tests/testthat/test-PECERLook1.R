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
      vSubpopulationSampleSizes = c( 50, 50 )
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
  testthat::expect_equal( length( dfResult$CER[[ iJoint ]] ), 2L )
  testthat::expect_lt( max( abs(
    sort( dfResult$CER[[ iJoint ]] ) - sort( vExpected )
  ) ), 1e-5 )
  testthat::expect_true( is.na( cLook1$Sigma$correlation[ "H1", "H2" ] ) )
} )
