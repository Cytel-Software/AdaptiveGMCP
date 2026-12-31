# --------------------------------------------------------------------------------------------------
#
# Non-interactive CER API tests
#
# --------------------------------------------------------------------------------------------------

testthat::test_that( "SetupAnalysisCER creates the initial analysis state", {
  d <- SetupAnalysisCER(
    nArms = 3,
    nEps = 1,
    nSampleSize = 300,
    lEpTypes = list( EP1 = "Continuous" ),
    lSigma = list( EP1 = c( 1, 1, 1 ) ),
    bCommonStdDev = TRUE,
    lCtrlProps = list( EP1 = NA ),
    vAllocRatios = c( 1, 1, 1 ),
    vWeights = c( 0.5, 0.5 ),
    mGMatrix = matrix( c( 0, 1, 1, 0 ), nrow = 2, byrow = TRUE ),
    strTestType = "Parametric"
  )

  testthat::expect_s3_class( d, "CERAnalysisState" )
  testthat::expect_false( d$bIsPE )
  testthat::expect_equal( dim( d$plan_boundary$Stage1Bdry ), c( 3L, 2L ) )
  testthat::expect_identical( d$lPlanned$plan_boundary, d$plan_boundary )
  testthat::expect_identical(
    d$planned_sample_allocation, d$allocation$cumulative
  )
  testthat::expect_identical(
    d$adapted_sample_allocation, d$allocation$cumulative
  )
  testthat::expect_equal( d$completed_looks, 0L )
  testthat::expect_equal( d$look_history, list() )
  testthat::expect_false( "p_raw" %in% names( d ) )
} )

testthat::test_that( "PE CER setup maps populations and supports fixed-sample analysis", {
  testthat::expect_warning(
    cState <- SetupAnalysisCER(
      vFullPopulationSampleSizes = c( 101, 80, 90 ),
      vSubpopulationSampleSizes = c( 45, 40, 35 ),
      lSigma = stop( "irrelevant standard deviations were evaluated" ),
      lCtrlProps = stop( "irrelevant control proportions were evaluated" ),
      nSampleSize = stop( "ignored sample size was evaluated" ),
      vAllocRatios = stop( "ignored allocation ratios were evaluated" ),
      vInfoFracts = 1
    ),
    "PE CER planning is complete"
  )

  testthat::expect_true( cState$bIsPE )
  testthat::expect_equal( cState$hypothesis_names, paste0( "H", 1:8 ) )
  testthat::expect_equal(
    cState$hypothesis_map$Population, rep( c( "Full", "Subpopulation" ), each = 4 )
  )
  testthat::expect_equal( cState$hypothesis_map$Groups, rep( c( 1, 1, 2, 2 ), 2 ) )
  testthat::expect_equal( cState$hypothesis_map$EpType, rep( "Continuous", 8 ) )
  testthat::expect_equal( cState$hypothesis_map$Treatment, rep( c( 2, 3 ), 4 ) )
  testthat::expect_equal( cState$vFullPopulationSampleSizes, c( 101, 80, 90 ) )
  testthat::expect_equal( cState$vSubpopulationSampleSizes, c( 45, 40, 35 ) )
  testthat::expect_equal( cState$WI, rep( 1 / 8, 8 ) )
  testthat::expect_equal( cState$G, matrix( 0, 8, 8 ) )
  testthat::expect_equal(
    unname( as.matrix( cState$allocation$cumulative$full ) ),
    matrix( c( 101, 80, 90 ), nrow = 1 )
  )
  testthat::expect_equal(
    unname( as.matrix( cState$allocation$cumulative$subgroup ) ),
    matrix( c( 45, 40, 35 ), nrow = 1 )
  )
  testthat::expect_identical( cState$planned_sample_allocation, cState$allocation$cumulative )
  testthat::expect_identical( cState$planned_covariance, cState$lPlanned$Sigma )
  testthat::expect_identical( cState$planned_boundary, cState$lPlanned$plan_boundary )
  testthat::expect_null( cState$sigma )
  testthat::expect_null( cState$SampleSize )
  testthat::expect_null( cState$allocRatio )
  testthat::expect_output( print( cState ), "PE planning complete" )
  cLook1 <- AnalyzeLookCER( cState, vRawPVals = rep( 0.5, 8 ) )
  testthat::expect_true( cLook1$trial_completed )
  testthat::expect_null( cLook1$results$stage1$cer_pcer )
  testthat::expect_error(
    AnalyzeLookCER( cLook1, vRawPVals = rep( 0.5, 8 ) ),
    "Trial already concluded"
  )

  lGraph <- testthat::with_mocked_bindings(
    PlotGraphCER( cState ),
    plotGraph = function( ... ) list( ... )
  )
  testthat::expect_equal( lGraph$HypothesisName, paste0( "H", 1:8 ) )
  testthat::expect_match( lGraph$Text, "H1:Full,EP1,Ctr,trt1", fixed = TRUE )
  testthat::expect_match( lGraph$Text, "H5:Subpopulation,EP1,Ctr,trt1", fixed = TRUE )
  testthat::expect_s3_class( PlotGraphCER( cState )[[ 1 ]], "visNetwork" )
} )

testthat::test_that( "PE CER setup supports a single binary endpoint and treatment", {
  testthat::expect_warning(
    cState <- SetupAnalysisCER(
      nArms = 2,
      nEps = 1,
      lEpTypes = list( EP1 = "Binary" ),
      lCtrlProps = list( EP1 = 0.3 ),
      vInfoFracts = 1,
      vFullPopulationSampleSizes = c( 100, 80 ),
      vSubpopulationSampleSizes = c( 40, 30 )
    ),
    "PE CER planning is complete"
  )
  testthat::expect_equal( cState$hypothesis_names, c( "H1", "H2" ) )
  testthat::expect_equal( cState$hypothesis_map$EpType, rep( "Binary", 2 ) )
  testthat::expect_equal( cState$WI, c( 0.5, 0.5 ) )
  testthat::expect_equal( cState$G, matrix( 0, 2, 2 ) )
  testthat::expect_warning(
    SetupAnalysisCER(
      nArms = 2,
      nEps = 1,
      lEpTypes = list( EP1 = "Binary" ),
      lSigma = stop( "irrelevant standard deviations were evaluated" ),
      lCtrlProps = list( EP1 = 0.3 ),
      vInfoFracts = 1,
      vFullPopulationSampleSizes = c( 100, 80 ),
      vSubpopulationSampleSizes = c( 40, 30 )
    ),
    "PE CER planning is complete"
  )
} )

testthat::test_that( "CER ignores endpoint-irrelevant inputs across both looks", {
  for( strEndpoint in c( "Continuous", "Binary" ) )
  {
    lArgs <- list(
      nEps = 1,
      lEpTypes = list( EP1 = strEndpoint ),
      strTestType = "Non-Parametric",
      bCommonStdDev = TRUE
    )
    if( strEndpoint == "Continuous" )
    {
      lArgs$lSigma <- list( EP1 = c( 1, 1, 1 ) )
      lReferenceArgs <- c( lArgs, list( lCtrlProps = list( EP1 = NA ) ) )
      lNullArgs <- c( lArgs, list( lCtrlProps = NULL ) )
    } else
    {
      lArgs$lCtrlProps <- list( EP1 = 0.3 )
      lReferenceArgs <- c( lArgs, list( lSigma = list( EP1 = NA ) ) )
      lNullArgs <- c( lArgs, list( lSigma = NULL ) )
    }

    cState <- do.call( SetupAnalysisCER, lArgs )
    cReference <- do.call( SetupAnalysisCER, lReferenceArgs )
    cNull <- do.call( SetupAnalysisCER, lNullArgs )
    testthat::expect_equal( cState$planned_boundary, cReference$planned_boundary )
    testthat::expect_equal( cNull$planned_boundary, cReference$planned_boundary )

    cLook1 <- AnalyzeLookCER( cState, vRawPVals = c( H1 = 0.2, H2 = 0.4 ) )
    cReferenceLook1 <- AnalyzeLookCER(
      cReference, vRawPVals = c( H1 = 0.2, H2 = 0.4 )
    )
    cLook2 <- AnalyzeLookCER( cLook1, vRawPVals = c( H1 = 0.03, H2 = 0.2 ) )
    cReferenceLook2 <- AnalyzeLookCER(
      cReferenceLook1, vRawPVals = c( H1 = 0.03, H2 = 0.2 )
    )
    testthat::expect_equal(
      cLook2$cumulative_stage2_pvalues, cReferenceLook2$cumulative_stage2_pvalues
    )
    testthat::expect_equal(
      cLook2$results$stage2$primary_rejection,
      cReferenceLook2$results$stage2$primary_rejection
    )
  }
} )

testthat::test_that( "CER still validates inputs needed by mixed endpoints", {
  lArgs <- list(
    nEps = 2,
    lEpTypes = list( EP1 = "Continuous", EP2 = "Binary" ),
    lSigma = list( EP1 = c( 1, 1, 1 ), EP2 = NA ),
    lCtrlProps = list( EP1 = NA, EP2 = 0.3 )
  )
  lBadSigma <- lArgs
  lBadSigma[ "lSigma" ] <- list( NULL )
  testthat::expect_error(
    do.call( SetupAnalysisCER, lBadSigma ),
    "sigma must be a list with one entry per endpoint"
  )
  lBadProps <- lArgs
  lBadProps[ "lCtrlProps" ] <- list( NULL )
  testthat::expect_error(
    do.call( SetupAnalysisCER, lBadProps ),
    "prop.ctr must be a list with one entry per endpoint"
  )
  lBadSigma <- lArgs
  lBadSigma$lSigma[[ 1 ]] <- c( 1, 0, 1 )
  testthat::expect_error(
    do.call( SetupAnalysisCER, lBadSigma ), "sigma for each Continuous endpoint"
  )
  lBadProps <- lArgs
  lBadProps$lCtrlProps[[ 2 ]] <- 1
  testthat::expect_error(
    do.call( SetupAnalysisCER, lBadProps ), "prop.ctr for each Binary endpoint"
  )
} )

testthat::test_that( "PE CER setup validates paired sample sizes", {
  testthat::expect_error(
    SetupAnalysisCER( vFullPopulationSampleSizes = c( 100, 100, 100 ) ),
    "must be supplied or omitted together"
  )
  testthat::expect_error(
    SetupAnalysisCER( vSubpopulationSampleSizes = c( 50, 50, 50 ) ),
    "must be supplied or omitted together"
  )
  testthat::expect_error(
    SetupAnalysisCER(
      vFullPopulationSampleSizes = c( 100, 100 ),
      vSubpopulationSampleSizes = c( 50, 50 )
    ),
    "nArms"
  )
  testthat::expect_error(
    SetupAnalysisCER(
      vFullPopulationSampleSizes = c( 100, 100, 100 ),
      vSubpopulationSampleSizes = c( 50, 50, 100 )
    ),
    "at least 1 less"
  )
  testthat::expect_error(
    SetupAnalysisCER(
      vFullPopulationSampleSizes = c( 100, 100, 100 ),
      vSubpopulationSampleSizes = c( 50, 0, 50 )
    ),
    "strictly positive"
  )
  testthat::expect_error(
    SetupAnalysisCER(
      nArms = 1,
      vFullPopulationSampleSizes = c( 100, 100, 100 ),
      vSubpopulationSampleSizes = c( 50, 50, 50 )
    ),
    "nArms must be a single integer"
  )
  testthat::expect_error(
    SetupAnalysisCER(
      nEps = 0,
      vFullPopulationSampleSizes = c( 100, 100, 100 ),
      vSubpopulationSampleSizes = c( 50, 50, 50 )
    ),
    "nEps must be a single integer"
  )
} )

testthat::test_that( "PE CER final sample sizes satisfy planning limits", {
  testthat::expect_invisible(
    .cer_validate_pe_final_sample_sizes(
      c( 999990, 5, 5 ), c( 999989, 4, 4 )
    )
  )

  testthat::expect_error(
    .cer_validate_pe_final_sample_sizes(
      c( 100.5, 80, 90 ), c( 50, 40, 35 )
    ),
    "must be integers"
  )
  testthat::expect_error(
    .cer_validate_pe_final_sample_sizes(
      c( 100, 80, 90 ), c( 50, 3, 35 )
    ),
    ">= 4"
  )
  testthat::expect_error(
    .cer_validate_pe_final_sample_sizes(
      c( 3, 5, 5 ), c( 2, 4, 4 )
    ),
    ">= 4"
  )
  testthat::expect_error(
    .cer_validate_pe_final_sample_sizes(
      c( 500001, 499996, 4 ), c( 500000, 499995, 4 )
    ),
    "<= 1000000"
  )
  testthat::expect_error(
    .cer_validate_pe_final_sample_sizes(
      c( 100, 80, 90 ), c( 99, 79, 90 )
    ),
    "at least 1 less"
  )
  testthat::expect_error(
    SetupAnalysisCER(
      vFullPopulationSampleSizes = c( 100.5, 80, 90 ),
      vSubpopulationSampleSizes = c( 50, 40, 35 )
    ),
    "must be integers"
  )
  testthat::expect_error(
    SetupAnalysisCER(
    vFullPopulationSampleSizes = c( 100, 80, 90 ),
    vSubpopulationSampleSizes = c( 50, 40.5, 35 )
    ),
    "must be integers"
  )
} )

testthat::test_that( "PE CER graph defaults are independent of supplied arguments", {
  vFull <- c( 100, 100, 100 )
  vSub <- c( 50, 50, 50 )
  vWeights <- rep( c( 0.1, 0.15 ), 4 )
  mGraph <- matrix( 0, 8, 8 )
  mGraph[ 1, 2 ] <- 0.5

  testthat::expect_warning(
    cWeights <- SetupAnalysisCER(
      vFullPopulationSampleSizes = vFull,
      vSubpopulationSampleSizes = vSub,
      vInfoFracts = 1,
      vWeights = vWeights
    ),
    "PE CER planning is complete"
  )
  testthat::expect_equal( cWeights$WI, vWeights )
  testthat::expect_equal( cWeights$G, matrix( 0, 8, 8 ) )

  testthat::expect_warning(
    cGraph <- SetupAnalysisCER(
      vFullPopulationSampleSizes = vFull,
      vSubpopulationSampleSizes = vSub,
      vInfoFracts = 1,
      mGMatrix = mGraph
    ),
    "PE CER planning is complete"
  )
  testthat::expect_equal( cGraph$WI, rep( 1 / 8, 8 ) )
  testthat::expect_equal( cGraph$G, mGraph )

  testthat::expect_error(
    SetupAnalysisCER(
      vFullPopulationSampleSizes = vFull,
      vSubpopulationSampleSizes = vSub,
      vWeights = rep( 0.25, 4 )
    ),
    "WI must contain"
  )
  testthat::expect_error(
    SetupAnalysisCER(
      vFullPopulationSampleSizes = vFull,
      vSubpopulationSampleSizes = vSub,
      mGMatrix = matrix( 0, 4, 4 )
    ),
    "matching WI"
  )
  testthat::expect_error(
    SetupAnalysisCER(
      vFullPopulationSampleSizes = vFull,
      vSubpopulationSampleSizes = vSub,
      vWeights = NULL
    ),
    "WI must contain"
  )
  testthat::expect_error(
    SetupAnalysisCER(
      vFullPopulationSampleSizes = vFull,
      vSubpopulationSampleSizes = vSub,
      mGMatrix = NULL
    ),
    "matching WI"
  )
} )

testthat::test_that( "SetupAnalysisCER names arm-specific endpoint inputs", {
  d <- SetupAnalysisCER(
    nArms = 3,
    nEps = 1,
    nSampleSize = 300,
    lEpTypes = list( EP1 = "Continuous" ),
    lSigma = list( EP1 = c( 1, 1.1, 1.2 ) ),
    lCtrlProps = list( EP1 = NA ),
    vAllocRatios = c( 1, 2, 3 ),
    vWeights = c( .5, .5 ),
    mGMatrix = matrix( c( 0, 1, 1, 0 ), nrow = 2, byrow = TRUE ),
    strTestType = "Parametric"
  )

  vArmNames <- c( "Control", "Treatment1", "Treatment2" )
  testthat::expect_named( d$allocRatio, vArmNames )
  testthat::expect_named( d$sigma$EP1, vArmNames )
} )

testthat::test_that( "CER plotting uses metadata in the analysis state", {
  cState <- SetupAnalysisCER(
    nArms = 3,
    nEps = 1,
    nSampleSize = 300,
    lEpTypes = list( EP1 = "Continuous" ),
    lSigma = list( EP1 = c( 1, 1, 1 ) ),
    bCommonStdDev = TRUE,
    lCtrlProps = list( EP1 = NA ),
    vAllocRatios = c( 1, 1, 1 ),
    vWeights = c( 0.5, 0.5 ),
    mGMatrix = matrix( c( 0, 1, 1, 0 ), nrow = 2, byrow = TRUE ),
    strTestType = "Parametric"
  )

  lInitialGraph <- testthat::with_mocked_bindings(
    PlotGraphCER( cState ),
    plotGraph = function( ... ) list( ... )
  )
  testthat::expect_equal( lInitialGraph$HypothesisName, cState$hypothesis_names )
  testthat::expect_equal( lInitialGraph$w, cState$WI )
  testthat::expect_equal( lInitialGraph$G, cState$G )
  testthat::expect_equal( lInitialGraph$Text, cState$plot_text )
  testthat::expect_equal( cState$plot_text, "(H1:EP1,Ctr,trt1),(H2:EP1,Ctr,trt2)" )
  testthat::expect_equal( lInitialGraph$Title, "Initial Graph" )

  cLook1State <- AnalyzeLookCER(
    cState, vRawPVals = c( H1 = 0.1, H2 = 0.2 )
  )
  lLook1Graph <- testthat::with_mocked_bindings(
    PlotGraphCER( cLook1State ),
    plotGraph = function( ... ) list( ... )
  )
  testthat::expect_equal(
    lLook1Graph$Title, "Graph After Stage 1 analysis"
  )
  testthat::expect_equal( unname( lLook1Graph$w ), c( 0.5, 0.5 ) )
  testthat::expect_equal( lLook1Graph$G, cState$G )
  cRejected <- AnalyzeLookCER( cState, c( H1 = 0, H2 = 0.9 ) )
  lRejectedGraph <- testthat::with_mocked_bindings(
    PlotGraphCER( cRejected ), plotGraph = function( ... ) list( ... )
  )
  testthat::expect_equal( cRejected$current_weights, c( H1 = 0, H2 = 1 ) )
  testthat::expect_equal( cRejected$current_G, matrix( 0, 2, 2 ) )
  testthat::expect_equal( lRejectedGraph$w, c( H1 = 0, H2 = 1 ) )
  testthat::expect_equal( lRejectedGraph$G, matrix( 0, 2, 2 ) )

  cLook2 <- AnalyzeLookCER( cLook1State, c( H1 = 0, H2 = 0.9 ) )
  testthat::expect_equal( cLook2$current_rejection, c( H1 = TRUE, H2 = FALSE ) )
  testthat::expect_equal( cLook2$current_weights, c( H1 = 0, H2 = 1 ) )
  testthat::expect_equal( cLook2$current_G, matrix( 0, 2, 2 ) )
  cCompleted <- AnalyzeLookCER( cLook1State, c( H1 = 0, H2 = 0 ) )
  testthat::expect_equal( unname( cCompleted$current_weights ), c( 0, 0 ) )
  testthat::expect_equal( cCompleted$current_G, matrix( 0, 2, 2 ) )

  cDropped <- AnalyzeLookCER(
    cLook1State, numeric( 0 ), vSelectHypo = character( 0 )
  )
  testthat::expect_true( all( cDropped$dropped_hypotheses ) )
  testthat::expect_equal( unname( cDropped$current_weights ), c( 0, 0 ) )
  testthat::expect_equal( cDropped$current_G, matrix( 0, 2, 2 ) )
  testthat::expect_equal( cState$completed_looks, 0L )
  testthat::expect_false( "cDesign" %in% names( formals( AnalyzeLookCER ) ) )
  testthat::expect_false( "cDesign" %in% names( formals( PlotGraphCER ) ) )

  cState$bIsPE <- NULL
  cLegacyLook1 <- AnalyzeLookCER( cState, vRawPVals = c( H1 = 0.1, H2 = 0.2 ) )
  testthat::expect_equal( cLegacyLook1$results$stage1, cLook1State$results$stage1 )
} )

testthat::test_that( "plotGraph preserves transitions without attaching packages", {
  vSearchBefore <- search()
  lGraph <- plotGraph(
    HypothesisName = c( "H1", "H2" ),
    w = c( 0.5, 0.5 ),
    G = matrix( c( 0, 0.25, 0.75, 0 ), nrow = 2, byrow = TRUE ),
    activeStatus = c( TRUE, FALSE ),
    Title = "Initial Graph",
    Text = "Hypotheses"
  )

  testthat::expect_identical( search(), vSearchBefore )
  testthat::expect_s3_class( lGraph[[ 1 ]], "visNetwork" )
  testthat::expect_equal( lGraph[[ 1 ]]$x$nodes$color, c( "skyblue", "grey" ) )
  testthat::expect_equal( lGraph[[ 1 ]]$x$edges$from, c( 2L, 1L ) )
  testthat::expect_equal( lGraph[[ 1 ]]$x$edges$to, c( 1L, 2L ) )
  testthat::expect_equal( lGraph[[ 1 ]]$x$edges$label, c( "0.75", "0.25" ) )

  lGraphWithoutEdges <- plotGraph(
    HypothesisName = c( "H1", "H2" ),
    w = c( 0.5, 0.5 ),
    G = matrix( 0, nrow = 2, ncol = 2 ),
    Title = "Initial Graph"
  )
  testthat::expect_null( lGraphWithoutEdges[[ 1 ]]$x$edges )

  lGraphWithoutEdgesWithText <- plotGraph(
    HypothesisName = c( "H1", "H2" ),
    w = c( 0.5, 0.5 ),
    G = matrix( 0, nrow = 2, ncol = 2 ),
    Title = "Initial Graph",
    Text = "Hypotheses"
  )
  testthat::expect_null( lGraphWithoutEdgesWithText[[ 1 ]]$x$edges )

  lInactiveGraph <- plotGraph(
    HypothesisName = c( "H1", "H2" ),
    w = NULL,
    G = NULL,
    Title = "Inactive Graph"
  )
  testthat::expect_equal( lInactiveGraph[[ 1 ]]$x$nodes$color, c( "grey", "grey" ) )
  testthat::expect_identical( search(), vSearchBefore )
} )

testthat::test_that( "AnalyzeLookCER exposes direct strategy adaptation arguments", {
  testthat::expect_false( "strategy_update" %in% names( formals( AnalyzeLookCER ) ) )
})

testthat::test_that( "CER Look 1 reuses the planned setup state", {
  d <- SetupAnalysisCER(
    nArms = 3,
    nEps = 1,
    nSampleSize = 300,
    lEpTypes = list( EP1 = "Continuous" ),
    lSigma = list( EP1 = c( 1, 1, 1 ) ),
    bCommonStdDev = TRUE,
    lCtrlProps = list( EP1 = NA ),
    vAllocRatios = c( 1, 1, 1 ),
    vWeights = c( 0.5, 0.5 ),
    mGMatrix = matrix( c( 0, 1, 1, 0 ), nrow = 2, byrow = TRUE ),
    strTestType = "Parametric"
  )

  state <- testthat::with_mocked_bindings(
    AnalyzeLookCER( d, vRawPVals = c( H1 = 0.1, H2 = 0.2 ) ),
    ComputeCERPlannedDesign = function( ... )
    {
      stop( "ComputeCERPlannedDesign should not be called during Look 1." )
    }
  )

  testthat::expect_s3_class( state, "CERAnalysisState" )
} )

testthat::test_that( "CER API advances two looks without console input", {
  d <- SetupAnalysisCER(
    nArms = 3,
    nEps = 1,
    nSampleSize = 300,
    lEpTypes = list( EP1 = "Continuous" ),
    lSigma = list( EP1 = c( 1, 1, 1 ) ),
    bCommonStdDev = TRUE,
    lCtrlProps = list( EP1 = NA ),
    vAllocRatios = c( 1, 1, 1 ),
    vWeights = c( 0.5, 0.5 ),
    mGMatrix = matrix( c( 0, 1, 1, 0 ), nrow = 2, byrow = TRUE ),
    strTestType = "Parametric"
  )
  state1 <- AnalyzeLookCER( d, vRawPVals = c( H1 = 0.1, H2 = 0.2 ) )
  state2 <- AnalyzeLookCER( state1, vRawPVals = c( H1 = 0.0001, H2 = 0.2 ) )

  testthat::expect_s3_class( state1, "CERAnalysisState" )
  testthat::expect_equal( state1$completed_looks, 1L )
  testthat::expect_equal( state2$completed_looks, 2L )
  testthat::expect_equal( length( state2$look_history ), 2L )
  testthat::expect_equal( state2$completion_reason, "final_look" )
  testthat::expect_true( is.data.frame( state2$results$stage2$intersection_rejection ) )
  testthat::expect_equal(
    state2$cumulative_stage2_pvalues[ c( "H1", "H2" ) ],
    c( H1 = 0.0002031669, H2 = 0.116977578 ),
    tolerance = 1e-8
  )
  testthat::expect_equal(
    state2$results$stage2$cumulative_pvalues,
    state2$cumulative_stage2_pvalues
  )
  testthat::expect_false( "design" %in% names( state2 ) )
} )

testthat::test_that( "CER API applies selection, sample size, and strategy updates", {
  d <- SetupAnalysisCER(
    nArms = 3,
    nEps = 2,
    nSampleSize = 210,
    lEpTypes = list( EP1 = "Continuous", EP2 = "Continuous" ),
    lSigma = list( EP1 = c( 1, 1, 1 ), EP2 = c( 1, 1, 1 ) ),
    lCtrlProps = list( EP1 = NA, EP2 = NA ),
    vAllocRatios = c( 1, 1, 1 ),
    vWeights = c( 0.5, 0.5, 0, 0 ),
    mGMatrix = matrix(
      c( 0, .5, .5, 0, .5, 0, 0, .5, 0, 1, 0, 0, 1, 0, 0, 0 ),
      nrow = 4, byrow = TRUE
    ),
    strTestType = "Parametric"
  )
  state1 <- AnalyzeLookCER(
    d, vRawPVals = c( H1 = .00045, H2 = .0952, H3 = .0225, H4 = .1104 )
  )
  testthat::expect_error(
    AnalyzeLookCER(
      state1, vRawPVals = c( H2 = .0299, H4 = .0586 ),
      vSelectHypo = c( "H2", "H4" ),
      vNewSampleSizes = c( 88, 87, 86 )
    ),
    "exactly one sample size"
  )
  state2 <- AnalyzeLookCER(
    state1, vRawPVals = c( H2 = .0299, H4 = .0586 ),
    vSelectHypo = c( "H2", "H4" ),
    vNewSampleSizes = c( ignored1 = 88, ignored2 = 87 ),
    vWeights = c( H2 = .5, H4 = .5 ),
    mGMatrix = matrix( c( 0, 1, 1, 0 ), nrow = 2, byrow = TRUE )
  )

  testthat::expect_equal( state2$selected_hypotheses, c( "H2", "H4" ) )
  testthat::expect_equal( state2$adapted_sample_allocation[ 2, "Control" ], 88 )
  testthat::expect_equal( state2$adapted_sample_allocation[ 2, "Treatment2" ], 87 )
  testthat::expect_equal( state2$completed_looks, 2L )
  testthat::expect_true( is.list( state2$adaptation ) )
  testthat::expect_equal(
    state2$cumulative_stage2_pvalues,
    c(
      H1 = NA_real_,
      H2 = 0.0111233933131594,
      H3 = NA_real_,
      H4 = 0.0234119137484848
    ),
    tolerance = 1e-12
  )
  testthat::expect_equal(
    as.logical( unlist( state2$results$stage2$primary_rejection ) ),
    c( TRUE, TRUE, FALSE, TRUE )
  )
  testthat::expect_equal(
    state2$adaptation$Stage2AdjBdry[ 3L, ],
    c(
      a12_adj = 0,
      a22_adj = 0.013733642749567,
      a32_adj = 0,
      a42_adj = 0.013733642749567
    ),
    tolerance = 1e-12
  )
  testthat::expect_equal( unname( state2$current_weights ), rep( 0, 4 ) )
  testthat::expect_equal( state2$current_G, matrix( 0, 4, 4 ) )

  state2Surviving <- AnalyzeLookCER(
    state1, vRawPVals = c( H2 = 0.9, H4 = 0.9 ),
    vSelectHypo = c( "H2", "H4" ),
    vWeights = c( H2 = 0.5, H4 = 0.5 ),
    mGMatrix = matrix( c( 0, 1, 1, 0 ), 2, byrow = TRUE )
  )
  mExpectedGraph <- matrix( 0, 4, 4 )
  mExpectedGraph[ 2, 4 ] <- mExpectedGraph[ 4, 2 ] <- 1
  testthat::expect_equal(
    state2Surviving$current_weights, c( H1 = 0, H2 = 0.5, H3 = 0, H4 = 0.5 )
  )
  testthat::expect_equal( state2Surviving$current_G, mExpectedGraph )
  state2Rejected <- AnalyzeLookCER(
    state1, vRawPVals = c( H2 = 0, H4 = 0.9 ),
    vSelectHypo = c( "H2", "H4" ),
    vWeights = c( H2 = 0.5, H4 = 0.5 ),
    mGMatrix = matrix( c( 0, 1, 1, 0 ), 2, byrow = TRUE )
  )
  testthat::expect_equal(
    state2Rejected$current_weights, c( H1 = 0, H2 = 0, H3 = 0, H4 = 1 )
  )
  testthat::expect_equal( state2Rejected$current_G, matrix( 0, 4, 4 ) )
} )

testthat::test_that( "CER API ignores sample-size adaptation names", {
  d <- SetupAnalysisCER(
    nArms = 3,
    nEps = 1,
    nSampleSize = 300,
    lEpTypes = list( EP1 = "Continuous" ),
    lSigma = list( EP1 = c( 1, 1, 1 ) ),
    bCommonStdDev = TRUE,
    lCtrlProps = list( EP1 = NA ),
    vAllocRatios = c( 1, 1, 1 ),
    vWeights = c( .5, .5 ),
    mGMatrix = matrix( c( 0, 1, 1, 0 ), nrow = 2, byrow = TRUE ),
    strTestType = "Parametric"
  )
  state1 <- AnalyzeLookCER( d, vRawPVals = c( H1 = .1, H2 = .2 ) )
  state2Unnamed <- AnalyzeLookCER(
    state1, vRawPVals = c( H1 = .01, H2 = .02 ),
    vNewSampleSizes = c( 175, 180, 185 )
  )
  state2Named <- AnalyzeLookCER(
    state1, vRawPVals = c( H1 = .01, H2 = .02 ),
    vNewSampleSizes = c( Treatment2 = 175, Control = 180, Treatment1 = 185 )
  )

  testthat::expect_equal(
    unlist( state2Unnamed$adapted_sample_allocation[ 2L, ] ),
    c( Control = 175, Treatment1 = 180, Treatment2 = 185 )
  )
  testthat::expect_equal(
    state2Named$adapted_sample_allocation,
    state2Unnamed$adapted_sample_allocation
  )
  testthat::expect_error(
    AnalyzeLookCER(
      state1, vRawPVals = c( H1 = .01, H2 = .02 ),
      vNewSampleSizes = c( 175, 175 )
    ),
    "exactly one sample size"
  )
  testthat::expect_error(
    AnalyzeLookCER(
      state1, vRawPVals = c( H1 = .01, H2 = .02 ),
      vNewSampleSizes = c( 175, 175, 175, 175 )
    ),
    "exactly one sample size"
  )
} )

testthat::test_that( "CER API supports non-parametric designs", {
  d <- SetupAnalysisCER(
    nArms = 3, nEps = 1, nSampleSize = 300,
    lEpTypes = list( EP1 = "Binary" ),
    lSigma = list( EP1 = rep( NA_real_, 3 ) ),
    lCtrlProps = list( EP1 = 0.4 ),
    vAllocRatios = c( 1, 1, 1 ),
    vWeights = c( 0.5, 0.5 ),
    mGMatrix = matrix( c( 0, 1, 1, 0 ), nrow = 2, byrow = TRUE ),
    strTestType = "Non-Parametric"
  )

  testthat::expect_true( is.list( d$Sigma ) )
  state1 <- AnalyzeLookCER( d, vRawPVals = c( H1 = 0.03, H2 = 0.2 ) )
  state2 <- AnalyzeLookCER(
    state1, vRawPVals = c( H1 = 0.01, H2 = 0.1 )
  )

  testthat::expect_s3_class( state2, "CERAnalysisState" )
  testthat::expect_equal(
    state2$cumulative_stage2_pvalues,
    c( H1 = 0.00146542862005128, H2 = 0.0666377148658839 ),
    tolerance = 1e-12
  )
  testthat::expect_equal(
    as.logical( unlist( state2$results$stage2$primary_rejection ) ),
    c( TRUE, FALSE )
  )
} )

testthat::test_that( "CER API supports binary-first mixed endpoints", {
  d <- SetupAnalysisCER(
    nArms = 3, nEps = 2, nSampleSize = 300,
    lEpTypes = list( EP1 = "Binary", EP2 = "Continuous" ),
    lSigma = list( EP1 = NA, EP2 = rep( 1, 3 ) ),
    lCtrlProps = list( EP1 = 0.4, EP2 = NA ),
    vAllocRatios = c( 1, 1, 1 ),
    vWeights = rep( 0.25, 4 ),
    mGMatrix = matrix( 0, nrow = 4, ncol = 4 ),
    strTestType = "Partly-Parametric"
  )

  testthat::expect_equal( length( d$Sigma$SigmaZ ), 2L )
  testthat::expect_equal( nrow( d$Sigma$SigmaZ[[ "EP2" ]] ), 4L )

  state1 <- AnalyzeLookCER(
    d, vRawPVals = c( H1 = 0.03, H2 = 0.2, H3 = 0.04, H4 = 0.3 )
  )
  state2 <- AnalyzeLookCER(
    state1, vRawPVals = c( H1 = 0.01, H2 = 0.1, H3 = 0.02, H4 = 0.2 )
  )

  testthat::expect_equal(
    state2$cumulative_stage2_pvalues,
    c(
      H1 = 0.00146542862005128,
      H2 = 0.0666377148658839,
      H3 = 0.00357108346346435,
      H4 = 0.167041296151069
    ),
    tolerance = 1e-12
  )
  testthat::expect_equal(
    as.logical( unlist( state2$results$stage2$primary_rejection ) ),
    c( TRUE, FALSE, TRUE, FALSE )
  )
} )

testthat::test_that( "CER computes later endpoint covariance rows within group", {
  d <- SetupAnalysisCER(
    nArms = 4, nEps = 2, nSampleSize = 400,
    lEpTypes = list( EP1 = "Continuous", EP2 = "Continuous" ),
    lSigma = list( EP1 = rep( 1, 4 ), EP2 = rep( 1, 4 ) ),
    lCtrlProps = list( EP1 = NA, EP2 = NA ),
    vAllocRatios = c( 1, 2, 3, 4 ),
    vWeights = rep( 1 / 6, 6 ),
    mGMatrix = matrix( 0, nrow = 6, ncol = 6 ),
    strTestType = "Parametric"
  )
  state <- AnalyzeLookCER(
    d, vRawPVals = setNames( rep( 0.2, 6 ), paste0( "H", 1:6 ) )
  )
  vEndpoint1 <- state$results$stage1$cer_pcer$data$CER[
    state$results$stage1$cer_pcer$data$SubSets == "P :1,2,3,NP:"
  ][[ 1L ]]
  vEndpoint2 <- state$results$stage1$cer_pcer$data$CER[
    state$results$stage1$cer_pcer$data$SubSets == "P :4,5,6,NP:"
  ][[ 1L ]]
  testthat::expect_equal( vEndpoint2, vEndpoint1, tolerance = 1e-8 )
} )

testthat::test_that( "CER reports conditional errors in endpoint group order", {
  cPlan <- SetupAnalysisCER(
    nArms = 3, nEps = 2, nSampleSize = 300,
    lEpTypes = list( EP1 = "Continuous", EP2 = "Continuous" ),
    lSigma = list( EP1 = rep( 1, 3 ), EP2 = rep( 1, 3 ) ),
    vAllocRatios = c( 1, 1, 1 ),
    vWeights = rep( 0.25, 4 ), mGMatrix = matrix( 0, 4, 4 ),
    strTestType = "Parametric"
  )
  vP <- c( H1 = 0.1, H2 = 0.2, H3 = 0.3, H4 = 0.4 )
  cLook1 <- AnalyzeLookCER( cPlan, vP )
  dfResult <- cLook1$results$stage1$cer_pcer$data
  iJoint <- which( dfResult$Hypotheses == "H1,H2,H3,H4" )
  iPlan <- which( rowSums( cPlan$planned_intersection_weights[ , 1:4 ] ) == 4 )
  vBoundary <- cPlan$plan_boundary$Stage2Bdry[ iPlan, ]
  mCorrelation <- matrix( c( 1, 0.5, 0.5, 1 ), 2, 2 )
  dFraction <- cPlan$info_frac[ 1 ]
  vExpected <- vapply( list( c( 1, 2 ), c( 3, 4 ) ), function( vIndices )
  {
    vUpper <- ( qnorm( vBoundary[ vIndices ], lower.tail = FALSE ) -
      sqrt( dFraction ) * qnorm( vP[ vIndices ], lower.tail = FALSE ) ) /
      sqrt( 1 - dFraction )
    return( 1 - as.numeric( mvtnorm::pmvnorm(
      upper = vUpper, corr = mCorrelation, algorithm = mvtnorm::Miwa( steps = 2048 )
    ) ) )
  }, numeric( 1 ) )
  testthat::expect_identical( dfResult$SubSets[ iJoint ], "P :1,2,3,4,NP:" )
  testthat::expect_gt( abs( diff( vExpected ) ), 1e-5 )
  testthat::expect_lt( max( abs( dfResult$CER[[ iJoint ]] - vExpected ) ), 1e-5 )
  testthat::expect_match(
    paste( as.character( cLook1$results$stage1$cer_pcer$table ), collapse = "\n" ),
    paste0( "CER :", paste( round( vExpected, 5 ), collapse = "," ) ),
    fixed = TRUE
  )
} )

testthat::test_that( "CER indexes non-parametric PCER by hypothesis", {
  d <- SetupAnalysisCER(
    nArms = 3, nEps = 2, nSampleSize = 300,
    lEpTypes = list( EP1 = "Binary", EP2 = "Continuous" ),
    lSigma = list( EP1 = rep( NA_real_, 3 ), EP2 = rep( 1, 3 ) ),
    lCtrlProps = list( EP1 = 0.4, EP2 = NA ),
    vAllocRatios = c( 1, 2, 4 ),
    vWeights = rep( 0.25, 4 ),
    mGMatrix = matrix( 0, nrow = 4, ncol = 4 ),
    strTestType = "Partly-Parametric"
  )
  vPValues <- c( H1 = 0.2, H2 = 0.4, H3 = 0.2, H4 = 0.2 )
  state <- AnalyzeLookCER( d, vRawPVals = vPValues )
  iRow <- which(
    state$results$stage1$cer_pcer$data$SubSets == "P :3,4,NP:2"
  )
  testthat::expect_equal(
    unname( state$results$stage1$cer_pcer$data$PCER[[ iRow ]][[ 1L ]] ),
    0.0009919540885684,
    tolerance = 1e-8
  )
} )

testthat::test_that( "CER API accepts full Look 2 p-value vectors after Look 1 rejection", {
  d <- SetupAnalysisCER(
    nArms = 3,
    nEps = 1,
    nSampleSize = 300,
    lEpTypes = list( EP1 = "Continuous" ),
    lSigma = list( EP1 = c( 1, 1, 1 ) ),
    bCommonStdDev = TRUE,
    lCtrlProps = list( EP1 = NA ),
    vAllocRatios = c( 1, 1, 1 ),
    vWeights = c( 0.5, 0.5 ),
    mGMatrix = matrix( c( 0, 1, 1, 0 ), nrow = 2, byrow = TRUE ),
    strTestType = "Parametric"
  )
  state1 <- AnalyzeLookCER( d, vRawPVals = c( H1 = 0.00001, H2 = 0.02 ) )
  state2 <- AnalyzeLookCER( state1, vRawPVals = c( H1 = 0.0001, H2 = 0.01 ) )

  testthat::expect_equal( state1$active_hypotheses, "H2" )
  testthat::expect_equal( state2$completed_looks, 2L )
} )

testthat::test_that( "CER API rejects invalid design and look inputs", {
  testthat::expect_error(
    SetupAnalysisCER( vInfoFracts = c( .5, .75, 1 ) ),
    "two"
  )
  testthat::expect_error(
    SetupAnalysisCER( dAlpha = 1 ),
    "alpha"
  )
  d <- SetupAnalysisCER( nEps = 1, lEpTypes = list( EP1 = "Continuous" ),
                        lSigma = list( EP1 = c( 1, 1, 1 ) ),
                        lCtrlProps = list( EP1 = NA ), bPlotGraphs = FALSE )
  testthat::expect_error(
    AnalyzeLookCER( d, vRawPVals = c( H1 = .1 ) ),
    "names"
  )
  state <- AnalyzeLookCER( d, vRawPVals = c( H1 = .1, H2 = .2 ) )
  testthat::expect_error(
    AnalyzeLookCER( state, vRawPVals = c( H1 = .1, H2 = .2 ),
                     vNewSampleSizes = c( Control = 1, Treatment1 = 1,
                                          Treatment2 = 1 ) ),
    "Look 1"
  )
  testthat::expect_false(
    "stage2_cumulative_sample_size" %in% names( formals( AnalyzeLookCER ) )
  )
  state$planned_sample_allocation <- state$planned_sample_allocation[ , -1L,
                                                                       drop = FALSE ]
  testthat::expect_error(
    AnalyzeLookCER( state, vRawPVals = c( H1 = .1, H2 = .2 ) ),
    "sample allocations"
  )
} )
