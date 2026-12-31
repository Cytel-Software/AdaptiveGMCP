# Combine look-1 and incremental look-2 p-values with the planned fraction.
GetExpectedCumulativePValue <- function( vP1, vP2, dInfoFraction )
{
  return( 1 - pnorm(
    sqrt( dInfoFraction ) * qnorm( 1 - vP1 ) +
      sqrt( 1 - dInfoFraction ) * qnorm( 1 - vP2 )
  ) )
}

testthat::test_that( "PE planned look 2 uses planned boundaries and information", {
  dInfoFraction <- 0.4
  testthat::expect_warning(
    cPlan <- SetupAnalysisCER(
      nArms = 2, nEps = 1, lEpTypes = list( EP1 = "Continuous" ),
      vFullPopulationSampleSizes = c( 120, 100 ),
      vSubpopulationSampleSizes = c( 60, 30 ),
      vInfoFracts = c( dInfoFraction, 1 ), strTestType = "Parametric"
    ),
    "look-2 adaptations are not yet available"
  )
  vP1 <- c( H1 = 0.1, H2 = 0.2 )
  vP2 <- c( H1 = 0.004, H2 = 0.1 )
  cLook1 <- AnalyzeLookCER( cPlan, vP1 )
  testthat::expect_false( any( cLook1$current_rejection ) )
  cLook2 <- AnalyzeLookCER( cLook1, vP2[ c( "H2", "H1" ) ] )

  vExpectedP <- GetExpectedCumulativePValue( vP1, vP2, dInfoFraction )
  testthat::expect_equal( cLook2$cumulative_stage2_pvalues, vExpectedP )

  # Independent closed test with the planned look-2 boundaries.
  dfWeights <- cPlan$planned_intersection_weights
  mBoundary <- as.matrix( cPlan$plan_boundary$Stage2Bdry )
  vIntersectionRejected <- vapply( seq_len( nrow( dfWeights ) ), function( iRow )
  {
    vIn <- which( unlist( dfWeights[ iRow, c( "H1", "H2" ) ] ) == 1 )
    return( any( vExpectedP[ vIn ] <= mBoundary[ iRow, vIn ] ) )
  }, logical( 1 ) )
  vExpectedRejection <- vapply( c( "H1", "H2" ), function( strHypothesis )
  {
    return( all( vIntersectionRejected[ dfWeights[[ strHypothesis ]] == 1 ] ) )
  }, logical( 1 ) )
  testthat::expect_true( any( vExpectedRejection ) )
  testthat::expect_false( all( vExpectedRejection ) )
  testthat::expect_equal( cLook2$current_rejection, vExpectedRejection )
  testthat::expect_equal( unname( cLook2$stage2_boundary ), unname( cPlan$plan_boundary$Stage2Bdry ) )
  testthat::expect_null( cLook2$adapted_covariance )
  testthat::expect_identical( cLook2$adapted_sample_allocation, cPlan$allocation$cumulative )
  testthat::expect_true( cLook2$trial_completed )
  testthat::expect_equal( cLook2$completion_reason, "final_look" )
  testthat::expect_output( print( cLook2 ), "Final_Rejection_Status" )
  testthat::expect_error(
    AnalyzeLookCER( cLook2, vP2 ),
    "CER analysis requires a Look 1 state before Look 2"
  )
} )

testthat::test_that( "PE planned look 2 keeps look-1 rejections and updates the graph", {
  testthat::expect_warning(
    cPlan <- SetupAnalysisCER(
      nArms = 2, nEps = 1, lEpTypes = list( EP1 = "Continuous" ),
      vFullPopulationSampleSizes = c( 100, 100 ),
      vSubpopulationSampleSizes = c( 50, 50 ),
      vWeights = c( 0.5, 0.5 ),
      mGMatrix = matrix( c( 0, 1, 1, 0 ), 2, byrow = TRUE ),
      vInfoFracts = c( 0.5, 1 )
    ),
    "PE CER planning is complete"
  )
  cLook1 <- AnalyzeLookCER( cPlan, c( H1 = 0, H2 = 0.3 ) )
  testthat::expect_equal( cLook1$active_hypotheses, "H2" )
  cLook2 <- AnalyzeLookCER( cLook1, c( H2 = 0.001 ) )

  dExpectedP <- GetExpectedCumulativePValue( 0.3, 0.001, 0.5 )
  iSingle <- which(
    cPlan$planned_intersection_weights$H1 == 0 &
      cPlan$planned_intersection_weights$H2 == 1
  )
  dBoundary <- cPlan$plan_boundary$Stage2Bdry[ iSingle, 2 ]
  testthat::expect_lte( dExpectedP, dBoundary )
  testthat::expect_equal( unname( cLook2$cumulative_stage2_pvalues[ "H2" ] ), dExpectedP )
  testthat::expect_true( is.na( cLook2$cumulative_stage2_pvalues[ "H1" ] ) )
  testthat::expect_equal( cLook2$current_rejection, c( H1 = TRUE, H2 = TRUE ) )
  testthat::expect_equal( cLook2$previous_rejection, c( H1 = TRUE, H2 = FALSE ) )
  testthat::expect_equal( cLook2$current_weights, c( H1 = 0, H2 = 0 ) )
  testthat::expect_equal( cLook2$current_G, matrix( 0, 2, 2 ) )

  cRetained <- AnalyzeLookCER( cLook1, c( H1 = 0.5, H2 = 0.9 ) )
  testthat::expect_equal( cRetained$current_rejection, c( H1 = TRUE, H2 = FALSE ) )
  testthat::expect_equal( cRetained$current_weights, c( H1 = 0, H2 = 1 ) )
} )

testthat::test_that( "PE look 2 rejects adaptation arguments", {
  testthat::expect_warning(
    cPlan <- SetupAnalysisCER(
      nArms = 2, nEps = 1, lEpTypes = list( EP1 = "Continuous" ),
      vFullPopulationSampleSizes = c( 100, 100 ),
      vSubpopulationSampleSizes = c( 50, 50 )
    ),
    "PE CER planning is complete"
  )
  cLook1 <- AnalyzeLookCER( cPlan, c( H1 = 0.1, H2 = 0.2 ) )
  vP2 <- c( H1 = 0.01, H2 = 0.02 )
  lAdaptations <- list(
    vSelectHypo = list( vSelectHypo = "H1" ),
    vNewSampleSizes = list( vNewSampleSizes = c( 120, 120 ) ),
    vWeights = list( vWeights = c( 0.4, 0.6 ) ),
    mGMatrix = list( mGMatrix = matrix( 0, 2, 2 ) )
  )
  for( strArgument in names( lAdaptations ) )
  {
    testthat::expect_error(
      do.call( AnalyzeLookCER, c( list( cLook1, vP2 ), lAdaptations[[ strArgument ]] ) ),
      paste0( "PE CER look-2 adaptations are not yet available; remove ", strArgument, "\\." )
    )
  }
  testthat::expect_error(
    AnalyzeLookCER( cLook1, vP2, vSelectHypo = character( 0 ) ),
    "remove vSelectHypo"
  )
} )
