testthat::test_that( "PE planning builds fractional allocations and joint Z correlations", {
  testthat::expect_warning(
    cState <- SetupAnalysisCER(
      nArms = 2, nEps = 1, lEpTypes = list( EP1 = "Continuous" ),
      lSigma = stop( "PE standard deviations must not be evaluated" ),
      vFullPopulationSampleSizes = c( 101, 81 ),
      vSubpopulationSampleSizes = c( 51, 41 ),
      vInfoFracts = c( 0.4, 1 )
    ),
    "PE CER planning is complete"
  )

  testthat::expect_equal(
    unname( as.matrix( cState$allocation$cumulative$full ) ),
    rbind( c( 40.4, 32.4 ), c( 101, 81 ) )
  )
  testthat::expect_equal(
    unname( as.matrix( cState$allocation$incremental$subgroup ) ),
    rbind( c( 20.4, 16.4 ), c( 30.6, 24.6 ) )
  )
  dCorrelation <- sqrt( ( 1 / 101 + 1 / 81 ) / ( 1 / 51 + 1 / 41 ) )
  mPopulation <- matrix( c( 1, dCorrelation, dCorrelation, 1 ), 2, 2 )
  mLook <- matrix( c( 1, sqrt( 0.4 ), sqrt( 0.4 ), 1 ), 2, 2 )
  testthat::expect_equal(
    unname( cState$Sigma$SigmaZ$EP1 ), unname( kronecker( mLook, mPopulation ) )
  )
  testthat::expect_null( cState$Sigma$SigmaS )
  testthat::expect_null( cState$Sigma$InfoMatrix )
  testthat::expect_equal( dim( cState$plan_boundary$Stage2Bdry ), c( 3L, 2L ) )
  cLegacy <- cState
  cLegacy$allocation <- NULL
  cLegacy$planned_boundary <- NULL
  testthat::expect_output( print( cLegacy ), "PE planning incomplete" )
} )

testthat::test_that( "PE fixed and sequential boundaries match independent normal probabilities", {
  for( vInfo in list( 1, c( 0.5, 1 ) ) )
  {
    testthat::expect_warning(
      cState <- SetupAnalysisCER(
        nArms = 2, nEps = 1, lEpTypes = list( EP1 = "Continuous" ),
        vFullPopulationSampleSizes = c( 100, 100 ),
        vSubpopulationSampleSizes = c( 50, 50 ),
        vInfoFracts = vInfo, strTestType = "Parametric"
      ),
      "PE CER planning is complete"
    )
    dfWeights <- cState$planned_intersection_weights
    iJoint <- which( dfWeights$H1 == 1 & dfWeights$H2 == 1 )
    vBoundary1 <- cState$plan_boundary$Stage1Bdry[ iJoint, ]
    mPopulation <- matrix( c( 1, sqrt( 0.5 ), sqrt( 0.5 ), 1 ), 2, 2 )
    dCross1 <- 1 - as.numeric( mvtnorm::pmvnorm(
      upper = qnorm( 1 - vBoundary1 ), corr = mPopulation,
      algorithm = mvtnorm::Miwa( steps = 2048 )
    ) )
    dExpected1 <- if( length( vInfo ) == 1L ) 0.025 else
      rpact::getDesignGroupSequential(
        kMax = 2, alpha = 0.025, informationRates = vInfo, typeOfDesign = "asOF"
      )$alphaSpent[ 1 ]
    testthat::expect_lt( abs( dCross1 - dExpected1 ), 2e-6 )

    if( length( vInfo ) == 2L )
    {
      vBoundary2 <- cState$plan_boundary$Stage2Bdry[ iJoint, ]
      mLook <- matrix( c( 1, sqrt( 0.5 ), sqrt( 0.5 ), 1 ), 2, 2 )
      dCross2 <- 1 - as.numeric( mvtnorm::pmvnorm(
        upper = qnorm( 1 - c( vBoundary1, vBoundary2 ) ),
        corr = kronecker( mLook, mPopulation ),
        algorithm = mvtnorm::Miwa( steps = 2048 )
      ) )
      testthat::expect_lt( abs( dCross2 - 0.025 ), 2e-6 )
    } else
    {
      testthat::expect_null( cState$plan_boundary$Stage2Bdry )
    }
  }
} )

testthat::test_that( "PE first-look calibration resolves very small interim spending", {
  testthat::expect_warning(
    cState <- SetupAnalysisCER(
      nArms = 2, nEps = 1, lEpTypes = list( EP1 = "Continuous" ),
      vFullPopulationSampleSizes = c( 100, 100 ),
      vSubpopulationSampleSizes = c( 50, 50 ),
      vWeights = c( 0.05, 0.05 ),
      vInfoFracts = c( 0.5, 1 ),
      strTestType = "Non-Parametric",
      strDesignType = "asUser",
      vUserAlphaSpending = c( 1e-9, 0.025 )
    ),
    "PE CER planning is complete"
  )

  iJoint <- which(
    cState$planned_intersection_weights$H1 == 1 &
      cState$planned_intersection_weights$H2 == 1
  )
  vBoundary1 <- cState$plan_boundary$Stage1Bdry[ iJoint, ]
  dSpent <- sum( vBoundary1 )

  testthat::expect_lt( abs( dSpent / 1e-9 - 1 ), 1e-4 )
} )

testthat::test_that( "PE endpoint blocks preserve noncontiguous hypothesis indexing", {
  lTypes <- list( EP1 = "Continuous", EP2 = "Binary" )
  dfMap <- GetPECERHypoMap( 3, 2, lTypes )
  lSigma <- GetPECERPlannedCorrelation(
    c( 100, 100, 100 ), c( 50, 50, 50 ), c( 0.5, 1 ), 2, dfMap
  )
  testthat::expect_true( is.na( lSigma$correlation[ "H1", "H3" ] ) )
  testthat::expect_equal(
    rownames( lSigma$SigmaZ$EP1 ),
    paste0( rep( c( "H1", "H2", "H5", "H6" ), 2 ), "_look", rep( 1:2, each = 4 ) )
  )
  dActual <- ExitPECERProbability(
    hIDX = c( 1, 5 ), cJ1 = 0.05, cJ2 = 0.1, wJ = rep( 0.125, 8 ),
    Sigma = lSigma, HypoMap = dfMap
  )
  mPopulation <- matrix( c( 1, sqrt( 0.5 ), sqrt( 0.5 ), 1 ), 2, 2 )
  mLook <- matrix( c( 1, sqrt( 0.5 ), sqrt( 0.5 ), 1 ), 2, 2 )
  dExpected <- 1 - as.numeric( mvtnorm::pmvnorm(
    upper = qnorm( 1 - c( rep( 0.05 * 0.125, 2 ), rep( 0.1 * 0.125, 2 ) ) ),
    corr = kronecker( mLook, mPopulation ),
    algorithm = mvtnorm::Miwa( steps = 2048 )
  ) )
  testthat::expect_lt( abs( dActual - dExpected ), 2e-6 )
} )

testthat::test_that( "PE integration meets the agreed accuracy on an eight-dimensional block", {
  mPopulation <- CalculatePECorrelationMatrix(
    c( 101, 80, 90 ), c( 45, 40, 35 ), 1
  )
  mLook <- matrix( c( 1, sqrt( 0.5 ), sqrt( 0.5 ), 1 ), 2, 2 )
  set.seed( 987 )
  vSeed <- .Random.seed
  dProbability <- GetPECERNormalProbability(
    kronecker( mLook, mPopulation ),
    c( rep( 3.536912, 4 ), rep( 2.755358, 4 ) )
  )
  # Reference checked independently with high-resolution Miwa and Genz-Bretz.
  testthat::expect_lt( abs( dProbability - 0.9893192 ), 1e-5 )
  testthat::expect_identical( .Random.seed, vSeed )
} )

testthat::test_that( "PE integration falls back when Miwa rejects a singular block", {
  mCorrelation <- CalculatePECorrelationMatrix(
    c( 1, 1e20, 1e20 ), c( 0.5, 5e19, 5e19 ), 1
  )
  vUpper <- rep( 2, 4 )
  testthat::expect_error(
    mvtnorm::pmvnorm(
      upper = vUpper, corr = mCorrelation,
      algorithm = mvtnorm::Miwa( steps = 128, checkCorr = TRUE, maxval = 1e3 )
    ),
    "singular"
  )

  set.seed( 987 )
  vSeed <- .Random.seed
  dProbability <- GetPECERNormalProbability( mCorrelation, vUpper )

  testthat::expect_equal( dProbability, 0.9620088, tolerance = 1e-5 )
  testthat::expect_identical( .Random.seed, vSeed )
} )

testthat::test_that( "PE probability cache uses bounded buckets and exact inputs", {
  mCorrelation <- diag( 28 )
  vUpper <- rep( -Inf, 28 )
  lSigma <- list( SigmaZ = list( mCorrelation ) )
  dfHypoMap <- data.frame( Groups = rep( 1, 14 ) )
  hIDX <- seq_len( 14 )
  wJ <- rep( 1, 14 )
  eCache <- new.env( parent = emptyenv() )

  dCrossing <- ExitPECERProbability(
    hIDX = hIDX, cJ1 = 1, cJ2 = 1, wJ = wJ,
    Sigma = lSigma, HypoMap = dfHypoMap, eProbabilityCache = eCache
  )
  testthat::expect_equal( dCrossing, 1 )

  vCacheKeys <- ls( eCache, all.names = TRUE )
  testthat::expect_length( vCacheKeys, 1 )
  testthat::expect_lt( nchar( vCacheKeys, type = "bytes" ), 10000 )
  strKey <- vCacheKeys[ 1 ]
  testthat::expect_length( get( strKey, envir = eCache, inherits = FALSE ), 1 )

  lCacheBucket <- list(
    list(
      correlation = mCorrelation + diag( 28 ),
      upper = vUpper,
      crossing = 0.1
    ),
    list(
      correlation = mCorrelation,
      upper = rep( 0, 28 ),
      crossing = 0.2
    ),
    list(
      correlation = mCorrelation,
      upper = vUpper,
      crossing = 0.42
    )
  )
  assign( strKey, lCacheBucket, envir = eCache )

  testthat::expect_equal(
    ExitPECERProbability(
      hIDX = hIDX, cJ1 = 1, cJ2 = 1, wJ = wJ,
      Sigma = lSigma, HypoMap = dfHypoMap, eProbabilityCache = eCache
    ),
    0.42
  )
} )

testthat::test_that( "PE planning preserves parametric and non-parametric local tests", {
  vJointBoundaries <- numeric()
  for( strType in c( "Parametric", "Partly-Parametric", "Non-Parametric" ) )
  {
    testthat::expect_warning(
      cState <- SetupAnalysisCER(
        nArms = 2, nEps = 1, lEpTypes = list( EP1 = "Continuous" ),
        vFullPopulationSampleSizes = c( 100, 100 ),
        vSubpopulationSampleSizes = c( 50, 50 ),
        vInfoFracts = 1, strTestType = strType
      ),
      "PE CER planning is complete"
    )
    iJoint <- which(
      cState$planned_intersection_weights$H1 == 1 &
        cState$planned_intersection_weights$H2 == 1
    )
    vJointBoundaries <- c(
      vJointBoundaries, cState$plan_boundary$Stage1Bdry[ iJoint, 1 ]
    )
  }
  testthat::expect_equal( vJointBoundaries[ 1 ], vJointBoundaries[ 2 ] )
  testthat::expect_gt( vJointBoundaries[ 1 ], vJointBoundaries[ 3 ] )
  testthat::expect_equal( unname( vJointBoundaries[ 3 ] ), 0.0125, tolerance = 1e-7 )
} )

testthat::test_that( "PE planning supports near-identical populations and zero weights", {
  testthat::expect_warning(
    cState <- SetupAnalysisCER(
      nArms = 2, nEps = 1, lEpTypes = list( EP1 = "Continuous" ),
      vFullPopulationSampleSizes = c( 100, 100 ),
      vSubpopulationSampleSizes = c( 99, 99 )
    ),
    "PE CER planning is complete"
  )
  dfWeights <- cState$planned_intersection_weights
  iJoint <- which( dfWeights$H1 == 1 & dfWeights$H2 == 1 )
  vBoundary1 <- cState$plan_boundary$Stage1Bdry[ iJoint, ]
  vBoundary2 <- cState$plan_boundary$Stage2Bdry[ iJoint, ]
  mPopulation <- matrix( c( 1, sqrt( 0.99 ), sqrt( 0.99 ), 1 ), 2, 2 )
  mLook <- matrix( c( 1, sqrt( 0.5 ), sqrt( 0.5 ), 1 ), 2, 2 )
  dCrossing <- 1 - as.numeric( mvtnorm::pmvnorm(
    upper = qnorm( 1 - c( vBoundary1, vBoundary2 ) ),
    corr = kronecker( mLook, mPopulation ),
    algorithm = mvtnorm::Miwa( steps = 4096 )
  ) )
  testthat::expect_lt( abs( dCrossing - 0.025 ), 2e-6 )

  testthat::expect_warning(
    cZero <- SetupAnalysisCER(
      nArms = 2, nEps = 1, lEpTypes = list( EP1 = "Continuous" ),
      vFullPopulationSampleSizes = c( 100, 100 ),
      vSubpopulationSampleSizes = c( 50, 50 ),
      vWeights = c( 1, 0 ), strTestType = "Non-Parametric"
    ),
    "PE CER planning is complete"
  )
  iZero <- which(
    cZero$planned_intersection_weights$H1 == 0 &
      cZero$planned_intersection_weights$H2 == 1
  )
  testthat::expect_equal( unname( cZero$plan_boundary$Stage1Bdry[ iZero, ] ), c( 0, 0 ) )
  testthat::expect_equal( unname( cZero$plan_boundary$Stage2Bdry[ iZero, ] ), c( 0, 0 ) )
} )

testthat::test_that( "PE planning handles mixed endpoints and no early efficacy", {
  testthat::expect_warning(
    cState <- SetupAnalysisCER(
      nArms = 2, nEps = 2,
      lEpTypes = list( EP1 = "Continuous", EP2 = "Binary" ),
      lCtrlProps = list( EP1 = NA, EP2 = 0.3 ),
      vFullPopulationSampleSizes = c( 100, 100 ),
      vSubpopulationSampleSizes = c( 50, 50 ),
      strDesignType = "noEarlyEfficacy"
    ),
    "PE CER planning is complete"
  )
  testthat::expect_true( all( cState$plan_boundary$Stage1Bdry == 0 ) )
  dfWeights <- cState$planned_intersection_weights
  iDifferentEndpoints <- which(
    dfWeights$H1 == 1 & dfWeights$H2 == 1 &
      dfWeights$H3 == 0 & dfWeights$H4 == 0
  )
  testthat::expect_equal(
    unname( cState$plan_boundary$Stage2Bdry[ iDifferentEndpoints, 1:2 ] ),
    c( 0.0125, 0.0125 ), tolerance = 1e-4
  )
  testthat::expect_true( is.na( cState$Sigma$correlation[ "H1", "H2" ] ) )
} )
