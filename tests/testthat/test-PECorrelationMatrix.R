testthat::test_that( "CalculatePECorrelationMatrix matches balanced shared-control correlations", {
  mCorrelation <- CalculatePECorrelationMatrix(
    vFullPopulationSampleSizes = c( 100, 100, 100 ),
    vSubpopulationSampleSizes = c( 50, 50, 50 ),
    nEndpoints = 1
  )

  dNested <- sqrt( 0.5 )
  mExpected <- matrix(
    c(
      1, 0.5, dNested, dNested / 2,
      0.5, 1, dNested / 2, dNested,
      dNested, dNested / 2, 1, 0.5,
      dNested / 2, dNested, 0.5, 1
    ),
    byrow = TRUE, nrow = 4,
    dimnames = list( paste0( "H", 1:4 ), paste0( "H", 1:4 ) )
  )

  testthat::expect_equal( mCorrelation, mExpected, tolerance = 1e-12 )
} )

testthat::test_that( "CalculatePECorrelationMatrix corrects unequal cross-population correlations", {
  mCorrelation <- CalculatePECorrelationMatrix(
    vFullPopulationSampleSizes = c( 100, 100, 100 ),
    vSubpopulationSampleSizes = c( 100, 100, 25 ),
    nEndpoints = 1
  )

  mExpected <- matrix(
    c(
      1, 0.5, 1, 1 / sqrt( 10 ),
      0.5, 1, 0.5, sqrt( 0.4 ),
      1, 0.5, 1, 1 / sqrt( 10 ),
      1 / sqrt( 10 ), sqrt( 0.4 ), 1 / sqrt( 10 ), 1
    ),
    byrow = TRUE, nrow = 4,
    dimnames = list( paste0( "H", 1:4 ), paste0( "H", 1:4 ) )
  )

  testthat::expect_equal( mCorrelation, mExpected, tolerance = 1e-12 )
  testthat::expect_gte( min( eigen( mCorrelation, symmetric = TRUE )$values ), -1e-12 )
} )

testthat::test_that( "CalculatePECorrelationMatrix agrees with nested sample-mean covariance", {
  vFullSizes <- c( 120, 80, 70, 95 )
  vSubSizes <- c( 90, 55, 45, 60 )
  mFullMeanCovariance <- diag( 1 / vFullSizes )
  mSubMeanCovariance <- diag( 1 / vSubSizes )
  mMeanCovariance <- rbind(
    cbind( mFullMeanCovariance, mFullMeanCovariance ),
    cbind( mFullMeanCovariance, mSubMeanCovariance )
  )

  # Each row contrasts one treatment mean against its population's control mean.
  mPopulationContrasts <- matrix(
    c( -1, 1, 0, 0, -1, 0, 1, 0, -1, 0, 0, 1 ),
    byrow = TRUE, nrow = 3
  )
  mZero <- matrix( 0, nrow = 3, ncol = 4 )
  mContrasts <- rbind(
    cbind( mPopulationContrasts, mZero ),
    cbind( mZero, mPopulationContrasts )
  )
  mExpected <- stats::cov2cor( mContrasts %*% mMeanCovariance %*% t( mContrasts ) )
  dimnames( mExpected ) <- list( paste0( "H", 1:6 ), paste0( "H", 1:6 ) )

  mCorrelation <- CalculatePECorrelationMatrix( vFullSizes, vSubSizes, 1 )
  testthat::expect_equal( mCorrelation, mExpected, tolerance = 1e-12 )
  testthat::expect_gte( min( eigen( mCorrelation, symmetric = TRUE )$values ), -1e-12 )
} )

testthat::test_that( "CalculatePECorrelationMatrix repeats endpoint blocks in canonical order", {
  dNested <- sqrt( 0.5 )
  mEndpointExpected <- matrix(
    c(
      1, 0.5, dNested, dNested / 2,
      0.5, 1, dNested / 2, dNested,
      dNested, dNested / 2, 1, 0.5,
      dNested / 2, dNested, 0.5, 1
    ),
    byrow = TRUE, nrow = 4
  )
  mExpected <- matrix(
    NA_real_, nrow = 12, ncol = 12,
    dimnames = list( paste0( "H", 1:12 ), paste0( "H", 1:12 ) )
  )
  for( vIndices in list( c( 1, 2, 7, 8 ), c( 3, 4, 9, 10 ), c( 5, 6, 11, 12 ) ) )
  {
    mExpected[ vIndices, vIndices ] <- mEndpointExpected
  }

  mCorrelation <- CalculatePECorrelationMatrix( c( 100, 100, 100 ), c( 50, 50, 50 ), 3 )
  testthat::expect_equal( mCorrelation, mExpected, tolerance = 1e-12 )
} )

testthat::test_that( "CalculatePECorrelationMatrix accepts single treatments and non-integer counts", {
  mExpected <- matrix(
    c( 1, 0.5, 0.5, 1 ), nrow = 2,
    dimnames = list( c( "H1", "H2" ), c( "H1", "H2" ) )
  )

  testthat::expect_equal(
    CalculatePECorrelationMatrix( c( 80.5, 120.5 ), c( 20.125, 30.125 ), 1 ),
    mExpected, tolerance = 1e-12
  )
} )

testthat::test_that( "CalculatePECorrelationMatrix allows singular identical-population blocks", {
  mCorrelation <- CalculatePECorrelationMatrix( c( 100, 80, 60 ), c( 100, 80, 60 ), 1 )

  testthat::expect_equal( mCorrelation[ 1:2, ], mCorrelation[ 3:4, ], ignore_attr = TRUE )
  testthat::expect_equal( mCorrelation[ 1, 3 ], 1 )
  testthat::expect_equal( mCorrelation[ 2, 4 ], 1 )
  testthat::expect_gte( min( eigen( mCorrelation, symmetric = TRUE )$values ), -1e-12 )
  testthat::expect_lt( abs( det( mCorrelation ) ), 1e-12 )
} )

testthat::test_that( "CalculatePECorrelationMatrix is invariant to extreme common sample scaling", {
  vFullSizes <- c( 1, 2, 3 )
  vSubSizes <- vFullSizes / 2
  mExpected <- CalculatePECorrelationMatrix( vFullSizes, vSubSizes, 1 )

  for( dScale in c( 1e-310, 1e300 ) )
  {
    mCorrelation <- CalculatePECorrelationMatrix( vFullSizes * dScale, vSubSizes * dScale, 1 )
    testthat::expect_true( all( is.finite( mCorrelation ) ) )
    testthat::expect_equal( mCorrelation, mExpected, tolerance = 1e-12 )
  }
} )

testthat::test_that( "CalculatePECorrelationMatrix validates only computational sample requirements", {
  lCases <- list(
    list( full = c( "100", "80" ), sub = c( 50, 40 ), error = "numeric vectors" ),
    list( full = c( 100, 80 ), sub = c( "50", "40" ), error = "numeric vectors" ),
    list( full = matrix( c( 100, 80 ), nrow = 1 ), sub = c( 50, 40 ), error = "numeric vectors" ),
    list( full = c( 100, 80 ), sub = matrix( c( 50, 40 ), nrow = 1 ), error = "numeric vectors" ),
    list( full = c( 100, 80 ), sub = c( 50, 40, 30 ), error = "same length" ),
    list( full = numeric( 0 ), sub = numeric( 0 ), error = "at least one treatment" ),
    list( full = 100, sub = 50, error = "at least one treatment" ),
    list( full = c( NA_real_, 80 ), sub = c( 50, 40 ), error = "finite, non-missing" ),
    list( full = c( 100, 80 ), sub = c( 50, Inf ), error = "finite, non-missing" ),
    list( full = c( 100, NaN ), sub = c( 50, 40 ), error = "finite, non-missing" ),
    list( full = c( 100, 0 ), sub = c( 50, 40 ), error = "strictly positive" ),
    list( full = c( 100, 80 ), sub = c( -1, 40 ), error = "strictly positive" ),
    list( full = c( 100, 80 ), sub = c( 50, 81 ), error = "must not exceed" )
  )

  for( lCase in lCases )
  {
    testthat::expect_error(
      CalculatePECorrelationMatrix( lCase$full, lCase$sub, 1 ),
      regexp = lCase$error
    )
  }
} )

testthat::test_that( "CalculatePECorrelationMatrix requires a positive integer endpoint count", {
  lInvalidEndpoints <- list( NULL, c( 1, 2 ), "1", matrix( 1 ), NA_real_, NaN, Inf, 0, -1, 1.5 )
  for( nEndpoints in lInvalidEndpoints )
  {
    testthat::expect_error(
      CalculatePECorrelationMatrix( c( 100, 80 ), c( 50, 40 ), nEndpoints ),
      regexp = "nEndpoints must be a single positive integer"
    )
  }
} )
