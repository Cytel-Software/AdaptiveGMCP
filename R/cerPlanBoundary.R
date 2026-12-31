# --------------------------------------------------------------------------------------------------
#
# ©2025 Cytel, Inc.  All rights reserved.  Licensed pursuant to the GNU General Public License v3.0.
#
# --------------------------------------------------------------------------------------------------

# Calculate unrounded, look-wise cumulative and incremental sample sizes for
# the full population and subgroup from final sample sizes and information
# fractions. Return population-specific data frames in arm order.
GetPECERPlannedSampleSizes <- function(
    vFullPopulationSampleSizes, vSubpopulationSampleSizes, info_frac )
{
  vArmNames <- c(
    "Control", paste0( "Treatment", seq_len( length( vFullPopulationSampleSizes ) - 1L ) )
  )
  vLookNames <- paste0( "Look", seq_along( info_frac ) )
  lFinalSizes <- list(
    full = vFullPopulationSampleSizes,
    subgroup = vSubpopulationSampleSizes
  )
  lCumulative <- lapply( lFinalSizes, function( vSizes )
  {
    mSizes <- outer( info_frac, vSizes )
    dimnames( mSizes ) <- list( vLookNames, vArmNames )
    return( as.data.frame( mSizes ) )
  } )
  lIncremental <- lapply( lFinalSizes, function( vSizes )
  {
    mSizes <- outer( diff( c( 0, info_frac ) ), vSizes )
    dimnames( mSizes ) <- list( vLookNames, vArmNames )
    return( as.data.frame( mSizes ) )
  } )
  if( any( !is.finite( unlist( lCumulative ) ) ) ||
      any( unlist( lCumulative ) <= 0 ) ||
      any( !is.finite( unlist( lIncremental ) ) ) ||
      any( unlist( lIncremental ) <= 0 ) )
  {
    stop( "PE planned sample sizes must be representable as positive finite values." )
  }
  return( list(
    CumulativeSamples = lCumulative,
    IncrementalSamples = lIncremental
  ) )
}

# Construct the planned within-endpoint Z correlations from population sample
# sizes, endpoint map, and information fractions. Return the calculator's
# hypothesis-level matrix and endpoint-specific joint look matrices.
GetPECERPlannedCorrelation <- function(
    vFullPopulationSampleSizes, vSubpopulationSampleSizes, info_frac, nEps, HypoMap )
{
  mCorrelation <- CalculatePECorrelationMatrix(
    vFullPopulationSampleSizes, vSubpopulationSampleSizes, nEps
  )
  mLookCorrelation <- if( length( info_frac ) == 1L ) matrix( 1, 1, 1 ) else
    matrix( c( 1, sqrt( info_frac[ 1 ] ), sqrt( info_frac[ 1 ] ), 1 ), 2, 2 )
  lSigmaZ <- lapply( seq_len( nEps ), function( iEndpoint )
  {
    vIndices <- which( HypoMap$Groups == iEndpoint )
    mEndpoint <- mCorrelation[ vIndices, vIndices, drop = FALSE ]
    mJoint <- kronecker( mLookCorrelation, mEndpoint )
    vNames <- unlist( lapply( seq_along( info_frac ), function( iLook )
    {
      return( paste0( HypoMap$Hypothesis[ vIndices ], "_look", iLook ) )
    } ), use.names = FALSE )
    dimnames( mJoint ) <- list( vNames, vNames )
    return( mJoint )
  } )
  names( lSigmaZ ) <- paste0( "EP", seq_len( nEps ) )
  return( list( SigmaZ = lSigmaZ, correlation = mCorrelation ) )
}

# Plan PE allocations, Z correlations, and intersection boundaries from the
# setup inputs. Return the planning objects without enabling look analysis.
ComputePECERPlannedDesign <- function(
    vFullPopulationSampleSizes, vSubpopulationSampleSizes, info_frac,
    nEps, nHypothesis, alpha, typeOfDesign, deltaWT, deltaPT1, gammaA,
    userAlphaSpending, test.type, HypoMap, WH, mvtnorm_algo,
    bFixedSampleAnalysis = FALSE )
{
  lAllocation <- GetPECERPlannedSampleSizes(
    vFullPopulationSampleSizes, vSubpopulationSampleSizes, info_frac
  )
  lSigma <- GetPECERPlannedCorrelation(
    vFullPopulationSampleSizes, vSubpopulationSampleSizes, info_frac, nEps, HypoMap
  )
  lBoundary <- planBdryCER(
    nHypothesis = nHypothesis, nEps = nEps, nLooks = length( info_frac ),
    alpha = alpha, info_frac = info_frac, typeOfDesign = typeOfDesign,
    deltaWT = deltaWT, deltaPT1 = deltaPT1, gammaA = gammaA,
    userAlphaSpending = userAlphaSpending, test.type = test.type,
    Sigma = lSigma, WH = WH, HypoMap = HypoMap, Scale = "Z",
    planSSCum = lAllocation$CumulativeSamples, mvtnorm_algo = mvtnorm_algo,
    bFixedSampleAnalysis = bFixedSampleAnalysis, bIsPE = TRUE
  )
  return( list(
    allocation = lAllocation, Sigma = lSigma, plan_boundary = lBoundary
  ) )
}

# Integrate a PE Z-scale normal probability using `mCorrelation` and `vUpper`.
# Refine deterministic quadrature or use a checked stochastic integrator when
# quadrature cannot handle a nearly singular matrix. Return the probability.
GetPECERNormalProbability <- function( mCorrelation, vUpper )
{
  if( any( is.na( vUpper ) ) )
  {
    stop( "PE normal probability limits must not be missing." )
  }
  if( any( vUpper == -Inf ) )
  {
    return( 0 )
  }
  vFinite <- which( is.finite( vUpper ) )
  if( length( vFinite ) == 0L )
  {
    return( 1 )
  }
  mCorrelation <- mCorrelation[ vFinite, vFinite, drop = FALSE ]
  vUpper <- vUpper[ vFinite ]
  if( length( vUpper ) == 1L )
  {
    return( pnorm( vUpper ) )
  }
  bHadSeed <- exists( ".Random.seed", envir = .GlobalEnv, inherits = FALSE )
  if( bHadSeed )
  {
    vSeed <- get( ".Random.seed", envir = .GlobalEnv )
    on.exit( assign( ".Random.seed", vSeed, envir = .GlobalEnv ), add = TRUE )
  } else
  {
    on.exit( rm( ".Random.seed", envir = .GlobalEnv ), add = TRUE )
  }
  set.seed( 200295 )
  dTolerance <- 1e-5
  dPrevious <- NA_real_
  nConverged <- 0L
  cMiwaError <- NULL
  if( length( vUpper ) <= 4L )
  {
    for( nSteps in c( 128L, 256L, 512L, 1024L, 2048L, 4096L ) )
    {
      lMiwaResult <- tryCatch(
        list(
          probability = mvtnorm::pmvnorm(
            upper = vUpper, corr = mCorrelation,
            algorithm = mvtnorm::Miwa(
              steps = nSteps, checkCorr = TRUE, maxval = 1e3
            )
          ),
          error = NULL
        ),
        error = function( e )
        {
          return( list( probability = NULL, error = e ) )
        }
      )
      if( !is.null( lMiwaResult$error ) )
      {
        cMiwaError <- lMiwaResult$error
        break
      }
      dProbability <- lMiwaResult$probability
      dCurrent <- as.numeric( dProbability )
      if( !is.finite( dCurrent ) || dCurrent < 0 || dCurrent > 1 )
      {
        break
      }
      if( is.finite( dPrevious ) && abs( dCurrent - dPrevious ) <= 5e-7 )
      {
        nConverged <- nConverged + 1L
        if( nConverged == 2L )
        {
          return( dCurrent )
        }
      } else
      {
        nConverged <- 0L
      }
      dPrevious <- dCurrent
    }
  }
  set.seed( 200295 )
  dProbability <- mvtnorm::pmvnorm(
    upper = vUpper, corr = mCorrelation,
    algorithm = mvtnorm::GenzBretz( maxpts = 10000000, abseps = dTolerance, releps = 0 )
  )
  dError <- attr( dProbability, "error" )
  if( !is.finite( as.numeric( dProbability ) ) ||
      as.numeric( dProbability ) < 0 || as.numeric( dProbability ) > 1 ||
      is.null( dError ) ||
      !is.finite( dError ) || dError > dTolerance )
  {
    strError <- "PE normal probability integration did not achieve the required accuracy."
    if( !is.null( cMiwaError ) )
    {
      strError <- paste0(
        strError, " Miwa integration failed: ", conditionMessage( cMiwaError )
      )
    }
    stop( strError )
  }
  return( as.numeric( dProbability ) )
}

# Compute one- or two-look PE boundary-crossing probability for a connected
# hypothesis subset, its global weights, endpoint map, and Z correlations.
ExitPECERProbability <- function(
    hIDX, cJ1, cJ2 = NULL, wJ, Sigma, HypoMap, eProbabilityCache = NULL )
{
  iEndpoint <- unique( HypoMap$Groups[ hIDX ] )
  vGroup <- which( HypoMap$Groups == iEndpoint )
  vWithinGroup <- match( hIDX, vGroup )
  vIndices <- if( is.null( cJ2 ) ) vWithinGroup else
    c( vWithinGroup, vWithinGroup + length( vGroup ) )
  vUpper <- qnorm( wJ[ hIDX ] * cJ1, lower.tail = FALSE )
  if( !is.null( cJ2 ) )
  {
    vUpper <- c( vUpper, qnorm( wJ[ hIDX ] * cJ2, lower.tail = FALSE ) )
  }
  if( length( vUpper ) == 1L )
  {
    return( pnorm( vUpper, lower.tail = FALSE ) )
  }
  mCorrelation <- Sigma$SigmaZ[[ iEndpoint ]][ vIndices, vIndices, drop = FALSE ]
  if( !is.null( eProbabilityCache ) )
  {
    # Keep binding names bounded; exact inputs are compared within each bucket.
    strKey <- paste0( "d", length( vUpper ) )
    lCacheBucket <- if( exists( strKey, envir = eProbabilityCache, inherits = FALSE ) )
    {
      get( strKey, envir = eProbabilityCache, inherits = FALSE )
    } else
    {
      list()
    }
    for( lCacheEntry in lCacheBucket )
    {
      if( identical( lCacheEntry$correlation, unname( mCorrelation ) ) &&
          identical( lCacheEntry$upper, unname( vUpper ) ) )
      {
        return( lCacheEntry$crossing )
      }
    }
  }
  dCrossing <- 1 - GetPECERNormalProbability( mCorrelation, vUpper )
  if( !is.null( eProbabilityCache ) )
  {
    lCacheBucket[[ length( lCacheBucket ) + 1L ]] <- list(
      correlation = unname( mCorrelation ),
      upper = unname( vUpper ),
      crossing = dCrossing
    )
    assign( strKey, lCacheBucket, envir = eProbabilityCache )
  }
  return( dCrossing )
}

# Compute allocation, covariance, and boundaries from the CER design arguments.
# `compute_covariance` controls covariance calculation and
# `bFixedSampleAnalysis` enables the non-interactive single-look path.
# Return the planned allocation, covariance, and boundary objects.
ComputeCERPlannedDesign <- function(
    nEps, nLooks, nHypothesis, EpType, sigma, prop.ctr, allocRatio,
    SampleSize, alpha, info_frac, typeOfDesign, deltaWT, deltaPT1, gammaA,
    userAlphaSpending, test.type, HypoMap, CommonStdDev, WH, mvtnorm_algo,
    compute_covariance = TRUE, bFixedSampleAnalysis = FALSE )
{
  lAllocation <- getPlanAllocatedSamples(
    SS = SampleSize, allocRatio = allocRatio, info_frac = info_frac
  )
  dSigma <- if( isTRUE( compute_covariance ) ) getSigma(
    SS_Cum = lAllocation$CumulativeSamples, EpType = EpType,
    sigma = sigma, prop.ctr = prop.ctr, allocRatio = allocRatio,
    CommonStdDev = CommonStdDev, info_frac = info_frac,
    bPreserveDimensions = bFixedSampleAnalysis
  ) else NA
  lBoundary <- planBdryCER(
    nHypothesis = nHypothesis, nEps = nEps, nLooks = nLooks,
    alpha = alpha, info_frac = info_frac, typeOfDesign = typeOfDesign,
    deltaWT = deltaWT, deltaPT1 = deltaPT1, gammaA = gammaA,
    userAlphaSpending = userAlphaSpending, test.type = test.type,
    Sigma = dSigma, WH = WH, HypoMap = HypoMap, Scale = "Score",
    planSSCum = lAllocation$CumulativeSamples, mvtnorm_algo = mvtnorm_algo,
    bFixedSampleAnalysis = bFixedSampleAnalysis
  )
  return( list(
    allocation = lAllocation,
    Sigma = dSigma,
    plan_boundary = lBoundary
  ) )
}

# Compute planned CER boundaries from design, allocation, covariance and graph
# inputs. `bFixedSampleAnalysis` enables the non-interactive one-look path.
# Return the boundary matrices, formatted tables, and final critical points.
planBdryCER <- function(nHypothesis, nEps, nLooks, alpha, info_frac,
                        typeOfDesign, deltaWT, deltaPT1, gammaA,
                        userAlphaSpending, test.type, Sigma, WH,
                        HypoMap, Scale, planSSCum, mvtnorm_algo,
                        bFixedSampleAnalysis = FALSE, bIsPE = FALSE) {
  Method <- c()
  SubSets <- c()
  SignfLevelStage1 <- SignfLevelStage2 <- c()
  ePEProbabilityCache <- if (bIsPE) new.env(parent = emptyenv()) else NULL

  if (bFixedSampleAnalysis)
  {
    if (nLooks != 1L)
    {
      stop("A fixed-sample CER analysis must have exactly one look.")
    }
    # Parametric integration preserves an existing RNG seed. Initialize one
    # temporarily when the caller has not yet used R's random-number generator.
    if (!exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE))
    {
      set.seed(200295)
      on.exit(rm(".Random.seed", envir = .GlobalEnv), add = TRUE)
    }
    alpha1 <- alpha
  } else if(typeOfDesign == "WT"){
    alpha1 <- rpact::getDesignGroupSequential(
      kMax = nLooks, alpha = alpha,
      informationRates = info_frac,
      typeOfDesign = typeOfDesign,
      deltaWT = deltaWT
    )$alphaSpent[1]
  }else if(typeOfDesign == "PT"){
    alpha1 <- rpact::getDesignGroupSequential(
      kMax = nLooks, alpha = alpha,
      informationRates = info_frac,
      typeOfDesign = typeOfDesign,
      deltaPT1 = deltaPT1
    )$alphaSpent[1]
  }else if(typeOfDesign == "asHSD" || typeOfDesign == "asKD"){
    alpha1 <- rpact::getDesignGroupSequential(
      kMax = nLooks, alpha = alpha,
      informationRates = info_frac,
      typeOfDesign = typeOfDesign,
      gammaA = gammaA
    )$alphaSpent[1]
  }else if(typeOfDesign == "asUser"){
    alpha1 <- rpact::getDesignGroupSequential(
      kMax = nLooks, alpha = alpha,
      informationRates = info_frac,
      typeOfDesign = typeOfDesign,
      userAlphaSpending = userAlphaSpending
    )$alphaSpent[1]
  }else{
    alpha1 <- rpact::getDesignGroupSequential(
      kMax = nLooks, alpha = alpha,
      informationRates = info_frac,
      typeOfDesign = typeOfDesign
    )$alphaSpent[1]
  }
  if (bIsPE && typeOfDesign == "noEarlyEfficacy" && !bFixedSampleAnalysis)
  {
    alpha1 <- 0
  }


  Stage1Bdry <- matrix(0, nrow = nrow(WH), ncol = nHypothesis)
  Stage2Bdry <- if (bFixedSampleAnalysis) NULL else
    matrix(0, nrow = nrow(WH), ncol = nHypothesis)
  colnames(Stage1Bdry) <- paste("a", 1:nHypothesis, "1", sep = "")
  if (!is.null(Stage2Bdry))
  {
    colnames(Stage2Bdry) <- paste("a", 1:nHypothesis, "2", sep = "")
  }
#browser()
  for (i in 1:nrow(WH))
  {
    #print(i)
    J <- as.numeric(WH[i, 1:nHypothesis])
    w <- as.numeric(WH[i, (nHypothesis + 1):(2 * nHypothesis)])

    get_Sets <- connSets(J = J, w = w, test.type = test.type, HypoMap = HypoMap)
    conn_Sets <- get_Sets$connSets

    conn_Sets_name <- paste("(", paste(
      unlist(lapply(conn_Sets, function(x) {
        paste(x, collapse = ",")
      })),
      collapse = "),("
    ), ")", sep = "")

    SubSets <- c(SubSets, conn_Sets_name)
    Method <- c(Method, get_Sets$Method)
    siglev1 <- siglev2 <- list()
    bNoWeight <- (bFixedSampleAnalysis || bIsPE) && !any(w != 0)
    dIntersectionAlpha <- if (bNoWeight) 0 else alpha1
    siglev1 <- append(siglev1, round(dIntersectionAlpha, 10))
    siglev2 <- append(siglev2, if (bIsPE && bNoWeight) 0 else alpha)
    wJ <- as.numeric(w) # wJ : weights for the intersection J(including weights with 0)

    #=================================================================
    #Define function for total brdy crossing probability at stage 1
    #=================================================================
    totalbrdycrossingprobstage1 = function(cJ1){
      # ##########################
      # browser()
      # ##########################

    #siglev <- append(siglev, paste("S1:", alpha1))
    exitproblist = numeric()

    for (edx in conn_Sets) {
      if (bIsPE) {
        if (any(wJ[edx] != 0)) {
          exitproblist <- c(exitproblist, ExitPECERProbability(
            hIDX = edx, cJ1 = cJ1, wJ = wJ, Sigma = Sigma, HypoMap = HypoMap,
            eProbabilityCache = ePEProbabilityCache
          ))
        }
      } else if (length(edx) > 1) {
        ## Dunnett Weighted Parametric ##
        gIDX <- unique(HypoMap[edx, ]$Groups) # which endpoint
        #Exist probability for parametric sub-set at stage 1
        exitproblist <- c(exitproblist,
                          exitProbParamStage1(gIDX = gIDX, hIDX = edx, cJ1, wJ = wJ, 
                            Sigma, Scale, mvtnorm_algo = mvtnorm_algo, 
                            underNull = TRUE))

      } else {
        ## Non-Parametric ##
        #Exist probability for non parametric sub-set at stage 1
        exitproblist <- c(exitproblist, exitProbNParamStage1(cJ1, wJ, hIDX = edx))
      }
    }
    return(sum(na.omit(exitproblist)))
    }

    # Define the function to find the root
    searchcJ1 <- function(x) {
      totalbrdycrossingprobstage1(cJ1 = x) - alpha1
    }
    searchcJ1Normalized <- function(x) {
      searchcJ1(alpha1 * x) / alpha1
    }

    # An intersection with no effective weight cannot spend alpha or reject.
    cJ1 <- if (bNoWeight || (bIsPE && alpha1 == 0))
    {
      0
    } else if (bIsPE)
    {
      # Extend the upper bracket slightly to absorb tail-probability roundoff.
      alpha1 * uniroot(
        f = searchcJ1Normalized,
        interval = c( 0.999, ( 1 + 1E-6 ) / max( w[ w != 0 ] ) ),
        tol = if (bFixedSampleAnalysis) 1E-10 else 1E-6
      )$root
    } else
    {
      uniroot(
        f = searchcJ1,
        interval = c(alpha1 * 0.999, alpha1 / max(w[w != 0])),
        tol = if (bFixedSampleAnalysis) 1E-10 else 1E-6
      )$root
    }

    # Update Stage1 Bdry matrix
    Stage1Bdry[i, as.numeric(unlist(conn_Sets))] <- cJ1 * w[as.numeric(unlist(conn_Sets))]

    #=================================================================
    #Define function for total brdy crossing probability at stage 2
    #=================================================================
    if (!bFixedSampleAnalysis)
    {
      # Return the combined stage-2 crossing probability for multiplier cJ2.
      totalbrdycrossingprobstage2 <- function(cJ2)
      {
        # #########################
        # browser()
        # #########################
        #siglev <- append(siglev, paste("S2:", alpha))
        exitproblist <- numeric()
        for (edx in conn_Sets)
        {
          if (bIsPE)
          {
            if (any(wJ[edx] != 0)) {
              exitproblist <- c(exitproblist, ExitPECERProbability(
                hIDX = edx, cJ1 = cJ1, cJ2 = cJ2, wJ = wJ,
                Sigma = Sigma, HypoMap = HypoMap,
                eProbabilityCache = ePEProbabilityCache
              ))
            }
          } else if (length(edx) > 1)
          {
            ## Dunnett Weighted Parametric ##
            gIDX <- unique(HypoMap[edx, ]$Groups)
            #Exist probability for parametric sub-set at stage 2
            exitproblist <- c(exitproblist,
                              exitProbStage2(gIDX = gIDX, hIDX = edx, cJ2, cJ1 = cJ1, wJ = wJ,
                                             Sigma = Sigma, Scale = Scale,
                                             mvtnorm_algo = mvtnorm_algo, underNull = TRUE))
          } else
          {
            ## Non-Parametric ##
            PlanSSHyp <- getHypoSS(SS = planSSCum, HypoMap = HypoMap)
            ss1 <- PlanSSHyp[[1]][edx]
            ss2 <- PlanSSHyp[[2]][edx]
            #Exist probability for non parametric sub-set at stage 2
            exitproblist <- c(exitproblist,
                              exitProbStage2Nparam2(cJ2, cJ1, ss1 = ss1, ss2 = ss2,
                                                    wJ, hIDX = edx, t1 = info_frac[1],
                                                    mvtnorm_algo = mvtnorm_algo))
          }
        }
        return(sum(na.omit(exitproblist)))
      }

      # Return the stage-2 crossing-probability difference from alpha at x.
      searchcJ2 <- function(x)
      {
        return(totalbrdycrossingprobstage2(cJ2 = x) - alpha)
      }

      # Find the root using uniroot
      cJ2 <- if (bNoWeight) 0 else
        uniroot(f = searchcJ2 , interval = c((alpha - alpha1) * 0.999, alpha / max(w[w!= 0])), tol = 1E-6)$root

      # Update Stage2 Bdry matrix
      Stage2Bdry[i, as.numeric(unlist(conn_Sets))] <- cJ2 * w[as.numeric(unlist(conn_Sets))]
    }

    SignfLevelStage1 <- c(
      SignfLevelStage1,
      paste("(", paste(
        unlist(lapply(siglev1, function(x) {
          paste(x, collapse = ",")
        })),
        collapse = "),("
      ), ")", sep = "")
    )

    SignfLevelStage2 <- c(
      SignfLevelStage2,
      paste("(", paste(
        unlist(lapply(siglev2, function(x) {
          paste(x, collapse = ",")
        })),
        collapse = "),("
      ), ")", sep = "")
    )
  }
  #### Preparation of output tables ###

  # Intersection Weights#
  InterWeightsTab <- WH

  # Weight Table Preparation for outputs
  HypoTab <- WH[, 1:(ncol(WH) / 2), drop = !bFixedSampleAnalysis]
  InterHyp <- apply(HypoTab, 1, function(h) {
    paste(names(HypoTab)[which(h == 1)], collapse = ",")
  })
  InterWeight <- apply(WH, 1, function(h) {
    J <- which(h[1:(length(h) / 2)] == 1)
    w <- h[((length(h) / 2) + 1):length(h)]
    paste(w[J], collapse = ",")
  })
  WeightTab <- data.frame(
    "Hypothesis" = InterHyp,
    "Weights" = InterWeight,
    row.names = NULL
  )


  # Test procedure
  TestProcedureTab <- cbind(
    WH[, 1:(ncol(WH) / 2)],
    SubSets,
    Method,
    SignfLevelStage2
  )

  TestProcedureTab1 <- data.frame(
    "Hypotheses" = InterHyp, "Weights" = InterWeight,
    "SubSets" = SubSets, "Method" = Method,
    row.names = NULL
  )
  TestProcedureTab1 <- knitr::kable(TestProcedureTab1, align = "c")
  # Stage-1 Boundary
  Stage1BdryTab <- cbind(WH[, 1:(ncol(WH) / 2)], Stage1Bdry)
  stg1bdry <- c()

  for (hypIDX in 1:nrow(Stage1Bdry)) {
    J <- which(WH[hypIDX, 1:(length(WH) / 2)] == 1)
    stg1bdry <- c(
      stg1bdry,
      paste(round(Stage1Bdry[hypIDX, J], 10), collapse = ",")
    )
  }

  Stage1BdryTab1 <- knitr::kable(data.frame(
    "Hypotheses" = InterHyp,
    "Alpha" = SignfLevelStage1,
    "Stage1Boundary" = stg1bdry,
    row.names = NULL
  ), align = "c")


  PlanBdryTab <- list(
    "Test_Procedure" = TestProcedureTab1,
    "Stage1_Boundary" = Stage1BdryTab1
  )
  if (nLooks == 2) {
    Stage2BdryTab <- cbind(WH[, 1:(ncol(WH) / 2)], Stage2Bdry)
    stg2bdry <- c()
    for (hypIDX in 1:nrow(Stage2Bdry)) {
      J <- which(WH[hypIDX, 1:(length(WH) / 2)] == 1)
      stg2bdry <- c(
        stg2bdry,
        paste(round(Stage2Bdry[hypIDX, J], 10), collapse = ",")
      )
    }
    Stage2BdryTab1 <- knitr::kable(data.frame(
      "Hypotheses" = InterHyp,
      "Alpha" = SignfLevelStage2,
      "Stage2Boundary" = stg2bdry,
      row.names = NULL
    ), align = "c")

    PlanBdryTab <- list(
      "Test_Procedure" = TestProcedureTab1,
      "Stage1_Boundary" = Stage1BdryTab1,
      "Stage2_Boundary" = Stage2BdryTab1
    )
  }

  return(list(
    "Stage1Bdry" = Stage1Bdry,
    "Stage2Bdry" = Stage2Bdry,
    "PlanBdryTable" = PlanBdryTab,
    "CriticalPoints" = if (bFixedSampleAnalysis) cJ1 else c(cJ1, cJ2)
  ))
}
