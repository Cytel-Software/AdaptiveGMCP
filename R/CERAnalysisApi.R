# --------------------------------------------------------------------------------------------------
#
# Non-interactive Conditional Error Rate analysis API
#
# --------------------------------------------------------------------------------------------------

# Validate one integer-valued scalar used by the public CER API.
# Parameters are the value, its argument name for error reporting, and its
# inclusive lower bound. Return the validated value as an integer.
.cer_validate_scalar_integer <- function( x, arg_name, minimum )
{
  if( length( x ) != 1L || !is.numeric( x ) || is.na( x ) ||
      !is.finite( x ) || x != as.integer( x ) || x < minimum )
  {
    stop( arg_name, " must be a single integer >= ", minimum, "." )
  }
  return( as.integer( x ) )
}

# Validate the complete set of inputs required to construct a CER design.
# Parameters are the design dimensions, endpoint inputs, graph inputs, testing
# settings, information fractions, spending settings, optional PE sample sizes,
# and flags for omitted PE graph defaults. Return invisibly after validation.
# settings, information fractions, spending settings, optional PE sample sizes,
# and flags for omitted PE graph defaults. Return invisibly after validation.
.cer_validate_design_inputs <- function(
    nArms, nEps, SampleSize, EpType, sigma, CommonStdDev, prop.ctr, allocRatio,
    WI, G, test.type, alpha, info_frac, typeOfDesign,
    deltaWT, deltaPT1, gammaA, userAlphaSpending, bIsPE = FALSE,
    vFullPopulationSampleSizes = NULL, vSubpopulationSampleSizes = NULL,
    bDefaultPEWeights = FALSE, bDefaultPEGraph = FALSE )
    deltaWT, deltaPT1, gammaA, userAlphaSpending, bIsPE = FALSE,
    vFullPopulationSampleSizes = NULL, vSubpopulationSampleSizes = NULL,
    bDefaultPEWeights = FALSE, bDefaultPEGraph = FALSE )
{
  nArms <- .cer_validate_scalar_integer( nArms, "nArms", 2L )
  nEps <- .cer_validate_scalar_integer( nEps, "nEps", 1L )
  nHypothesis <- nEps * ( nArms - 1L ) * if( bIsPE ) 2L else 1L
  nHypothesis <- nEps * ( nArms - 1L ) * if( bIsPE ) 2L else 1L

  if( xor( is.null( vFullPopulationSampleSizes ), is.null( vSubpopulationSampleSizes ) ) )
  {
    stop( "Both full-population and subgroup sample-size vectors must be supplied or omitted together." )
  }
  if( bIsPE )
  {
    ValidatePESampleSizes(
      vFullPopulationSampleSizes, vSubpopulationSampleSizes
    )
    if( length( vFullPopulationSampleSizes ) != nArms )
    {
      stop( "PE sample-size vectors must contain nArms values." )
    }
    if( any( vSubpopulationSampleSizes >= vFullPopulationSampleSizes ) )
    {
      stop( "Subgroup sample sizes must be strictly less than full-population sample sizes." )
    }
  }

  if( !bIsPE && ( length( SampleSize ) != 1L || !is.numeric( SampleSize ) ||
      is.na( SampleSize ) || !is.finite( SampleSize ) || SampleSize <= 0 ) )
  if( xor( is.null( vFullPopulationSampleSizes ), is.null( vSubpopulationSampleSizes ) ) )
  {
    stop( "Both full-population and subgroup sample-size vectors must be supplied or omitted together." )
  }
  if( bIsPE )
  {
    ValidatePESampleSizes(
      vFullPopulationSampleSizes, vSubpopulationSampleSizes
    )
    if( length( vFullPopulationSampleSizes ) != nArms )
    {
      stop( "PE sample-size vectors must contain nArms values." )
    }
    if( any( vSubpopulationSampleSizes >= vFullPopulationSampleSizes ) )
    {
      stop( "Subgroup sample sizes must be strictly less than full-population sample sizes." )
    }
  }

  if( !bIsPE && ( length( SampleSize ) != 1L || !is.numeric( SampleSize ) ||
      is.na( SampleSize ) || !is.finite( SampleSize ) || SampleSize <= 0 ) )
  {
    stop( "SampleSize must be a single finite positive number." )
  }
  if( !is.list( EpType ) || length( EpType ) != nEps ||
      any( !unlist( lapply( EpType, function( x ) length( x ) == 1L &&
        x %in% c( "Continuous", "Binary" ) ) ) ) )
  {
    stop( "EpType must be a list of Continuous or Binary endpoints." )
  }
  if( !bIsPE && any( unlist( EpType ) == "Continuous" ) &&
      ( !is.list( sigma ) || length( sigma ) != nEps ) )
  {
    stop( "sigma must be a list with one entry per endpoint." )
  }
  if( length( CommonStdDev ) != 1L || !is.logical( CommonStdDev ) ||
      is.na( CommonStdDev ) )
  {
    stop( "CommonStdDev must be a single logical value." )
  }
  if( any( unlist( EpType ) == "Binary" ) &&
      ( !is.list( prop.ctr ) || length( prop.ctr ) != nEps ) )
  {
    stop( "prop.ctr must be a list with one entry per endpoint." )
  }

  if( any( unlist( EpType ) == "Binary" ) &&
      ( !is.list( prop.ctr ) || length( prop.ctr ) != nEps ) )
  {
    stop( "prop.ctr must be a list with one entry per endpoint." )
  }

  # Endpoint-specific checks differ because continuous endpoints use sigma,
  # whereas binary endpoints use the control response proportion.
  for( iEndpoint in seq_len( nEps ) )
  {
    if( EpType[[ iEndpoint ]] == "Continuous" )
    {
      if( !bIsPE )
      {
        vSigma <- sigma[[ iEndpoint ]]
        if( !is.numeric( vSigma ) || length( vSigma ) != nArms ||
            anyNA( vSigma ) || any( !is.finite( vSigma ) ) || any( vSigma <= 0 ) )
        {
          stop( "sigma for each Continuous endpoint must contain nArms positive values." )
        }
      }
    } else
    {
      dProp <- prop.ctr[[ iEndpoint ]]
      if( length( dProp ) != 1L || !is.numeric( dProp ) || is.na( dProp ) ||
          !is.finite( dProp ) || dProp <= 0 || dProp >= 1 )
      {
        stop( "prop.ctr for each Binary endpoint must be in (0, 1)." )
      }
    }
  }
  if( !bIsPE && ( length( allocRatio ) != nArms || !is.numeric( allocRatio ) ||
  if( !bIsPE && ( length( allocRatio ) != nArms || !is.numeric( allocRatio ) ||
      anyNA( allocRatio ) || any( !is.finite( allocRatio ) ) ||
      any( allocRatio <= 0 ) ) )
      any( allocRatio <= 0 ) ) )
  {
    stop( "allocRatio must contain nArms finite positive values." )
  }
  if( !bDefaultPEWeights && ( !is.numeric( WI ) || length( WI ) != nHypothesis ||
      anyNA( WI ) || any( !is.finite( WI ) ) || any( WI < 0 ) ||
      sum( WI ) > 1 + 1e-8 ) )
  if( !bDefaultPEWeights && ( !is.numeric( WI ) || length( WI ) != nHypothesis ||
      anyNA( WI ) || any( !is.finite( WI ) ) || any( WI < 0 ) ||
      sum( WI ) > 1 + 1e-8 ) )
  {
    stop( sprintf(
      "WI must contain %d non-negative finite weights summing to at most 1.",
      nHypothesis
    ) )
    stop( sprintf(
      "WI must contain %d non-negative finite weights summing to at most 1.",
      nHypothesis
    ) )
  }
  if( !bDefaultPEGraph && ( !is.matrix( G ) || !is.numeric( G ) ||
  if( !bDefaultPEGraph && ( !is.matrix( G ) || !is.numeric( G ) ||
      !all( dim( G ) == c( nHypothesis, nHypothesis ) ) ||
      anyNA( G ) || any( !is.finite( G ) ) || any( G < 0 ) ) )
      anyNA( G ) || any( !is.finite( G ) ) || any( G < 0 ) ) )
  {
    stop( sprintf(
      "G must be a numeric matrix of size %dx%d matching WI, with non-negative finite entries.",
      nHypothesis, nHypothesis
    ) )
    stop( sprintf(
      "G must be a numeric matrix of size %dx%d matching WI, with non-negative finite entries.",
      nHypothesis, nHypothesis
    ) )
  }
  if( !bDefaultPEGraph &&
      ( any( diag( G ) != 0 ) || any( rowSums( G ) > 1 + 1e-8 ) ) )
  if( !bDefaultPEGraph &&
      ( any( diag( G ) != 0 ) || any( rowSums( G ) > 1 + 1e-8 ) ) )
  {
    stop( "G must have zero diagonal and row sums no greater than 1." )
  }
  if( !test.type %in% c( "Parametric", "Non-Parametric", "Partly-Parametric" ) )
  {
    stop( "Unsupported CER test.type." )
  }
  if( length( alpha ) != 1L || !is.numeric( alpha ) || is.na( alpha ) ||
      !is.finite( alpha ) || alpha <= 0 || alpha >= 1 )
  {
    stop( "alpha must be a single number in (0, 1)." )
  }
  for( lParameter in list(
    deltaWT = deltaWT, deltaPT1 = deltaPT1, gammaA = gammaA
  ) )
  {
    if( length( lParameter ) != 1L || !is.numeric( lParameter ) ||
        is.na( lParameter ) || !is.finite( lParameter ) )
    {
      stop( "CER spending-function parameters must be finite scalars." )
    }
  }
  if( !is.numeric( info_frac ) || !( length( info_frac ) %in% c( 1L, 2L ) ) ||
      anyNA( info_frac ) || any( !is.finite( info_frac ) ) ||
      any( info_frac <= 0 ) || any( info_frac > 1 ) ||
      any( diff( info_frac ) <= 0 ) || info_frac[ length( info_frac ) ] != 1 )
  {
    stop( "info_frac must be 1 or contain two strictly increasing values ending at 1." )
  }
  vDesignTypes <- c(
    "OF", "P", "WT", "PT", "HP", "WToptimum", "asOF", "asP",
    "asKD", "asHSD", "noEarlyEfficacy", "asUser"
  )
  if( length( typeOfDesign ) != 1L || !typeOfDesign %in% vDesignTypes )
  {
    stop( "Unsupported typeOfDesign." )
  }
  if( typeOfDesign == "asUser" && length( info_frac ) == 2L )
  {
    if( !is.numeric( userAlphaSpending ) ||
        length( userAlphaSpending ) != 2L ||
        anyNA( userAlphaSpending ) || any( !is.finite( userAlphaSpending ) ) ||
        any( userAlphaSpending <= 0 ) || any( userAlphaSpending >= 1 ) ||
        any( diff( userAlphaSpending ) <= 0 ) )
    {
      stop( "userAlphaSpending must contain two increasing values in (0, 1)." )
    }
  }

  return( invisible( TRUE ) )
}

# Build the legacy MCP-shaped list consumed by the existing CER analysis
# helpers from planned metadata in `state`. Return the initialized analysis list.
.cer_plan_mcp <- function( design )
{
  vHypotheses <- design$hypothesis_names
  dHypotheses <- length( vHypotheses )
  vFlags <- rep( FALSE, dHypotheses )
  names( vFlags ) <- vHypotheses
  return( list(
    CurrentLook = 0L,
    lEpType = design$EpType,
    IntialHypothesis = vHypotheses,
    test.type = design$test.type,
    IndexSet = vHypotheses,
    ArmsPresent = seq_len( design$nArms ),
    sigma = design$sigma,
    CommonStdDev = design$CommonStdDev,
    prop.ctr = design$prop.ctr,
    allocRatio = design$allocRatio,
    p_raw = rep( NA_real_, dHypotheses ),
    p_raw_stage1 = rep( NA_real_, dHypotheses ),
    WH_Prev = design$planned_intersection_weights,
    WH = design$planned_intersection_weights,
    MultipleWinners = TRUE,
    rej_flag_Prev = vFlags,
    rej_flag_Curr = vFlags,
    SelectionLook = integer( 0 ),
    SelectedIndex = character( 0 ),
    DroppedFlag = vFlags,
    LastLook = length( design$info_frac ),
    Modify = FALSE,
    ModificationLook = integer( 0 ),
    newWeights = NA,
    newG = NA,
    Stage1Obj = NULL,
    AllocSampleSize = design$allocation$cumulative,
    Stage2AllocSampleSize = design$allocation$cumulative,
    Stage2allocRatio = design$allocRatio,
    Stage2CumPValues = rep( NA_real_, dHypotheses ),
    AdaptObj = NULL,
    allGraphsPrev = design$planned_graphs,
    allGraphs = design$planned_graphs,
    HypoMap = design$hypothesis_map,
    SubText = design$plot_text
  ) )
}

# Reconstruct the MCP-shaped analysis object from the current `state`, so
# look-2 helpers receive the fields persisted after look 1.
.cer_state_mcp <- function( state )
{
  mcpObj <- .cer_plan_mcp( state )
  mcpObj$CurrentLook <- state$completed_looks
  mcpObj$IndexSet <- state$active_hypotheses
  mcpObj$ArmsPresent <- state$continuing_arms
  mcpObj$WH_Prev <- state$wh_previous
  mcpObj$WH <- state$intersection_weights
  mcpObj$rej_flag_Prev <- state$previous_rejection
  mcpObj$rej_flag_Curr <- state$current_rejection
  mcpObj$DroppedFlag <- state$dropped_hypotheses
  mcpObj$SelectedIndex <- state$selected_hypotheses
  mcpObj$SelectionLook <- state$selection_looks
  mcpObj$allGraphsPrev <- state$all_graphs_previous
  mcpObj$allGraphs <- state$all_graphs
  mcpObj$AllocSampleSize <- state$planned_sample_allocation
  mcpObj$Stage2AllocSampleSize <- state$adapted_sample_allocation
  mcpObj$Stage2allocRatio <- state$adapted_alloc_ratio
  mcpObj$Stage1Obj <- list(
    HypoMap = state$hypothesis_map,
    info_frac = state$info_frac,
    AllocSampleSize = state$allocation$cumulative,
    Sigma = state$Sigma,
    WH = state$planned_intersection_weights,
    plan_Bdry = state$plan_boundary
  )
  mcpObj$p_raw_stage1 <- state$p_stage1
  mcpObj$AdaptObj <- state$adaptation
  return( mcpObj )
}

# Match current intersection weights `wh` to corresponding rows in planned
# weights `planned_wh` and `boundary`, preserving current intersection order.
# Return the selected boundary rows.
.cer_map_boundary_rows <- function( wh, planned_wh, boundary )
{
  if( nrow( wh ) == 0L )
  {
    return( boundary[ numeric( 0 ), , drop = FALSE ] )
  }
  # Encode each intersection by its hypothesis indicator pattern for matching.
  vCurrent <- apply( wh[ , grep( "^H", names( wh ) ), drop = FALSE ], 1L,
    paste0, collapse = "" )
  vPlanned <- apply( planned_wh[ , grep( "^H", names( planned_wh ) ), drop = FALSE ],
    1L, paste0, collapse = "" )
  vIndex <- match( vCurrent, vPlanned )
  if( anyNA( vIndex ) )
  {
    stop( "Current intersection hypotheses are incompatible with the planned design." )
  }
  return( boundary[ vIndex, , drop = FALSE ] )
}

# Calculate structured CER/PCER results for `design` using surviving
# intersections `wh`, stage-1 p-values `p_stage1`, and planned `boundary`.
# Return the structured CER/PCER result or an empty result when none remain.
.cer_structured_cer <- function( design, wh, p_stage1)
{
  if( nrow( wh ) == 0L )
  {
    return( list( table = NULL, data = data.frame() ) )
  }
  mBoundary <- .cer_map_boundary_rows(
    wh = wh,
    planned_wh = design$planned_intersection_weights,
    boundary = design$plan_boundary$Stage2Bdry
  )
  return( getCER(
    b2 = mBoundary,
    WH = wh,
    p1 = p_stage1,
    test.type = design$test.type,
    HypoMap = design$hypothesis_map,
    CommonStdDev = design$CommonStdDev,
    allocRatio = design$allocRatio,
    sigma = design$sigma,
    Sigma = design$Sigma,
    AllocSampleSize = design$allocation$cumulative,
    EpType = design$EpType,
    prop.ctr = design$prop.ctr,
    t1 = design$info_frac[ 1L ],
    mvtnorm_algo = design$mvtnorm_algo,
    structured = TRUE
  ) )
}

# Validate and order look-2 incremental p-values `p_raw` for the
# `active_hypotheses`, using `initial_hypotheses` as the accepted full set.
# Return p-values ordered by the active hypotheses.
.cer_validate_stage2_pvalues <- function( p_raw, active_hypotheses, initial_hypotheses )
{
    p_non_missing <- p_raw[ !is.na( p_raw ) ]
    if( !is.numeric( p_raw ) || is.null( names( p_raw ) ) ||
      all( is.na( p_raw ) ) || !all( is.finite( p_non_missing ) ) ||
      !all( p_non_missing >= 0 & p_non_missing <= 1 ) )
  {
    stop( "p_raw must be a named numeric vector with values in [0, 1]." )
  }
  if( anyDuplicated( names( p_raw ) ) || anyNA( names( p_raw ) ) ||
      any( !nzchar( names( p_raw ) ) ) ||
      any( !names( p_raw ) %in% initial_hypotheses ) )
  {
    stop( "p_raw names must be unique and belong to the planned hypotheses." )
  }
  if( setequal( names( p_raw ), active_hypotheses ) )
  {
    return( p_raw[ active_hypotheses ] )
  }
  if( setequal( names( p_raw ), initial_hypotheses ) )
  {
    return( p_raw[ active_hypotheses ] )
  }
  stop(
    "p_raw names must match the current active hypotheses or the full planned ",
    "hypothesis set."
  )
}

# Confirm that persisted analysis fields remain compatible with the planned
# metadata in `state`. Return invisibly after all checks pass.
.cer_validate_state_compatibility <- function( state )
{
  if( !identical( names( state$current_rejection ), state$hypothesis_names ) ||
      length( state$p_stage1 ) != length( state$hypothesis_names ) ||
      !identical( names( state$p_stage1 ), state$hypothesis_names ) )
  {
    stop( "state has incompatible hypothesis names." )
  }
  if( !is.data.frame( state$WH ) ||
      ncol( state$WH ) != ncol( state$planned_intersection_weights ) ||
      !identical(
        names( state$WH )[ grep( "^H", names( state$WH ) ) ],
        names( state$planned_intersection_weights )[
          grep( "^H", names( state$planned_intersection_weights ) )
        ]
      ) )
  {
    stop( "state has incompatible intersection weights." )
  }
  if( !is.matrix( state$current_G ) ||
      !all( dim( state$current_G ) == dim( state$G ) ) )
  {
    stop( "state has incompatible transition matrices." )
  }
  if( !is.data.frame( state$planned_sample_allocation ) ||
      !identical( colnames( state$planned_sample_allocation ),
                  colnames( state$allocation$cumulative ) ) )
  {
    stop( "state has incompatible sample allocations." )
  }
  return( invisible( TRUE ) )
}

# Initialize the analysis fields that accompany the planned design metadata.
# Return the initial CERAnalysisState used for graphing and, when planned, look 1.
# Return the initial CERAnalysisState used for graphing and, when planned, look 1.
.cer_initial_state <- function( design )
{
  vHypotheses <- design$hypothesis_names
  vFlags <- rep( FALSE, length( vHypotheses ) )
  names( vFlags ) <- vHypotheses
  vPValues <- rep( NA_real_, length( vHypotheses ) )
  names( vPValues ) <- vHypotheses
  lPlannedAllocation <- if( is.null( design$allocation ) ) NULL else
    design$allocation$cumulative
  lPlannedAllocation <- if( is.null( design$allocation ) ) NULL else
    design$allocation$cumulative
  return( new_cer_analysis_state( c(
    design,
    list(
      completed_looks = 0L,
      active_hypotheses = vHypotheses,
      continuing_arms = seq_len( design$nArms ),
      previous_rejection = vFlags,
      current_rejection = vFlags,
      dropped_hypotheses = vFlags,
      selected_hypotheses = character( 0 ),
      selection_looks = integer( 0 ),
      intersection_weights = design$planned_intersection_weights,
      wh_previous = design$planned_intersection_weights,
      WH = design$planned_intersection_weights,
      all_graphs = design$planned_graphs,
      all_graphs_previous = design$planned_graphs,
      allGraphs = design$planned_graphs,
      current_weights = design$WI,
      current_G = design$G,
      p_stage1 = vPValues,
      incremental_stage2_pvalues = NULL,
      cumulative_stage2_pvalues = NULL,
      planned_sample_allocation = lPlannedAllocation,
      planned_sample_allocation = lPlannedAllocation,
      adapted_sample_allocation = if( length( design$info_frac ) == 1L )
        NULL else lPlannedAllocation,
        NULL else lPlannedAllocation,
      adapted_alloc_ratio = if( length( design$info_frac ) == 1L )
        NULL else design$allocRatio,
      adapted_covariance = NULL,
      stage2_boundary = NULL,
      adaptation = NULL,
      results = list(),
      trial_completed = FALSE,
      completion_reason = NULL,
      look_history = list()
    )
  ) ) )
}

# Convert `design`, the look-1 MCP object `mcpObj`, stage-1 result `stage1`,
# and structured CER result `cer_result` into the state object used to
# continue the trial. Return the updated CERAnalysisState with look-1 history.
.cer_new_state <- function( design, mcpObj, stage1, cer_result )
{
  lPrimary <- stage1$Stage1Obj$Stage1Analysis$PrimaryHypoTest
  vRejected <- as.logical( unlist( lPrimary[ 1L, ] ) )
  names( vRejected ) <- design$hypothesis_names
  vActive <- design$hypothesis_names[ !vRejected ]
  vDropped <- rep( FALSE, length( vRejected ) )
  names( vDropped ) <- names( vRejected )
  mcpObj$rej_flag_Prev <- vRejected
  mcpObj$rej_flag_Curr <- vRejected
  mcpObj$IndexSet <- vActive

  # Keep both the current analysis fields and user-facing results so later
  # calls can resume without recomputing look 1.
  lAnalysisState <- list(
    completed_looks = 1L,
    active_hypotheses = vActive,
    continuing_arms = sort( unique( c( 1L, design$hypothesis_map$Treatment[
      design$hypothesis_map$Hypothesis %in% vActive ] ) ) ),
    previous_rejection = vRejected,
    current_rejection = vRejected,
    dropped_hypotheses = vDropped,
    selected_hypotheses = character( 0 ),
    selection_looks = integer( 0 ),
    intersection_weights = mcpObj$WH,
    wh_previous = mcpObj$WH_Prev,
    WH = mcpObj$WH,
    all_graphs = mcpObj$allGraphs,
    all_graphs_previous = mcpObj$allGraphs,
    allGraphs = mcpObj$allGraphs,
    current_weights = design$WI,
    current_G = design$G,
    p_stage1 = mcpObj$p_raw_stage1,
    incremental_stage2_pvalues = NULL,
    cumulative_stage2_pvalues = NULL,
    planned_sample_allocation = design$allocation$cumulative,
    adapted_sample_allocation = if( length( design$info_frac ) == 1L )
      NULL else design$allocation$cumulative,
    adapted_alloc_ratio = if( length( design$info_frac ) == 1L )
      NULL else design$allocRatio,
    adapted_covariance = NULL,
    stage2_boundary = NULL,
    adaptation = NULL,
    results = list(
      stage1 = list(
        primary_rejection = lPrimary,
        intersection_rejection = stage1$Stage1Obj$Stage1Analysis$IntersectHypoTest,
        planned_sample_allocation = stage1$Stage1Obj$AllocSampleSize,
        covariance = stage1$Stage1Obj$Sigma,
        planned_boundary = stage1$Stage1Obj$plan_Bdry,
        cer_pcer = cer_result,
        stage1_tables = stage1$Stage1Tables
      )
    ),
    trial_completed = length( vActive ) == 0L || length( design$info_frac ) == 1L,
    completion_reason = if( length( vActive ) == 0L )
      "all_hypotheses_dropped" else if( length( design$info_frac ) == 1L )
        "final_look" else NULL,
    look_history = list(
      list(
        look = 1L,
        inputs = list( p_raw = mcpObj$p_raw_stage1 ),
        decisions = list(
          rejected = vRejected,
          active_hypotheses = vActive
        ),
        results = list(
          primary_rejection = lPrimary,
          intersection_rejection = stage1$Stage1Obj$Stage1Analysis$IntersectHypoTest,
          cer_pcer = cer_result
        )
      )
    )
  )
  design[ names( lAnalysisState ) ] <- lAnalysisState
  return( new_cer_analysis_state( design ) )
}

#' Set up a one- or two-look CER analysis state
#'
#' For non-PE designs, `SetupAnalysisCER()` normalizes all planning inputs and
#' computes the planned allocation, covariance, graph intersections, and CER
#' boundaries. It returns
#' For non-PE designs, `SetupAnalysisCER()` normalizes all planning inputs and
#' computes the planned allocation, covariance, graph intersections, and CER
#' boundaries. It returns
#' the initial state used by `AnalyzeLookCER()` and `PlotGraphCER()`. For a
#' one-look design the full type-I error is used at the only look; no
#' conditional error or second-look adaptation is calculated. As in the
#' existing CER calibration, each intersection with nonzero effective weight
#' is calibrated to the full type-I error even when its weights sum to less
#' than one. Its decisions can therefore differ from PC when graph weight is
#' lost.
#'
#' Population-enrichment setup computes planned allocations, Z-statistic
#' correlations, and boundaries, but analysis is still under development.
#' Setup warns that `AnalyzeLookCER()` cannot yet analyze a PE state.
#' Multivariate PE probability integration targets an estimated absolute error
#' of at most `1e-5` per probability and errors if its convergence criteria are
#' not met. The error estimate is not a mathematical guarantee.
#'
#' @param nArms Number of arms including control.
#' @param nEps Number of endpoints.
#' @param nSampleSize Planned total sample size. Ignored for PE setup.
#' @param nSampleSize Planned total sample size. Ignored for PE setup.
#' @param lEpTypes Endpoint-type list containing `"Continuous"` or `"Binary"`.
#'   Unnamed entries are assigned endpoint names automatically.
#' @param lSigma Endpoint-specific arm standard deviations. For a design with
#'   at least one continuous endpoint, supply one list entry per endpoint;
#'   continuous entries contain values ordered control, treatment 1, treatment
#'   2, and so on. Binary entries may be `NA`. Ignored for binary-only and PE
#'   designs; PE planning assumes common outcome variance across arms and
#'   populations within each endpoint under the null.
#' @param bCommonStdDev Whether treatment standard deviations equal control.
#' @param lCtrlProps Endpoint-specific binary control arm proportions. For a
#'   design with at least one binary endpoint, supply one list entry per
#'   endpoint; continuous entries may be `NA`. Ignored for continuous-only
#'   designs.
#' @param lCtrlProps Endpoint-specific binary control arm proportions. For a
#'   design with at least one binary endpoint, supply one list entry per
#'   endpoint; continuous entries may be `NA`. Ignored for continuous-only
#'   designs.
#' @param vAllocRatios Arm allocation ratios, control first, followed by
#'   treatment 1, treatment 2, and so on. Ignored for PE setup.
#' @param vWeights Initial graph weights. If omitted, equal weights are assigned
#'   across all hypotheses in the selected mode.
#' @param mGMatrix Initial graph transition matrix. If omitted, a zero matrix is
#'   created with dimensions matching the selected mode.
#'   treatment 1, treatment 2, and so on. Ignored for PE setup.
#' @param vWeights Initial graph weights. If omitted, equal weights are assigned
#'   across all hypotheses in the selected mode.
#' @param mGMatrix Initial graph transition matrix. If omitted, a zero matrix is
#'   created with dimensions matching the selected mode.
#' @param strTestType CER test type: `"Parametric"`, `"Non-Parametric"`, or
#'   `"Partly-Parametric"`.
#' @param dAlpha One-sided type-I error rate.
#' @param vInfoFracts Either `c(1)` for a fixed-sample design or two strictly
#'   increasing cumulative information fractions ending at 1.
#' @param strDesignType Group-sequential design type. Ignored for one look.
#' @param dDeltaWT Wang--Tsiatis parameter. Ignored for one look.
#' @param dDeltaPT1 Pampallona--Tsiatis parameter. Ignored for one look.
#' @param dGammaA Alpha-spending parameter. Ignored for one look.
#' @param vUserAlphaSpending Cumulative spending for `strDesignType = "asUser"`
#'   in a two-look design. Ignored for one look. Supplying any non-default
#'   sequential-design or spending parameter for one look produces a warning.
#' @param bPlotGraphs If `TRUE`, plot the initial graph.
#' @param vFullPopulationSampleSizes,vSubpopulationSampleSizes Optional planned
#'   final cumulative sample-size vectors for the full population and nested
#'   subgroup, respectively. Supply both or neither. Each must contain `nArms`
#'   finite positive values in control-first arm order; subgroup sizes must be
#'   strictly smaller than full-population sizes in each arm. The same per-arm
#'   sample sizes apply across endpoints, and endpoint parameters apply to both
#'   populations; see [CalculatePECorrelationMatrix()] for model assumptions.
#'   Planned sample sizes at each look are proportional to `vInfoFracts` and
#'   are not rounded. Actual look-1 sample sizes are assumed to equal the plan.
#'   Hypotheses are ordered by population (full first), endpoint, then treatment.
#' @return An initial `CERAnalysisState` object.
#' @export
SetupAnalysisCER <- function(
    nArms = 3,
    nEps = 2,
    nSampleSize = 500,
    lEpTypes = list( EP1 = "Continuous", EP2 = "Continuous" ),
    lSigma = list( EP1 = c( 1, 1.1, 1.2 ), EP2 = c( 1, 1.1, 1.2 ) ),
    bCommonStdDev = FALSE,
    lCtrlProps = list( EP1 = NA, EP2 = NA ),
    vAllocRatios = rep( 1, nArms ),
    vWeights = rep( 1 / ( nEps * ( nArms - 1 ) ), nEps * ( nArms - 1 ) ),
    mGMatrix = matrix( 0, nrow = nEps * ( nArms - 1 ), ncol = nEps * ( nArms - 1 ) ),
    strTestType = "Partly-Parametric",
    dAlpha = 0.025,
    vInfoFracts = c( 0.5, 1 ),
    strDesignType = "asOF",
    dDeltaWT = 0,
    dDeltaPT1 = 0,
    dGammaA = 2,
    vUserAlphaSpending = NULL,
    bPlotGraphs = FALSE,
    vFullPopulationSampleSizes = NULL,
    vSubpopulationSampleSizes = NULL )
    bPlotGraphs = FALSE,
    vFullPopulationSampleSizes = NULL,
    vSubpopulationSampleSizes = NULL )
{
  bIsPE <- !is.null( vFullPopulationSampleSizes ) ||
    !is.null( vSubpopulationSampleSizes )
  bDefaultPEWeights <- bIsPE && missing( vWeights )
  bDefaultPEGraph <- bIsPE && missing( mGMatrix )
  bIsPE <- !is.null( vFullPopulationSampleSizes ) ||
    !is.null( vSubpopulationSampleSizes )
  bDefaultPEWeights <- bIsPE && missing( vWeights )
  bDefaultPEGraph <- bIsPE && missing( mGMatrix )
  .cer_validate_design_inputs(
    nArms = nArms, nEps = nEps,
    SampleSize = if( bIsPE ) NULL else nSampleSize,
    nArms = nArms, nEps = nEps,
    SampleSize = if( bIsPE ) NULL else nSampleSize,
    EpType = lEpTypes, sigma = lSigma, CommonStdDev = bCommonStdDev,
    prop.ctr = lCtrlProps,
    allocRatio = if( bIsPE ) NULL else vAllocRatios,
    WI = if( bDefaultPEWeights ) NULL else vWeights,
    G = if( bDefaultPEGraph ) NULL else mGMatrix, test.type = strTestType,
    allocRatio = if( bIsPE ) NULL else vAllocRatios,
    WI = if( bDefaultPEWeights ) NULL else vWeights,
    G = if( bDefaultPEGraph ) NULL else mGMatrix, test.type = strTestType,
    alpha = dAlpha, info_frac = vInfoFracts, typeOfDesign = strDesignType,
    deltaWT = dDeltaWT, deltaPT1 = dDeltaPT1, gammaA = dGammaA,
    userAlphaSpending = vUserAlphaSpending, bIsPE = bIsPE,
    vFullPopulationSampleSizes = vFullPopulationSampleSizes,
    vSubpopulationSampleSizes = vSubpopulationSampleSizes,
    bDefaultPEWeights = bDefaultPEWeights, bDefaultPEGraph = bDefaultPEGraph
  )
  if( bDefaultPEWeights || bDefaultPEGraph )
  {
    nHypothesis <- 2L * nEps * ( nArms - 1L )
    if( bDefaultPEWeights )
    {
      vWeights <- rep( 1 / nHypothesis, nHypothesis )
    }
    if( bDefaultPEGraph )
    {
      mGMatrix <- matrix( 0, nrow = nHypothesis, ncol = nHypothesis )
    }
  }
    userAlphaSpending = vUserAlphaSpending, bIsPE = bIsPE,
    vFullPopulationSampleSizes = vFullPopulationSampleSizes,
    vSubpopulationSampleSizes = vSubpopulationSampleSizes,
    bDefaultPEWeights = bDefaultPEWeights, bDefaultPEGraph = bDefaultPEGraph
  )
  if( bDefaultPEWeights || bDefaultPEGraph )
  {
    nHypothesis <- 2L * nEps * ( nArms - 1L )
    if( bDefaultPEWeights )
    {
      vWeights <- rep( 1 / nHypothesis, nHypothesis )
    }
    if( bDefaultPEGraph )
    {
      mGMatrix <- matrix( 0, nrow = nHypothesis, ncol = nHypothesis )
    }
  }

  nLooks <- length( vInfoFracts )
  if( nLooks == 1L )
  {
    vIgnored <- character( 0 )
    if( strDesignType != "asOF" )
    {
      vIgnored <- c( vIgnored, "strDesignType" )
    }
    if( dDeltaWT != 0 )
    {
      vIgnored <- c( vIgnored, "dDeltaWT" )
    }
    if( dDeltaPT1 != 0 )
    {
      vIgnored <- c( vIgnored, "dDeltaPT1" )
    }
    if( dGammaA != 2 )
    {
      vIgnored <- c( vIgnored, "dGammaA" )
    }
    if( !is.null( vUserAlphaSpending ) )
    {
      vIgnored <- c( vIgnored, "vUserAlphaSpending" )
    }
    if( length( vIgnored ) > 0L )
    {
      warning(
        "Single-look CER uses the full alpha; sequential-design parameters ",
        "are ignored: ", paste( vIgnored, collapse = ", " ), ".",
        call. = FALSE
      )
    }
  }

  # Normalize names and derive the hypothesis map before calling the shared
  # planning routines.
  nArms <- as.integer( nArms )
  nEps <- as.integer( nEps )
  if( bIsPE )
  {
    lSigma <- NULL
  } else if( !any( unlist( lEpTypes ) == "Continuous" ) )
  {
    lSigma <- rep( list( NA_real_ ), nEps )
  }
  if( !any( unlist( lEpTypes ) == "Binary" ) )
  {
    lCtrlProps <- rep( list( NA_real_ ), nEps )
  }
  nHypothesis <- nEps * ( nArms - 1L ) * if( bIsPE ) 2L else 1L
  vHypotheses <- paste0( "H", seq_len( nHypothesis ) )
  names( lEpTypes ) <- if( is.null( names( lEpTypes ) ) ) paste0( "EP", seq_len( nEps ) ) else names( lEpTypes )
  if( !is.null( lSigma ) )
  {
    names( lSigma ) <- names( lEpTypes )
  }
  names( lCtrlProps ) <- names( lEpTypes )
  vArmNames <- c( "Control", paste0( "Treatment", seq_len( nArms - 1L ) ) )
  if( !bIsPE )
  {
    names( vAllocRatios ) <- vArmNames
  }
  for( iEndpoint in seq_along( lSigma ) )
  {
    names( lSigma[[ iEndpoint ]] ) <- vArmNames[ seq_along( lSigma[[ iEndpoint ]] ) ]
  }
  mHypoMap <- if( bIsPE ) GetPECERHypoMap( nArms, nEps, lEpTypes ) else
    getHypoMap2( "MAMSMEP", nHypothesis, nEps, nArms, lEpTypes )
  mHypoMap <- if( bIsPE ) GetPECERHypoMap( nArms, nEps, lEpTypes ) else
    getHypoMap2( "MAMSMEP", nHypothesis, nEps, nArms, lEpTypes )
  lGraphs <- genWeights(
    w = vWeights, g = mGMatrix, HypothesisName = vHypotheses,
    bPreserveDimensions = nLooks == 1L
  )
  nMvtDimension <- nHypothesis
  mvtnorm_algo <- chooseMVTAlgo( nMvtDimension )
  lPlanned <- if( bIsPE ) ComputePECERPlannedDesign(
    vFullPopulationSampleSizes = vFullPopulationSampleSizes,
    vSubpopulationSampleSizes = vSubpopulationSampleSizes,
    info_frac = vInfoFracts, nEps = nEps, nHypothesis = nHypothesis,
    alpha = dAlpha, typeOfDesign = strDesignType, deltaWT = dDeltaWT,
    deltaPT1 = dDeltaPT1, gammaA = dGammaA,
    userAlphaSpending = vUserAlphaSpending, test.type = strTestType,
    HypoMap = mHypoMap, WH = lGraphs$IntersectionWeights,
    mvtnorm_algo = mvtnorm_algo, bFixedSampleAnalysis = nLooks == 1L
  ) else ComputeCERPlannedDesign(
    nEps = nEps, nLooks = nLooks, nHypothesis = nHypothesis,
    EpType = lEpTypes, sigma = lSigma, prop.ctr = lCtrlProps,
    allocRatio = vAllocRatios, SampleSize = nSampleSize, alpha = dAlpha,
    info_frac = vInfoFracts, typeOfDesign = strDesignType, deltaWT = dDeltaWT,
    deltaPT1 = dDeltaPT1, gammaA = dGammaA,
    userAlphaSpending = vUserAlphaSpending, test.type = strTestType,
    HypoMap = mHypoMap, CommonStdDev = bCommonStdDev,
    WH = lGraphs$IntersectionWeights, mvtnorm_algo = mvtnorm_algo,
    bFixedSampleAnalysis = nLooks == 1L
  )
  if( is.null( lPlanned ) )
  {
    lAllocation <- NULL
    dSigma <- NULL
    lPlanBoundary <- NULL
  } else
  {
    lAllocation <- lPlanned$allocation
    dSigma <- lPlanned$Sigma
    lPlanBoundary <- lPlanned$plan_boundary
  }
  lIncrementalAllocation <- if( is.null( lAllocation ) ) NULL else
    lAllocation$IncrementalSamples
  if( is.null( lPlanned ) )
  {
    lAllocation <- NULL
    dSigma <- NULL
    lPlanBoundary <- NULL
  } else
  {
    lAllocation <- lPlanned$allocation
    dSigma <- lPlanned$Sigma
    lPlanBoundary <- lPlanned$plan_boundary
  }
  lIncrementalAllocation <- if( is.null( lAllocation ) ) NULL else
    lAllocation$IncrementalSamples

  # Store normalized inputs and derived planning objects in the evolving
  # analysis state so every subsequent operation uses this single object.
  design <- list(
    bIsPE = bIsPE,
    bIsPE = bIsPE,
    nArms = nArms,
    nEps = nEps,
    nLooks = nLooks,
    SampleSize = if( bIsPE ) NULL else nSampleSize,
    SampleSize = if( bIsPE ) NULL else nSampleSize,
    EpType = lEpTypes,
    sigma = lSigma,
    CommonStdDev = isTRUE( bCommonStdDev ),
    prop.ctr = lCtrlProps,
    allocRatio = if( bIsPE ) NULL else vAllocRatios,
    vFullPopulationSampleSizes = if( bIsPE ) vFullPopulationSampleSizes else NULL,
    vSubpopulationSampleSizes = if( bIsPE ) vSubpopulationSampleSizes else NULL,
    allocRatio = if( bIsPE ) NULL else vAllocRatios,
    vFullPopulationSampleSizes = if( bIsPE ) vFullPopulationSampleSizes else NULL,
    vSubpopulationSampleSizes = if( bIsPE ) vSubpopulationSampleSizes else NULL,
    WI = vWeights,
    G = mGMatrix,
    test.type = strTestType,
    alpha = dAlpha,
    info_frac = vInfoFracts,
    typeOfDesign = strDesignType,
    deltaWT = dDeltaWT,
    deltaPT1 = dDeltaPT1,
    gammaA = dGammaA,
    userAlphaSpending = vUserAlphaSpending,
    hypothesis_names = vHypotheses,
    hypothesis_map = mHypoMap,
    planned_graphs = lGraphs,
    planned_intersection_weights = lGraphs$IntersectionWeights,
    HypoMap = mHypoMap,
    allocation = if( is.null( lAllocation ) ) NULL else list(
    allocation = if( is.null( lAllocation ) ) NULL else list(
      cumulative = lAllocation$CumulativeSamples,
      incremental = lAllocation$IncrementalSamples
    ),
    planned_incremental_sample_allocation = lIncrementalAllocation,
    planned_incremental_sample_allocation = lIncrementalAllocation,
    Sigma = dSigma,
    planned_covariance = dSigma,
    plan_boundary = lPlanBoundary,
    planned_boundary = lPlanBoundary,
    lPlanned = lPlanned,
    mvtnorm_algo = mvtnorm_algo,
    plot_text = getPlotText( mHypoMap )
  )
  cState <- .cer_initial_state( design )

  if( bIsPE )
  {
    warning(
      "PE CER planning is complete, but analysis is not yet available.",
      call. = FALSE
    )
  }
  if( isTRUE( bPlotGraphs ) )
  {
    PlotGraphCER( cState )
  }
  return( cState )
}

#' Analyze one formal look of a planned CER design
#'
#' Pass the initial state from `SetupAnalysisCER()` for look 1 and the returned
#' state from look 1 for look 2. Stage-2 `vRawPVals` values are incremental
#' p-values. Selection, sample size, and strategy changes are applied in that
#' order before CER boundary recalibration. A one-look design completes after
#' look 1 and does not calculate CER/PCER. Look-2 adaptation arguments
#' supplied at look 1 are ignored with warnings. No console input or output
#' is used.
#' Population-enrichment setup states cannot yet be analyzed.
#' Population-enrichment setup states cannot yet be analyzed.
#'
#' @param cState A `CERAnalysisState` returned by `SetupAnalysisCER()` or a
#'   preceding `AnalyzeLookCER()` call.
#' @param vRawPVals Named raw p-values for the active hypotheses.
#' @param nLook Optional look number, which must match the next look.
#' @param vSelectHypo Hypotheses retained for look 2.
#' @param vNewSampleSizes Cumulative stage-2 sample sizes in control followed
#'   by unique continuing-treatment arm order. Names are ignored. The vector
#'   must contain exactly one value for the control and each unique treatment
#'   arm represented by the continuing hypotheses.
#' @param vWeights New weights for the continuing hypotheses.
#' @param mGMatrix New transition matrix for the continuing hypotheses.
#' @param bPlotGraphs If `TRUE`, plot the graph after analysis.
#' @return A `CERAnalysisState` object.
#' @export
AnalyzeLookCER <- function(
    cState, vRawPVals, nLook = NULL, vSelectHypo = NULL,
    vNewSampleSizes = NULL, vWeights = NULL, mGMatrix = NULL,
    bPlotGraphs = FALSE )
{
  if( !inherits( cState, "CERAnalysisState" ) )
  {
    stop( "state must be a CERAnalysisState object." )
  }
  if( isTRUE( cState$bIsPE ) )
  {
    stop( "PE CER analysis is not yet available.", call. = FALSE )
  }
  if( cState$completed_looks == 0L )
  {
    # Look 1 analysis ##################################################################
    # Look 1 computes the planned stage-1 test and advances the initial state.
    if( !is.null( nLook ) && ( length( nLook ) != 1L || nLook != 1L ) )
    {
      stop( "look must be 1 for the initial CER analysis state." )
    }

    # Look-2 adaptations are not used in look 1.
    # Give warnings if these parameters are provided, as they will be ignored in look 1.
    if( !is.null( vSelectHypo ) )
    {
      warning( "Parameter 'vSelectHypo' is ignored in look 1." )
    }
    if( !is.null( vNewSampleSizes ) )
    {
      warning( "Parameter 'vNewSampleSizes' is ignored in look 1." )
    }
    if( !is.null( vWeights ) )
    {
      warning( "Parameter 'vWeights' is ignored in look 1." )
    }
    if( !is.null( mGMatrix ) )
    {
      warning( "Parameter 'mGMatrix' is ignored in look 1." )
    }

    mcpObj <- .cer_plan_mcp( cState )
    p_stage1 <- validate_p_raw( vRawPVals, cState$hypothesis_names )
    mcpObj$CurrentLook <- 1L
    mcpObj$p_raw <- addNAPvalue( p_stage1, cState$hypothesis_names )
    mcpObj$p_raw_stage1 <- mcpObj$p_raw
    lStage1 <- PerformStage1Test(
      nArms = cState$nArms, nEps = cState$nEps, EpType = cState$EpType,
      nLooks = length( cState$info_frac ), nHypothesis = length( cState$hypothesis_names ),
      sigma = cState$sigma, prop.ctr = cState$prop.ctr,
      allocRatio = cState$allocRatio, SampleSize = cState$SampleSize,
      alpha = cState$alpha, info_frac = cState$info_frac,
      typeOfDesign = cState$typeOfDesign, deltaWT = cState$deltaWT,
      deltaPT1 = cState$deltaPT1, gammaA = cState$gammaA,
      des.type = "MAMSMEP", test.type = cState$test.type,
      Stage1Pvalues = mcpObj$p_raw, HypoMap = cState$hypothesis_map,
      CommonStdDev = cState$CommonStdDev,
      WH = cState$planned_intersection_weights,
      mvtnorm_algo = cState$mvtnorm_algo,
      userAlphaSpending = cState$userAlphaSpending,
      lPlannedDesign = cState$lPlanned,
      bFixedSampleAnalysis = length( cState$info_frac ) == 1L
    )
    mcpObj$Stage1Obj <- lStage1$Stage1Obj
    mcpObj$AllocSampleSize <- lStage1$Stage1Obj$AllocSampleSize
    mcpObj$Stage2AllocSampleSize <- lStage1$Stage1Obj$AllocSampleSize
    vRejected <- as.logical( unlist( lStage1$Stage1Obj$Stage1Analysis$PrimaryHypoTest[ 1L, ] ) )
    names( vRejected ) <- cState$hypothesis_names
    if( any( vRejected ) )
    {
      # Remove intersections that depend only on hypotheses already rejected
      # before calculating the structured CER summary.
      mcpObj$WH <- mcpObj$WH[
        rowSums( mcpObj$WH[ names( vRejected )[ vRejected ] ], na.rm = TRUE ) == 0,
        , drop = FALSE
      ]
      row.names( mcpObj$WH ) <- NULL
    }
    lCer <- if( length( cState$info_frac ) == 1L ) NULL else
      .cer_structured_cer(
        design = cState, wh = mcpObj$WH, p_stage1 = mcpObj$p_raw
      )
    cState <- .cer_new_state( cState, mcpObj, lStage1, lCer )
    if( isTRUE( bPlotGraphs ) )
    {
      PlotGraphCER( cState )
    }
    return( cState )
  }

  # Look 2 analysis ##################################################################
  # Look 2 resumes the saved state and applies optional adaptations in order.
  if( cState$completed_looks != 1L )
  {
    stop( "CER analysis requires a Look 1 state before Look 2." )
  }
  if( isTRUE( cState$trial_completed ) )
  {
    stop( "Trial already concluded - stopping criteria met." )
  }
  .cer_validate_state_compatibility( cState )
  if( !is.null( nLook ) && ( length( nLook ) != 1L || nLook != 2L ) )
  {
    stop( "look must be 2 for the second CER look." )
  }

  mcpObj <- .cer_state_mcp( cState )
  mcpObj$CurrentLook <- 2L
  bHasSelection <- !is.null( vSelectHypo )
  if( bHasSelection )
  {
    if( !is.character( vSelectHypo ) )
    {
      stop( "vSelectHypo must be a character vector." )
    }
    if( length( vSelectHypo ) == 0L )
    {
      cState$trial_completed <- TRUE
      cState$completion_reason <- "all_hypotheses_dropped"
      cState$selected_hypotheses <- character( 0 )
      cState$active_hypotheses <- character( 0 )
      cState$look_history[[ 2L ]] <- list(
        look = 2L, inputs = list( selection = vSelectHypo ),
        decisions = list( active_hypotheses = character( 0 ) ),
        results = NULL
      )
      return( cState )
    }

    # Selection changes the active hypothesis set before sample-size or graph
    # adaptation is evaluated.
    mcpObj <- applySelection( mcpObj, selected_hyps = vSelectHypo, look = 2L )
  }

  bHasSampleAdaptation <- !is.null( vNewSampleSizes )
  mStage2Allocation <- cState$allocation$cumulative
  vRequiredArms <- c(
    "Control",
    paste0(
      "Treatment",
      sort( unique(
        cState$hypothesis_map$Treatment[
          cState$hypothesis_map$Hypothesis %in% mcpObj$IndexSet
        ] - 1L
      ) )
    )
  )
  if( bHasSampleAdaptation )
  {
    if( !is.numeric( vNewSampleSizes ) || anyNA( vNewSampleSizes ) ||
        any( !is.finite( vNewSampleSizes ) ) || any( vNewSampleSizes <= 0 ) )
    {
      stop( "vNewSampleSizes must be a finite positive numeric vector." )
    }

    # Derive incremental stage-2 allocation ratios from cumulative sample sizes;
    # the CER adaptation routines require positive ratios for every continuing arm.
    vArmNames <- colnames( mStage2Allocation )
    if( length( vNewSampleSizes ) != length( vRequiredArms ) )
    {
      stop(
        "vNewSampleSizes must specify exactly one sample size for the control ",
        "and each unique treatment arm corresponding to the continuing hypotheses."
      )
    }
    vRequiredIndices <- match( vRequiredArms, vArmNames )
    mStage2Allocation[ 2L, vRequiredIndices ] <- as.numeric( vNewSampleSizes )
    if( any(
      as.numeric( unlist( mStage2Allocation[ 2L, vRequiredIndices ] ) ) <=
        as.numeric( unlist( mStage2Allocation[ 1L, vRequiredIndices ] ) )
    ) )
    {
      stop( "Stage-2 cumulative sample sizes must exceed Look 1 accrual for continuing arms." )
    }
  }
  if( length( mcpObj$IndexSet ) == 0L )
  {
    cState$trial_completed <- TRUE
    cState$completion_reason <- "all_hypotheses_dropped"
    return( cState )
  }
  if( bHasSelection || bHasSampleAdaptation )
  {
    mStage2Allocation[ 2L, setdiff( colnames( mStage2Allocation ), vRequiredArms ) ] <- NA_real_
  }
  mcpObj$Stage2AllocSampleSize <- mStage2Allocation
  mStage2Increment <- mStage2Allocation
  mStage2Increment[ 2L, ] <- mStage2Increment[ 2L, ] -
    mStage2Increment[ 1L, ]
  mcpObj$Stage2allocRatio <- as.numeric( mStage2Increment[ 2L, ] /
    mStage2Increment[ 2L, 1L ] )
  names( mcpObj$Stage2allocRatio ) <- names( cState$allocRatio )
  vRequiredRatio <- match( vRequiredArms, names( mcpObj$Stage2allocRatio ) )
  if( any( !is.finite( mcpObj$Stage2allocRatio[ vRequiredRatio ] ) |
           mcpObj$Stage2allocRatio[ vRequiredRatio ] <= 0 ) )
  {
    stop( "Stage-2 sample sizes must produce positive allocation ratios." )
  }

  bHasStrategyAdaptation <- !is.null( vWeights ) || !is.null( mGMatrix )
  if( bHasStrategyAdaptation )
  {
    mcpObj <- applyStrategyUpdate( mcpObj, new_weights = vWeights, new_G = mGMatrix )
  }

  p_stage2 <- .cer_validate_stage2_pvalues(
    p_raw = vRawPVals,
    active_hypotheses = mcpObj$IndexSet,
    initial_hypotheses = cState$hypothesis_names
  )
  mcpObj$p_raw <- cState$p_stage1
  bAdapted <- bHasSelection || bHasSampleAdaptation || bHasStrategyAdaptation
  if( bAdapted )
  {
    # Recalibrate boundaries and covariance only when a look-2 adaptation
    # changes the originally planned information structure.
    mcpObj$AdaptObj <- adaptBdryCER(
      mcpObj = mcpObj, mvtnorm_algo = cState$mvtnorm_algo
    )
    mStage2Boundary <- mcpObj$AdaptObj$Stage2AdjBdry
    dAdaptedCovariance <- mcpObj$AdaptObj$Stage2Sigma
  } else
  {
    mStage2Boundary <- .cer_map_boundary_rows(
      wh = mcpObj$WH, planned_wh = cState$planned_intersection_weights,
      boundary = cState$plan_boundary$Stage2Bdry
    )
    dAdaptedCovariance <- NULL
  }
  mcpObj$p_raw <- addNAPvalue( p_stage2, cState$hypothesis_names )
  mIncrement <- mcpObj$Stage2AllocSampleSize
  mIncrement[ 2L, ] <- mIncrement[ 2L, ] - mIncrement[ 1L, ]
  dInfo <- rep( NA_real_, length( cState$hypothesis_names ) )
  names( dInfo ) <- cState$hypothesis_names
  dCumulative <- rep( NA_real_, length( cState$hypothesis_names ) )
  names( dCumulative ) <- cState$hypothesis_names
  for( strHypothesis in mcpObj$IndexSet )
  {
    iHypothesis <- match( strHypothesis, cState$hypothesis_names )
    iRow <- which( cState$hypothesis_map$Hypothesis == strHypothesis )
    iTreatment <- cState$hypothesis_map$Treatment[ iRow ]
    iArm <- c( 1L, iTreatment )
    dStage1Info <- ( 1 / mIncrement[ 1L, iArm[ 1L ] ] +
      1 / mIncrement[ 1L, iArm[ 2L ] ] )^(-1)
    dStage2Info <- ( 1 / mIncrement[ 2L, iArm[ 1L ] ] +
      1 / mIncrement[ 2L, iArm[ 2L ] ] )^(-1)
    dInfo[ iHypothesis ] <- dStage1Info / ( dStage1Info + dStage2Info )
    # Combine independent stage-wise z statistics into a cumulative p-value
    # using the information fraction implied by the two-stage allocation.
    dCumulative[ iHypothesis ] <- 1 - pnorm(
      sqrt( dInfo[ iHypothesis ] ) * qnorm( 1 - cState$p_stage1[ iHypothesis ] ) +
        sqrt( 1 - dInfo[ iHypothesis ] ) * qnorm(
          1 - mcpObj$p_raw[ iHypothesis ]
        )
    )
  }
  lStage2 <- closedTest(
    WH = mcpObj$WH, boundary = mStage2Boundary,
    pValues = dCumulative,
    Stage1RejStatus = cState$current_rejection
  )
  vRejected <- as.logical( unlist( lStage2$PrimaryHypoTest[ 1L, ] ) )
  names( vRejected ) <- cState$hypothesis_names
  vDropped <- mcpObj$DroppedFlag
  vActive <- cState$hypothesis_names[ !vRejected & !vDropped ]
  # Persist decisions, adaptations, and derived results so the returned state
  # remains inspectable even though look 2 is the final formal look.
  cState$completed_looks <- 2L
  cState$active_hypotheses <- vActive
  cState$continuing_arms <- sort( unique( c(
    1L, cState$hypothesis_map$Treatment[
      cState$hypothesis_map$Hypothesis %in% vActive
    ]
  ) ) )
  cState$previous_rejection <- cState$current_rejection
  cState$current_rejection <- vRejected
  cState$dropped_hypotheses <- vDropped
  cState$selected_hypotheses <- if( bHasSelection ) vSelectHypo else cState$selected_hypotheses
  cState$selection_looks <- if( bHasSelection ) c( cState$selection_looks, 2L ) else cState$selection_looks
  cState$intersection_weights <- mcpObj$WH
  cState$WH <- mcpObj$WH
  cState$all_graphs_previous <- mcpObj$allGraphsPrev
  cState$all_graphs <- mcpObj$allGraphs
  cState$allGraphs <- mcpObj$allGraphs
  if( bHasStrategyAdaptation )
  {
    vFullWeights <- rep( 0, length( cState$hypothesis_names ) )
    vFullWeights[ get_numeric_part( names( mcpObj$newWeights ) ) ] <-
      as.numeric( mcpObj$newWeights )
    cState$current_weights <- vFullWeights
    names( cState$current_weights ) <- cState$hypothesis_names
    mFullGraph <- matrix(
      0, nrow = length( cState$hypothesis_names ),
      ncol = length( cState$hypothesis_names )
    )
    vActiveIndex <- match( mcpObj$IndexSet, cState$hypothesis_names )
    mFullGraph[ vActiveIndex, vActiveIndex ] <- mcpObj$newG
    cState$current_G <- mFullGraph
  }
  cState$adapted_sample_allocation <- mcpObj$Stage2AllocSampleSize
  cState$adapted_alloc_ratio <- mcpObj$Stage2allocRatio
  cState$adapted_covariance <- dAdaptedCovariance
  cState$stage2_boundary <- mStage2Boundary
  cState$adaptation <- mcpObj$AdaptObj
  cState$incremental_stage2_pvalues <- mcpObj$p_raw
  cState$cumulative_stage2_pvalues <- dCumulative

  ######################################
  # Constructing the required output tables
  intHypTab <- lStage2$IntersectHypoTest
  HypoTab <- intHypTab[ , grep( "H", names( intHypTab ) ), drop = FALSE ]
  InterHyp <- apply(HypoTab, 1, function(h) {
    paste(names(HypoTab)[which(h == 1)], collapse = ",")
  })

  intRejStat <- sapply(intHypTab$Rejected, function(x) {
    ifelse(x, "Rejected", "Not_Rejected")
  })
  IntersectHypoTest <- knitr::kable(data.frame(
    "Hypotheses" = InterHyp,
    "Status" = intRejStat,
    row.names = NULL
  ), align = "c")

  rejTab <- lStage2$PrimaryHypoTest
  FinRejStat <- sapply(rejTab, function(x) {
    ifelse(x, "Rejected", "Not_Rejected")
  })
  FinalRejTab <- knitr::kable(data.frame(
    "Hypotheses" = names(rejTab),
    "Status" = FinRejStat, row.names = NULL
  ), align = "c")
  ######################################

  cState$results$stage2 <- list(
    primary_rejection = lStage2$PrimaryHypoTest,
    intersection_rejection = lStage2$IntersectHypoTest,
    incremental_pvalues = mcpObj$p_raw,
    cumulative_pvalues = dCumulative,
    boundary = mStage2Boundary,
    adapted_sample_allocation = mcpObj$Stage2AllocSampleSize,
    adapted_covariance = dAdaptedCovariance,
    adapt_test_tables = if (bAdapted) mcpObj$AdaptObj$Stage2Tables else NULL,
    test_intersection_hypothesis = IntersectHypoTest,
    final_rejection_status = FinalRejTab
  )
  cState$trial_completed <- TRUE
  cState$completion_reason <- if( length( vActive ) == 0L )
    "all_hypotheses_dropped" else "final_look"
  cState$look_history[[ 2L ]] <- list(
    look = 2L,
    inputs = list(
      p_raw = mcpObj$p_raw,
      selection = vSelectHypo,
      new_sample_size = vNewSampleSizes,
      new_weights = vWeights,
      new_G = mGMatrix
    ),
    decisions = list(
      rejected = vRejected,
      active_hypotheses = vActive
    ),
    results = cState$results$stage2
  )
  if( isTRUE( bPlotGraphs ) )
  {
    PlotGraphCER( cState )
  }
  return( cState )
}

#' Plot a planned or analyzed CER graph
#'
#' @param cState A `CERAnalysisState` returned by `SetupAnalysisCER()` or
#'   `AnalyzeLookCER()`.
#' @param strTitle Optional graph title.
#' @return A visNetwork widget.
#' @export
PlotGraphCER <- function( cState, strTitle = NULL )
{
  if( !inherits( cState, "CERAnalysisState" ) )
  {
    stop( "state must be a CERAnalysisState object." )
  }
  if( cState$completed_looks == 0L )
  {
    vActive <- rep( TRUE, length( cState$hypothesis_names ) )
    vWeights <- cState$WI
    mGraph <- cState$G
    strTitle <- if( is.null( strTitle ) ) "Initial Graph" else strTitle
  } else
  {
    vActive <- !cState$current_rejection & !cState$dropped_hypotheses
    vWeights <- cState$current_weights
    mGraph <- cState$current_G
    strTitle <- if( is.null( strTitle ) ) paste(
      "Graph After Stage", cState$completed_looks, "analysis"
    ) else strTitle
  }
  return( plotGraph(
    HypothesisName = cState$hypothesis_names, w = vWeights, G = mGraph,
    activeStatus = vActive, Title = strTitle, Text = cState$plot_text
  ) )
}
