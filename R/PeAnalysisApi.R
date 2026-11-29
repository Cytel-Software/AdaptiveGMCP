# --------------------------------------------------------------------------------------------------
#
# Stateless analysis interface (population enrichment, p-value combination method)
#
# --------------------------------------------------------------------------------------------------

#' Setup analysis object for population enrichment (P-value combination method)
#'
#' Creates a non-interactive population-enrichment analysis state object.
#' The look-specific correlation matrix is computed in [AnalyzeLookPEPC()] so
#' setup remains design-only.
#'
#' PE wrapper contract:
#' - [SetupAnalysisPEPC()] does not compute or store a correlation matrix.
#' - [AnalyzeLookPEPC()] requires look-specific population sample sizes and
#'   computes the correlation matrix for that look using
#'   \code{\link{CalculatePECorrelationMatrix}()}.
#' - \code{vInfoFracts} defines the planned analysis schedule and
#'   boundaries; it is distinct from the cumulative sample sizes supplied to
#'   [AnalyzeLookPEPC()] at each formal look.
#' - Sample-size vectors follow order \code{(n0, n1, n2, ...)} where \code{n0}
#'   is the control arm.
#' - Hypothesis ordering is endpoint-major, treatment-minor, with a full-
#'   population block followed by a subgroup block.
#'
#' Common input requirements are that subgroup sample sizes do not exceed
#' full-population sample sizes, cumulative sample sizes do not decrease
#' between looks, and the same arm order is used for the graph, p-values, and
#' both sample-size vectors.
#'
#' @param vWeights Vector of node weights for the initial graph.
#' @param mGMatrix Transition matrix for the graph.
#' @param strTestType Character specifying test type.
#' Supported values: "Bonf", "Sidak", "Simes", "Dunnett", "Partly-Parametric".
#' @param dAlpha One-sided type-1 error.
#' @param vInfoFracts Vector of cumulative information fractions planned at design
#' time for the trial schedule across looks. PE analysis currently supports
#' one-look or two-look workflows only. Values determine the fixed PC
#' combination weights and stopping boundaries, and must be finite, strictly
#' increasing, and in (0, 1].
#' @param strDesignType Group sequential design type (rpact).
#' @param dDeltaWT Parameter for strDesignType = "WT".
#' @param dDeltaPT1 Parameter for strDesignType = "PT".
#' @param dGammaA Parameter for strDesignType = "asHSD" or "asKD".
#' @param vUserAlphaSpending Alpha spending values for strDesignType = "asUser".
#' @param bMultipleWinners Logical; TRUE means reject as many hypotheses as
#' possible, FALSE means reject at most one hypothesis.
#' @param bPlotGraphs Logical; if TRUE, plots the initial graph.
#'
#' @return An object of class "PCAnalysisState".
#' @export
SetupAnalysisPEPC <- function(
    vWeights,
    mGMatrix,
    strTestType = "Partly-Parametric",
    dAlpha = 0.025,
    vInfoFracts = c( 0.5, 1.0 ),
    strDesignType = "asOF",
    dDeltaWT = 0,
    dDeltaPT1 = 0,
    dGammaA = 2,
    vUserAlphaSpending = NULL,
    bMultipleWinners = TRUE,
    bPlotGraphs = TRUE )
{
  if( !is.numeric( vInfoFracts ) || length( vInfoFracts ) < 1L ||
      length( vInfoFracts ) > 2L )
  {
    stop(
      "PE analysis currently supports one-look or two-look workflows only. ",
      "vInfoFracts must be a numeric vector of length 1 or 2."
    )
  }

  if( anyNA( vInfoFracts ) || !all( is.finite( vInfoFracts ) ) )
  {
    stop( "vInfoFracts must contain finite, non-missing numeric values." )
  }

  if( any( vInfoFracts <= 0 ) || any( vInfoFracts > 1 ) )
  {
    stop( "vInfoFracts values must be in (0, 1]." )
  }

  if( length( vInfoFracts ) > 1L && any( diff( vInfoFracts ) <= 0 ) )
  {
    stop( "vInfoFracts must be strictly increasing." )
  }

  state <- SetupAnalysisPC(
    vWeights = vWeights,
    mGMatrix = mGMatrix,
    strTestType = strTestType,
    dAlpha = dAlpha,
    vInfoFracts = vInfoFracts,
    strDesignType = strDesignType,
    dDeltaWT = dDeltaWT,
    dDeltaPT1 = dDeltaPT1,
    dGammaA = dGammaA,
    vUserAlphaSpending = vUserAlphaSpending,
    bMultipleWinners = bMultipleWinners,
    bPlotGraphs = bPlotGraphs
  )

  state$pe_sample_history <- vector( "list", 0 )

  return( state )
}

#' Analyze one look for population enrichment (P-value combination method)
#'
#' Advances an existing state from [SetupAnalysisPEPC()] by exactly one look.
#' The current-look population correlation matrix is derived from the
#' supplied full- and sub-population sample sizes by
#' \code{\link{CalculatePECorrelationMatrix}()} and then passed to
#' \code{\link{AnalyzeLookPC}()}.
#' Its count-based, common-variance assumptions and hypothesis ordering apply
#' here as well; cross-endpoint correlations are treated as unknown.
#' PE analysis currently supports a maximum of two analyzed looks per design state.
#' The caller is responsible for performing each formal analysis at its
#' scheduled information fraction.
#'
#' The two sample-size vectors must follow \code{(n0, n1, n2, ...)} where
#' \code{n0} is the control arm and subsequent entries correspond to treatment
#' arms in the same order used to define hypotheses.
#' Sample sizes are cumulative counts observed at the formal look, not
#' increment-only counts. They may differ from the planned information
#' fractions, but must have the same length at every look, remain
#' non-decreasing, and satisfy subgroup \code{<=} full-population counts.
#'
#' @param cState A "PCAnalysisState" object created by [SetupAnalysisPEPC()].
#' @param vRawPVals Named numeric vector of raw p-values for active hypotheses.
#' @param vFullPopulationSampleSizes Numeric vector of cumulative full-population sample
#' sizes ordered as control first, then treatment arms. Must be non-decreasing
#' across looks and the same length at every look.
#' @param vSubpopulationSampleSizes Numeric vector of cumulative subgroup sample sizes
#' ordered as control first, then treatment arms. Must be non-decreasing across
#' looks and the same length at every look.
#' @param nLook Optional positive integer naming the current look number.
#' @param vSelectHypo Optional character vector of hypotheses to retain for this
#' look (only meaningful when look > 1).
#' @param vWeights Optional numeric vector of new weights for continuing
#' hypotheses. Supply this together with \code{mGMatrix} to update the graph.
#' @param mGMatrix Optional transition matrix for continuing hypotheses. Supply
#' this together with \code{vWeights} to update the graph.
#' @param bPlotGraphs Logical; if TRUE, plots graphs at key points.
#'
#' @return Updated "PCAnalysisState" object.
#' @export
AnalyzeLookPEPC <- function(
    cState,
    vRawPVals,
    vFullPopulationSampleSizes,
    vSubpopulationSampleSizes,
    nLook = NULL,
    vSelectHypo = NULL,
    vWeights = NULL,
    mGMatrix = NULL,
    bPlotGraphs = TRUE )
{
  if( !inherits( cState, "PCAnalysisState" ) )
  {
    stop( "state must be a PCAnalysisState object" )
  }

  if( isTRUE( cState$trial_completed ) )
  {
    stop( "Trial already concluded - stopping criteria met." )
  }

  if( cState$completed_looks >= 2L )
  {
    stop(
      "PE analysis currently supports a maximum of 2 analyzed looks per design."
    )
  }

  ValidatePESampleSizes(
    vFullPopulationSampleSizes = vFullPopulationSampleSizes,
    vSubpopulationSampleSizes = vSubpopulationSampleSizes
  )

  if( cState$completed_looks > 0L )
  {
    vPrevFull <- cState$pe_sample_history[[ cState$completed_looks ]]$fullpop
    vPrevSub <- cState$pe_sample_history[[ cState$completed_looks ]]$subpop

    if( length( vFullPopulationSampleSizes ) != length( vPrevFull ) ||
        length( vSubpopulationSampleSizes ) != length( vPrevSub ) )
    {
      stop(
        "Full- and sub-population sample-size vectors must match their lengths at look 1."
      )
    }

    if( any( vFullPopulationSampleSizes < vPrevFull ) || any( vSubpopulationSampleSizes < vPrevSub ) )
    {
      stop( "Cumulative sample sizes must be non-decreasing across looks." )
    }
  }

  nInitial <- length( cState$mcpObj$IntialHypothesis )
  nTreatments <- length( vFullPopulationSampleSizes ) - 1L
  if( nInitial %% 2L != 0L )
  {
    stop( "The number of hypotheses must be divisible by 2 populations." )
  }

  if( ( nInitial / 2L ) %% nTreatments != 0L )
  {
    stop(
      "The number of hypotheses divided by 2 must be an integer multiple of the number of treatment arms."
    )
  }

  dFullCorrelation <- CalculatePECorrelationMatrix(
    vFullPopulationSampleSizes = vFullPopulationSampleSizes,
    vSubpopulationSampleSizes = vSubpopulationSampleSizes,
    nEndpoints = nInitial / ( 2L * nTreatments )
  )

  # Use the post-selection active set when selection is specified at look > 1,
  # because AnalyzeLookPC applies selection before validating the correlation matrix.
  vActiveNames <- if( !is.null( vSelectHypo ) && cState$completed_looks > 0L )
  {
    if( !all( vSelectHypo %in% cState$mcpObj$IndexSet ) )
    {
      stop(
        "selection must be a subset of current IndexSet. Current IndexSet: ",
        toString( cState$mcpObj$IndexSet )
      )
    }

    intersect( cState$mcpObj$IndexSet, unique( vSelectHypo ) )
  } else
  {
    cState$mcpObj$IndexSet
  }

  dCorrelation <- dFullCorrelation[ vActiveNames, vActiveNames, drop = FALSE ]

  nPreviousLooks <- cState$completed_looks

  cState <- do.call(
    AnalyzeLookPC,
    list(
      cState = cState,
      vRawPVals = vRawPVals,
      mCorrelation = dCorrelation,
      nLook = nLook,
      vSelectHypo = vSelectHypo,
      vWeights = vWeights,
      mGMatrix = mGMatrix,
      bPlotGraphs = bPlotGraphs
    )
  )

  if( cState$completed_looks == nPreviousLooks + 1L )
  {
    # Update PE look history only after successful completion of this look.
    lPELookInfo <- list(
      fullpop = vFullPopulationSampleSizes,
      subpop = vSubpopulationSampleSizes
    )

    cState$pe_sample_history[[ cState$completed_looks ]] <- lPELookInfo
  }

  return( cState )
}