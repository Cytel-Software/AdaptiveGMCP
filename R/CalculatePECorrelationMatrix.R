#' Calculate a population-enrichment test-statistic correlation matrix
#'
#' Calculates correlations between treatment-versus-control statistics for a
#' full population and one nested subgroup, without requiring an analysis state.
#'
#' @param vFullPopulationSampleSizes Numeric vector of full-population sample
#' sizes, ordered as control followed by treatment arms.
#' @param vSubpopulationSampleSizes Numeric vector of subgroup sample sizes in
#' the same arm order. Both vectors must have the same length, contain a control
#' and at least one treatment, and contain finite, strictly positive values.
#' Subgroup counts must not exceed the corresponding full-population counts.
#' Positive non-integer values are allowed.
#' @param nEndpoints Positive integer number of endpoints. The same per-arm
#' sample sizes are used for every endpoint.
#'
#' @details
#' The calculation assumes independent arms, a subgroup nested within the full
#' population in every arm, and treatment-versus-control mean-difference
#' statistics with a common outcome variance across arms and populations within
#' each endpoint. It does not estimate correlations from observed outcomes or
#' handle arm-specific variances.
#'
#' For population \eqn{P}, let
#' \eqn{V_{Pi} = 1 / n_{P0} + 1 / n_{Pi}}, where arm 0 is the control.
#' For different treatments \eqn{i} and \eqn{j} on the same endpoint:
#' \itemize{
#'   \item Within population \eqn{P}, the correlation is
#'   \eqn{(1 / n_{P0}) / \sqrt{V_{Pi} V_{Pj}}}.
#'   \item Between full-population treatment \eqn{i} and subgroup treatment
#'   \eqn{j}, the correlation is
#'   \eqn{(1 / n_{F0}) / \sqrt{V_{Fi} V_{Sj}}}.
#' }
#' For the same treatment across populations, the correlation is
#' \eqn{\sqrt{V_{Fi} / V_{Si}}}. Each fully specified endpoint block is
#' positive semidefinite under these assumptions; identical populations can
#' produce singular blocks, which are permitted.
#'
#' The supplied counts describe the data underlying the statistics being
#' correlated. This function has no trial history and neither infers stage
#' increments nor validates monotonicity across looks. \code{\link{AnalyzeLookPEPC}()}
#' calls this calculator using its existing cumulative-count contract.
#'
#' @return A numeric matrix with \code{2 * nEndpoints * nTreatments} rows and
#' columns, where \code{nTreatments} is the sample-size vector length minus one.
#' Rows and columns are named \code{H1}, \code{H2}, and so on. All full-population
#' hypotheses precede all subgroup hypotheses; within each population, endpoints
#' are ordered first and treatments second. Diagonal entries are 1.
#' Cross-endpoint correlations are unknown and are returned as \code{NA}, not 0.
#'
#' @examples
#' CalculatePECorrelationMatrix(
#'   vFullPopulationSampleSizes = c( 100, 100, 100 ),
#'   vSubpopulationSampleSizes = c( 50, 50, 50 ),
#'   nEndpoints = 1
#' )
#'
#' CalculatePECorrelationMatrix(
#'   vFullPopulationSampleSizes = c( 120, 80, 70 ),
#'   vSubpopulationSampleSizes = c( 90, 55, 45 ),
#'   nEndpoints = 2
#' )
#'
#' @seealso \code{\link{AnalyzeLookPEPC}()}, \code{\link{AnalyzeLookPC}()}
#' @export
CalculatePECorrelationMatrix <- function(
    vFullPopulationSampleSizes,
    vSubpopulationSampleSizes,
    nEndpoints )
{
  ValidatePESampleSizes(
    vFullPopulationSampleSizes = vFullPopulationSampleSizes,
    vSubpopulationSampleSizes = vSubpopulationSampleSizes
  )

  if( !is.numeric( nEndpoints ) || length( nEndpoints ) != 1L ||
      !is.null( dim( nEndpoints ) ) || is.na( nEndpoints ) ||
      !is.finite( nEndpoints ) || nEndpoints <= 0 ||
      nEndpoints != floor( nEndpoints ) )
  {
    stop( "nEndpoints must be a single positive integer." )
  }

  vFullTreatmentSizes <- vFullPopulationSampleSizes[ -1 ]
  vSubTreatmentSizes <- vSubpopulationSampleSizes[ -1 ]
  dFullControlSize <- vFullPopulationSampleSizes[ 1 ]
  dSubControlSize <- vSubpopulationSampleSizes[ 1 ]

  # Scale control-treatment pairs to avoid overflow in reciprocal variance sums.
  vFullScale <- pmax( dFullControlSize, vFullTreatmentSizes )
  vScaledFullControl <- dFullControlSize / vFullScale
  vScaledFullTreatment <- vFullTreatmentSizes / vFullScale
  vFullControlWeights <- sqrt(
    vScaledFullTreatment / ( vScaledFullControl + vScaledFullTreatment )
  )

  vSubScale <- pmax( dSubControlSize, vSubTreatmentSizes )
  vScaledSubControl <- dSubControlSize / vSubScale
  vScaledSubTreatment <- vSubTreatmentSizes / vSubScale
  vSubControlWeights <- sqrt(
    vScaledSubTreatment / ( vScaledSubControl + vScaledSubTreatment )
  )

  mFullCorrelation <- tcrossprod( vFullControlWeights )
  mSubCorrelation <- tcrossprod( vSubControlWeights )
  diag( mFullCorrelation ) <- 1
  diag( mSubCorrelation ) <- 1

  # Different treatments share only the overlapping control observations.
  mCrossCorrelation <- outer( vFullControlWeights, vSubControlWeights ) *
    ( sqrt( dSubControlSize ) / sqrt( dFullControlSize ) )

  # Matching treatments also share the subgroup treatment observations.
  diag( mCrossCorrelation ) <- sqrt(
    ( ( dSubControlSize / dFullControlSize ) * vScaledSubTreatment +
        ( vSubTreatmentSizes / vFullTreatmentSizes ) * vScaledSubControl ) /
      ( vScaledSubControl + vScaledSubTreatment )
  )

  mEndpointCorrelation <- rbind(
    cbind( mFullCorrelation, mCrossCorrelation ),
    cbind( t( mCrossCorrelation ), mSubCorrelation )
  )

  nTreatments <- length( vFullTreatmentSizes )
  nPopulationHypotheses <- nEndpoints * nTreatments
  nHypotheses <- 2 * nPopulationHypotheses
  vHypothesisNames <- paste0( "H", seq_len( nHypotheses ) )
  mCorrelation <- matrix(
    NA_real_, nrow = nHypotheses, ncol = nHypotheses,
    dimnames = list( vHypothesisNames, vHypothesisNames )
  )

  for( iEndpoint in seq_len( nEndpoints ) )
  {
    vFullIndices <- ( iEndpoint - 1L ) * nTreatments + seq_len( nTreatments )
    vIndices <- c( vFullIndices, nPopulationHypotheses + vFullIndices )
    mCorrelation[ vIndices, vIndices ] <- mEndpointCorrelation
  }

  return( mCorrelation )
}

# ValidatePESampleSizes validates control-first full/subgroup count vectors.
# vFullPopulationSampleSizes and vSubpopulationSampleSizes are numeric vectors.
# Returns invisible TRUE or raises an error if the count requirements fail.
ValidatePESampleSizes <- function(
    vFullPopulationSampleSizes,
    vSubpopulationSampleSizes )
{
  if( !is.numeric( vFullPopulationSampleSizes ) ||
      !is.numeric( vSubpopulationSampleSizes ) ||
      !is.null( dim( vFullPopulationSampleSizes ) ) ||
      !is.null( dim( vSubpopulationSampleSizes ) ) )
  {
    stop( "Full-population and subgroup sample sizes must be numeric vectors." )
  }

  if( length( vFullPopulationSampleSizes ) != length( vSubpopulationSampleSizes ) )
  {
    stop( "Full-population and subgroup sample sizes must have the same length." )
  }

  if( length( vFullPopulationSampleSizes ) < 2L )
  {
    stop( "Sample size vectors must include a control arm and at least one treatment arm." )
  }

  vSampleSizes <- c( vFullPopulationSampleSizes, vSubpopulationSampleSizes )

  if( anyNA( vSampleSizes ) || !all( is.finite( vSampleSizes ) ) )
  {
    stop( "Sample sizes must be finite, non-missing numeric values." )
  }

  if( any( vSampleSizes <= 0 ) )
  {
    stop( "Sample sizes must be strictly positive." )
  }

  if( any( vSubpopulationSampleSizes > vFullPopulationSampleSizes ) )
  {
    stop( "Subgroup sample sizes must not exceed full-population sample sizes." )
  }

  return( invisible( TRUE ) )
}
