# --------------------------------------------------------------------------------------------------
#
# Non-interactive CER analysis state object and S3 methods
#
# --------------------------------------------------------------------------------------------------

# Construct a CERAnalysisState object from the validated list of `fields`.
# Return the same list with the class attribute used by the S3 print method.
new_cer_analysis_state <- function( fields )
{
  if( !is.list( fields ) )
  {
    stop( "fields must be a list." )
  }

  class( fields ) <- "CERAnalysisState"
  return( fields )
}

#' Print the evolving CER analysis state
#'
#' @param x A `CERAnalysisState` object.
#' @param ... Additional arguments (ignored).
#' @return `x`, invisibly.
#' @export
print.CERAnalysisState <- function( x, ... )
{
  if( !inherits( x, "CERAnalysisState" ) )
  {
    stop( "x must be a CERAnalysisState object." )
  }

  cat( "\nCERAnalysisState\n" )
  cat( "- Looks completed:", x$completed_looks, "of",
       paste0( length( x$info_frac ), "\n" ) )
  cat( "- Active hypotheses:",
       if( length( x$active_hypotheses ) == 0 ) "none" else
         paste( x$active_hypotheses, collapse = ", " ), "\n" )
  if( x$completed_looks == 0L )
  {
    cat( "- Status: initial setup\n" )
    cat( "- Arms:", x$nArms, "\n" )
    cat( "- Endpoints:", x$nEps, "\n" )
    cat( "- Test:", x$test.type, "\n" )
    cat( "- Alpha:", x$alpha, "\n" )
    if( isTRUE( x$bIsPE ) )
    {
      if( is.null( x$allocation ) || is.null( x$planned_boundary ) )
      {
        cat( "- PE planning incomplete; analysis unavailable.\n" )
        cat( "\nPlanned final full-population sample sizes:\n" )
        print( x$vFullPopulationSampleSizes )
        cat( "\nPlanned final subgroup sample sizes:\n" )
        print( x$vSubpopulationSampleSizes )
      } else
      {
        cat( "- PE planning complete; look-2 analysis unavailable.\n" )
        cat( "\nPlanned cumulative full-population sample sizes:\n" )
        print( x$allocation$cumulative$full )
        cat( "\nPlanned cumulative subgroup sample sizes:\n" )
        print( x$allocation$cumulative$subgroup )
        cat( "\nPlanned stopping boundary:\n" )
        print( x$planned_boundary$PlanBdryTable$Stage1_Boundary )
        if( !is.null( x$planned_boundary$PlanBdryTable$Stage2_Boundary ) )
        {
          print( x$planned_boundary$PlanBdryTable$Stage2_Boundary )
        }
      }
    } else
    {
      cat( "\nPlanned cumulative sample allocation:\n" )
      print( x$allocation$cumulative )
      cat( "\nPlanned stopping boundary:\n" )
      print( x$planned_boundary$PlanBdryTable$Stage1_Boundary )
      if( !is.null( x$planned_boundary$PlanBdryTable$Stage2_Boundary ) )
      {
        print( x$planned_boundary$PlanBdryTable$Stage2_Boundary )
      }
    }
  } else if( isTRUE( x$trial_completed ) )
  {
    cat( "- Status:", x$completion_reason, "\n" )
  } else
  {
    cat( "- Status: continuing\n" )
  }

  if( x$completed_looks == 1L && !is.null( x$results$stage1 ) )
  {
    # CER/PCER is available only when a later look is planned.
    # cat("\n Stage 1 raw p-values:\n")
    # print(x$p_stage1)
    cat("\nStage 1 primary decisions:\n")
    # print(x$results$stage1$primary_rejection)

    # if( !is.null( x$results$stage1$cer_pcer ) )
    # {
    #   cat("\nCER/PCER table:")
    #   print(x$results$stage1$cer_pcer$table)
    # }
    print(x$results$stage1$stage1_tables)
  }
  if( x$completed_looks > 1L && !is.null( x$results$stage2 ) )
  {
    # # At the final look, report the incremental p-values supplied for stage 2
    # # and the resulting primary decisions.
    # cat("\n Stage 2 raw p-values:\n")
    # print(x$incremental_stage2_pvalues)
    # cat("\nStage 2 primary decisions:\n")
    # print(x$results$stage2$primary_rejection)
    Stage2Tables <- if(is.null( x$results$stage2$adapt_test_tables ))
    {
      list(
        "Test_Intersection_Hypothesis" = x$results$stage2$test_intersection_hypothesis,
        "Final_Rejection_Status" = x$results$stage2$final_rejection_status
      )
    }
    else
    {
      list(
        "Adapt_Test_Tables" = x$results$stage2$adapt_test_tables,
        "Test_Intersection_Hypothesis" = x$results$stage2$test_intersection_hypothesis,
        "Final_Rejection_Status" = x$results$stage2$final_rejection_status
      )
    }

    print(Stage2Tables)
  }

  return( invisible( x ) )
}
