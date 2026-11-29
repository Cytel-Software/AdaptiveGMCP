# PC Analysis Correlation Notes

This note explains the role of the `mCorrelation` argument in the non-interactive PC analysis API.

## Summary

- `SetupAnalysisPC()` no longer accepts a `Correlation` argument.
- `AnalyzeLookPC()` accepts `mCorrelation` as a look-level input.
- For `strTestType = "Dunnett"` or `"Partly-Parametric"`, `mCorrelation` is mandatory at look 1.
- For later looks, `mCorrelation` is optional; if omitted, the most recently stored matrix is reused.
- These matrices affect the multiplicity-adjusted intersection p-values used by the p-value combination analysis.
- They do not directly change graph weights, transition rules, alpha-spending boundaries, or selection decisions.

## `Correlation` in `SetupAnalysisPC()`

`SetupAnalysisPC()` does not accept user-supplied correlation input.

Behavior depends on `strTestType`:

- `"Dunnett"` and `"Partly-Parametric"`:
  - `mcpObj$Correlation` is initialized to `NULL`.
  - The required matrix is supplied at look 1 through `AnalyzeLookPC(mCorrelation = ...)`.
- `"Bonf"`:
  - `mcpObj$Correlation` is initialized to a diagonal/`NA` matrix.
  - This effectively removes parametric dependence borrowing across different hypotheses.
- `"Sidak"` and `"Simes"`:
  - `mcpObj$Correlation` is initialized to `NA` and is not meaningfully used in the adjusted p-value calculation.

Key code:

- `R/PcAnalysisApi.R`: correlation setup and storage in `mcpObj$Correlation`
- `R/pValueAdaptGmcpHelper.R`: downstream use in adjusted p-value calculations

## `Correlation` in `AnalyzeLookPC()`

`AnalyzeLookPC()` accepts `mCorrelation` as a look-level argument.

- At look 1, `mCorrelation` is required for `strTestType = "Dunnett"` and `"Partly-Parametric"`.
- At look > 1, `mCorrelation` is optional for those test types.
- If supplied, it is validated by `applyCorrelationUpdate()` and replaces the stored matrix.
- If omitted at look > 1, the previously stored matrix remains in effect.
- It must be a symmetric `d x d` matrix with diagonal equal to 1.
- Entries must lie in `[-1, 1]` or be `NA`.
- If the current `strTestType` is `"Dunnett"` and `mCorrelation` contains any `NA`, the code issues a warning and converts `strTestType` to `"Partly-Parametric"` before storing the replacement matrix.

Important detail:

- `mCorrelation` is a full replacement when provided, not an incremental patch.
- The matrix dimension stays tied to the full initial hypothesis set, not only the currently active hypotheses.

Key code:

- `R/PcAnalysisApi.R`: applies `Correlation` before per-look analysis/adaptation
- `R/PcAnalysisHelpers.R`: `applyCorrelationUpdate()`

## How Correlation Is Used in the Analysis

At each look, `PerLookMCPAnalysis()` passes `mcpObj$Correlation` into `compute_adjP()` for each intersection hypothesis.

- `compute_adjP()` uses the correlation matrix for `"Partly-Parametric"`, `"Dunnett"`, and `"Bonf"`.
- `comb.test()` then decides how to evaluate the intersection:
  - If a subset has known correlations, it uses a parametric multivariate normal probability calculation via `mvtnorm::pmvnorm()`.
  - If some pairwise correlations are unknown (`NA`), the code partitions the hypotheses into cliques of mutually known correlations.
  - Singletons or disconnected pieces fall back to Bonferroni-like handling for those pieces.
- After that conversion step, a `Dunnett` analysis with `NA` entries is effectively handled as mixed / partly-parametric for the affected intersections rather than using a distinct Dunnett-only rule.
- More generally, once the warning/normalization step is past, the downstream adjusted p-value computation does not distinguish between `"Dunnett"` and `"Partly-Parametric"`; the actual behavior is driven by the supplied correlation matrix and where it contains known values versus `NA`.

This means the correlation matrix controls how much parametric dependence information is used when computing adjusted p-values for intersection hypotheses.

## Role in the Full PC Analysis Flow

The p-value combination method works in two layers:

1. At each look, compute adjusted p-values for each relevant intersection hypothesis.
2. From look 2 onward, combine look-wise adjusted p-values across looks using the inverse-normal method.

`mCorrelation` matters in step 1:

- They determine the adjusted p-values produced at the current look.
- Those adjusted p-values are then carried forward into the inverse-normal combination step.
- Because of that, a correlation update can affect both the current rejection decision and all later combined p-values.

By contrast, these inputs do not directly control:

- graph structure updates (`vWeights`, `mGMatrix`)
- hypothesis selection (`vSelectHypo`)
- group-sequential boundaries from `rpact`
- inverse-normal weights derived from `vInfoFracts`

## Practical Interpretation

For `"Dunnett"` and `"Partly-Parametric"`, supply `mCorrelation` at look 1.

At later looks, supply `mCorrelation` only when the dependence structure needs to change; otherwise omit it to keep using the current stored matrix.

## Exported Population-Enrichment Calculator

`CalculatePECorrelationMatrix(vFullPopulationSampleSizes,
vSubpopulationSampleSizes, nEndpoints)` calculates the matrix independently
of a graph or analysis state. Its sample-size vectors are control-first and
must have equal lengths, at least one treatment, finite positive values, and
subgroup counts no greater than full-population counts. `nEndpoints` is a
positive integer; arm counts are shared across endpoints.

The assumptions are independent arms, one subgroup nested within the full
population in each arm, and treatment-versus-control mean differences with a
common variance across arms and populations within each endpoint. Sample counts
alone do not determine correlations for arbitrary unequal-variance statistics.

For `V_Pi = 1 / n_P0 + 1 / n_Pi`, where arm 0 is the control:

- Different treatments in population P have correlation
  `(1 / n_P0) / sqrt(V_Pi * V_Pj)`.
- Full-population treatment i and subgroup treatment j, for different
  treatments, have correlation `(1 / n_F0) / sqrt(V_Fi * V_Sj)`. These pairs
  share only the control observations; reversing the treatment roles can give
  a different value when subgroup proportions vary between arms.
- The same treatment across populations has correlation `sqrt(V_Fi / V_Si)`.

The output is named `H1`, `H2`, and so on, with all full-population hypotheses
followed by all subgroup hypotheses. Within each population, endpoints are
ordered first and treatments second. Each known endpoint block is positive
semidefinite; singular blocks are allowed. Cross-endpoint correlations remain
unknown (`NA`) and are handled by the existing partly-parametric machinery.

`AnalyzeLookPEPC()` uses this exported calculator and selects the appropriate
active-hypothesis submatrix before passing it to `AnalyzeLookPC()`. For direct
use with `AnalyzeLookPC()`, similarly subset the calculator's full matrix to
the hypotheses active after any selection.

The calculator uses exactly the counts supplied and has no look history.
Counts must describe the data underlying the statistics. PE-PC retains its
existing cumulative-count input contract; it does not derive look-2 increments.
The stage-specific sample-handling concern remains separate from the
cross-population formula correction.
