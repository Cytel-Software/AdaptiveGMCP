# Draft plan: Non-interactive Population-enrichment CER analysis

Status: Stages 1–3 are complete and approved. Stage 4 (planned, unadapted
look 2) is implemented and verified, and awaits review. Review and approve
each subsequent stage before implementation.

Related epic: [#231](https://github.com/Cytel-Software/AdaptiveGMCP/issues/231).

## Scope and agreed behavior

- Extend only the non-interactive `SetupAnalysisCER()` and `AnalyzeLookCER()`
  workflows for a full population and one nested subgroup. Interactive CER and
  simulations are out of scope.
- Select PE mode at setup only, when both population sample-size vectors are
  supplied and valid. Supplying only one vector, or an invalid pair, is an
  error. If both are omitted, retain existing non-PE behavior and defaults.
- In PE mode, ignore `nSampleSize` and `vAllocRatios`. The two vectors added
  for PE describe planned final cumulative sample sizes, ordered control first
  and then treatment arms. Their lengths must match `nArms`; all sizes must be
  integers of at least 4, the full-population total must not exceed 1,000,000,
  and each subgroup arm size must be at least 1 smaller than its corresponding
  full-population arm size.
- The PE hypothesis order is full population first, subgroup second; within
  each population, order by endpoint and then treatment. Default graph weights
  are equal and the default transition matrix is zero, sized for all PE
  hypotheses.
- Retain the existing endpoint types and binary control-proportion handling.
  Ignore `lSigma` in PE mode and assume common outcome variance across arms
  and populations within each endpoint under the null, as documented by
  `CalculatePECorrelationMatrix()`. Cross-endpoint correlations remain unknown.
- Support one or two looks. At setup, planned look-1 population sample sizes are
  final sample sizes multiplied by `vInfoFracts[1]`; retain fractional planned
  sample sizes without rounding. Assume actual look-1 sample sizes during analysis
  match these planned look-1 sample sizes.  
- At look 2 (Stage 5), the PE vectors are optional and describe full-length cumulative
  sample sizes. If omitted, use the planned final sample sizes. If supplied,
  neither the full-population nor subgroup sample size in an arm may be reduced
  below plan, except for a stopped arm. Subgroup-only recruitment is allowed
  when this rule is met.
- Hypothesis selection is explicit and is not inferred from sample sizes.
  Sample sizes describe recruitment: full-population sample sizes include
  subgroup participants.
  Incremental sample sizes must be nested, and must support every continuing test.
- Look-2 p-values should be based on incremental stage-2 data and must be consistent
  with the supplied sample sizes and the model. Support hypothesis selection,
  sample-size changes and graph-strategy changes.

## Stage 1: Setup inputs and hypothesis map

| File / function | Planned change and reason |
|---|---|
| [`SetupAnalysisCER()`](../R/CERAnalysisApi.R) | Add the two optional PE vectors at the end of the signature to preserve positional calls. Determine PE versus non-PE mode and preserve existing non-PE defaults. |
| `.cer_validate_design_inputs()` in [`CERAnalysisApi.R`](../R/CERAnalysisApi.R) | Validate according to mode. In PE mode, ignore `nSampleSize`, `vAllocRatios` and `lSigma`; require final integer arm sizes of at least 4, a full-population total no greater than 1,000,000, and at least one participant per arm outside the subgroup. For non-PE designs, validate standard deviations only when continuous endpoints exist. Validate control proportions only when binary endpoints exist. |
| `SetupAnalysisCER()` graph defaults | Preserve the existing non-PE defaults. After selecting PE mode, use `missing()` separately for `vWeights` and `mGMatrix`; validate dimensions and explicitly supplied graph inputs before initializing omitted values to equal weights and a zero-transition matrix, respectively, sized for all PE hypotheses. Never replace explicitly supplied values. Document the mode-dependent defaults in the API help. |
| [`GetPECERHypoMap()`](../R/cerConnectedSets.R) | Map each PE hypothesis to population, endpoint and treatment in the approved order using `getHypoMap2()`. Leave existing non-PE mapping unchanged. |
| [`getPlotText()`](../R/graphPlot.R) | Include population in PE graph descriptions so hypotheses are distinguishable; preserve non-PE text. |
| [`CERAnalysisState`](../R/CERAnalysisState.R) and state helpers in [`CERAnalysisApi.R`](../R/CERAnalysisApi.R) | Store PE mode, population-specific planned sample sizes and mapping. Ensure printed and inspectable state identifies both populations without altering the existing non-PE state contract. |

**Review gate:** Input rules, graph dimensions, mapping and state representation.

Stage 1 initially returned an explicitly incomplete PE state. Stage 2 added
planned allocations, correlations, and boundaries.

## Stage 2: Planned sample sizes, correlations and boundaries

| File / function | Planned change and reason |
|---|---|
| [`CalculatePECorrelationMatrix()`](../R/CalculatePECorrelationMatrix.R) | Reuse for the planned PE correlation matrix. Preserve its public contract and PEPC behavior. |
| [`ComputePECERPlannedDesign()`](../R/cerPlanBoundary.R) | Construct proportional look-wise population sample sizes and joint Z-statistic correlations without absolute information or score-scale covariance; retain the existing non-PE planning path. |
| [`connSets()`](../R/cerConnectedSets.R) | Reuse endpoint group identifiers to group full and subgroup hypotheses. Keep cross-endpoint correlations unknown; do not replace them with zero. |
| `ExitPECERProbability()` in [`cerPlanBoundary.R`](../R/cerPlanBoundary.R) | Compute Z-scale boundary-crossing probabilities using endpoint-relative indices even when hypotheses are not contiguous in global order. Preserve existing non-PE probability functions. |
| [`planBdryCER()`](../R/cerPlanBoundary.R) | Reuse intersection calibration with PE Z correlations for fixed-sample and two-look boundaries. |

**Review gate:** Planned matrices, hypothesis ordering, boundary calculations
and cross-endpoint treatment. Verify against independently calculated small
examples, including near-identical populations. Target an estimated absolute
integration error no greater than `1e-5` per multivariate probability; report
an error if this accuracy cannot be achieved.

## Stage 3: Look 1 and original conditional error

| File / function | Planned change and reason |
|---|---|
| [`AnalyzeLookCER()`](../R/CERAnalysisApi.R), look-1 path | Reuse the PE planned design and boundaries, accept p-values in the approved hypothesis order, and preserve the original planned information for later use. |
| [`PerformStage1Test()`](../R/cerStage1Analysis.R) | Consume the precomputed PE design and error if it is missing; retain the existing non-PE planning fallback and interactive CER behavior. |
| [`getCER()`](../R/cerComputation.R) | Calculate original-design CER/PCER using planned PE Z correlations and the information fraction, including intersections across populations. Report future look-2 crossing probabilities even when a local intersection already crossed at look 1, matching non-PE behavior. |
| [`getStage2PlanSigma()`](../R/cerComputation.R), [`getHypoSS()`](../R/cerAdaptBoundary.R) and [`getPCER()`](../R/cerBoundaryNonParametric.R) | Preserve the non-PE path. PE conditional probabilities do not require absolute information or score-scale covariance. |

**Review gate:** Look-1 decisions and original conditional-error values,
including an intersection spanning both populations.

Stage 3 review correction: the look-1 state and plot now use the surviving
planned intersection's weights and transitions. Regression tests verify
weight redistribution, removed edges, and an empty graph after all rejections.

## Stage 4: Planned, unadapted look 2

Adapted look-2 analysis moved to Stage 5 because sample-size changes,
selection and graph changes all require boundary recalibration. Stage 4 adds
no PE sample-size arguments.

| File / function | Change and reason |
|---|---|
| [`AnalyzeLookCER()`](../R/CERAnalysisApi.R), look-2 path | Enable PE look 2 for the planned design. Use the planned final sample sizes and the planned look-1 information fraction $t_1$ for every hypothesis, combine look-1 and incremental look-2 p-values with the inverse-normal method, and perform closed testing with the planned look-2 boundaries of the surviving intersections. Retain look-1 rejections and update the current graph. Keep the non-PE path unchanged. |
| [`AnalyzeLookCER()`](../R/CERAnalysisApi.R), PE adaptation guard | Return an informative error when `vSelectHypo`, `vNewSampleSizes`, `vWeights` or `mGMatrix` is supplied for PE look 2, rather than silently ignoring it. |
| `.cer_validate_state_compatibility()` in [`CERAnalysisApi.R`](../R/CERAnalysisApi.R) | Accept the PE population-specific planned allocation list. |
| [`SetupAnalysisCER()`](../R/CERAnalysisApi.R) | Narrow the setup warning to unavailable look-2 adaptations. |

**Review gate:** PE look-2 decisions against an independent closed-testing
calculation with $t_1 \ne 0.5$, retained look-1 rejections and graph updates,
errors for each adaptation argument, and unchanged non-PE regressions.

## Stage 5: Adapted look 2 — sample sizes, recalibration, selection and graph changes

| File / function | Planned change and reason |
|---|---|
| [`AnalyzeLookCER()`](../R/CERAnalysisApi.R), look-2 path | Add optional full-length PE cumulative sample-size vectors. If omitted, use planned final sample sizes; if supplied, validate them together. Continue using `vNewSampleSizes` only for non-PE. |
| Internal validation in [`CERAnalysisApi.R`](../R/CERAnalysisApi.R) | Require every arm's total to be at least its planned look-1 sample size and each arm's subgroup increment not to exceed its full-population increment. Allow stopped arms below plan, including a zero increment, and require positive incremental information for continuing hypotheses. Do not infer selection from sample sizes. |
| [`getStage2Sigma()`](../R/cerVarianceParametricTests.R) or a PE-specific counterpart | Derive incremental sample sizes, stage-2 correlations and per-hypothesis information from the adapted design, distinguishing independent stage-wise increments from pooled cumulative information. |
| [`CalculatePECorrelationMatrix.R`](../R/CalculatePECorrelationMatrix.R) | Handle the public calculator's requirement for positive sample sizes when inactive populations or arms have zero increments. Prefer sharing its existing calculation logic rather than duplicating formulas; keep its public behavior and PEPC use unchanged. |
| [`adaptBdryCER()` and `getAdaptBdry2()`](../R/cerAdaptBoundary.R) | Preserve each original intersection's planned conditional-error allowance, then recalibrate its restricted continuing test using adapted PE information, correlations and graph weights. |
| [`exitProbStage2Cond()`](../R/cerBoundaryParametric.R) | Verify and, where needed, support hypothesis-specific information fractions and singular stage-2 covariance. |
| [`applySelection()` and `applyStrategyUpdate()`](../R/PcAnalysisHelpers.R) | Reuse existing selection and strategy mechanisms where they work with the PE map. Preserve intersections containing continuing hypotheses and do not infer selection from recruitment. |
| [`AnalyzeLookCER()`](../R/CERAnalysisApi.R) | Combine look-1 and incremental look-2 p-values using the same per-hypothesis information fractions used in recalibration. Remove the Stage 4 PE adaptation guard. |

**Review gate:** Explicit examples for unchanged sample sizes, increases,
stopped arms, subgroup-only recruitment and invalid nesting. Decide the precise
internal zero-increment handling before implementing it. Verify selection,
sample-size changes and graph changes separately, then in combination. In
particular, verify that $H_1 \cap H_2$ remains relevant when $H_1$ is dropped
and $H_2$ continues.

## Stage 6: Tests and compatibility

| Test file | Coverage |
|---|---|
| [`test-CERAnalysisApi.R`](../tests/testthat/test-CERAnalysisApi.R) | PE input validation, mapping, both looks, adaptations, sample-size assumptions and error cases. |
| [`test-CERSingleLook.R`](../tests/testthat/test-CERSingleLook.R) | One-look PE boundaries and decisions. |
| [`test-PECorrelationMatrix.R`](../tests/testthat/test-PECorrelationMatrix.R) and [`test-PeAnalysisApi.R`](../tests/testthat/test-PeAnalysisApi.R) | Confirm calculator and PEPC behavior remain unchanged if shared calculation logic is adjusted. |
| [`test-CERNonInteractiveApi.R`](../tests/testthat/test-CERNonInteractiveApi.R) and [`test-CERRegressionApi.R`](../tests/testthat/test-CERRegressionApi.R) | Existing non-PE and shared-helper regression coverage. |

Use focused package-aware tests after each stage. Include independent numerical
checks of planned and conditional crossing probabilities, unequal adapted
fractions, singular correlations and all three CER test types. Broaden
regression testing when shared helpers change.

## Stage 7: Documentation

| File | Planned change |
|---|---|
| Roxygen in [`CERAnalysisApi.R`](../R/CERAnalysisApi.R) | Document PE inputs, ordering, sample-size rules, look-1 assumption, incremental look-2 p-values and model assumptions. |
| [`SetupAnalysisCER.Rd`](../man/SetupAnalysisCER.Rd) and [`AnalyzeLookCER.Rd`](../man/AnalyzeLookCER.Rd) | Regenerate from roxygen; do not edit manually. |
| [`CER_analysis.md`](CER_analysis.md) | Add a PE non-interactive example and distinguish it from interactive analysis. |
| [`NEWS.md`](../NEWS.md) and [`DESCRIPTION`](../DESCRIPTION) | Record the user-visible change and review the release-version decision. |

## Principal risks

- **Shared helpers:** Interactive CER, non-PE CER and PEPC must retain their
  current behavior.
- **Statistical consistency:** Original conditional error must never use
  adapted design quantities; recalibration and p-value combination must use
  consistent adapted information.
- **Numerics:** Subgroup-only recruitment can produce singular stage-2
  correlations; unknown cross-endpoint correlations must remain unknown.
- **Scope:** No simulation functionality or interactive API changes. No new
  dependency is planned.
