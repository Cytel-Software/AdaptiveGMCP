# AdaptGMCP 2.5.0 (development version)

## New Features

* Added preliminary population-enrichment metadata, hypothesis mapping, and
  graph setup to `SetupAnalysisCER()`.
* `SetupAnalysisCER()` no longer requires endpoint-irrelevant standard deviation
  or control proportion lists for single-type endpoint designs.
* PE `SetupAnalysisCER()` now computes unrounded planned sample sizes,
  Z-statistic correlations, and intersection boundaries.
* PE `AnalyzeLookCER()` now supports look-1 decisions and original planned
  conditional future crossing probabilities.
* PE `AnalyzeLookCER()` now supports planned, unadapted look-2 analysis using
  the planned final sample sizes, information fraction, and look-2 boundaries.
  PE look-2 selection, sample-size changes, and graph changes return an error
  until boundary recalibration is available.
* PE `SetupAnalysisCER()` requires final per-arm full-population and subgroup
  sample sizes to be integers of at least 4, caps the full-population total at
  1,000,000, and requires at least one participant per arm outside the subgroup.

## Corrections

* `PlotGraphCER()` now uses the surviving intersection's weights and transitions
  after analysis, including look-2 strategy updates, instead of a stale graph.
* Completed population-enrichment CER trials now report that the trial has
  concluded instead of reporting that look-2 analysis is unavailable.
* CER results now report conditional errors in the same order as their
  parametric endpoint subsets.
* PE CER probability integration now falls back to Genz--Bretz when Miwa rejects
  a singular correlation block, while retaining the existing accuracy check.
* PE CER probability caching uses bounded dimension buckets and compares the
  full correlation matrix and limits, avoiding oversized environment names.
* PE first-look boundary calibration solves its multiplier on an alpha-scaled
  scale, preserving interim alpha spending when the planned amount is very small.

# AdaptGMCP 2.4.0 (2026-12-28)

## New Features

* Added exported `CalculatePECorrelationMatrix()` to calculate a population-
  enrichment test-statistic correlation matrix from control-first full-
  population and subgroup sample counts and an endpoint count. The function
  documents its common-variance assumptions, canonical hypothesis ordering,
  unknown cross-endpoint correlations, and support for singular endpoint blocks.
* `AnalyzeLookPEPC()` now reuses the exported calculator instead of an internal
  duplicate. Its cumulative sample-size contract, selection behavior, planned
  inverse-normal weights, and efficacy boundaries remain unchanged.
* `SetupAnalysisCER()` and `AnalyzeLookCER()` now support fixed-sample,
  single-look analyses with planned intersection boundaries and closed
  testing. Non-default sequential-design parameters produce a warning, and
  conditional error and second-look adaptation results are not calculated.
  Existing CER intersection calibration is retained, including when graph
  weights are lost.
* Improved non-interactive CER analysis output format to match the interactive
  CER analysis output format.

## Corrections

* Corrected different-treatment correlations across full and subgroup
  populations to use the shared full-population control covariance. Unequal
  subgroup proportions now produce valid positive-semidefinite endpoint
  blocks under the documented assumptions. The separate look-2 cumulative-
  versus-incremental sample-handling concern remains unresolved.

# AdaptGMCP 2.3.1 (2026-11-24)

## Corrections

* Updated the package release version to 2.3.1 to include the dependency
  installation fix omitted from version 2.3.0.

# AdaptGMCP 2.3.0 (development version)

## New Features

* Renamed `SetupDesign_CER()`, `AnalyzeLook_CER()`, `PlotGraph_CER()`,
  `SetupAnalysis_PC()`, `AnalyzeLook_PC()`, `SetupAnalysis_PE_PC()`,
  `AnalyzeLook_PE_PC()`, `genPowerTablePlots()`, and `simMAMSMEP_Wrapper()`
  to `SetupDesignCER()`, `AnalyzeLookCER()`, `PlotGraphCER()`,
  `SetupAnalysisPC()`, `AnalyzeLookPC()`, `SetupAnalysisPEPC()`,
  `AnalyzeLookPEPC()`, `GeneratePowerTablePlots()`, and
  `SimulateMAMSMEPWrapper()`, respectively. Their formal parameters now follow
  the documented naming conventions. `PlotAnalysisGraph()` keeps its function
  name but uses convention-aligned parameters. The legacy `adaptGMCP_CER()`,
  `adaptGMCP_PC()`, `simMAMSMEP()`, and `plotGraph()` APIs remain unchanged.

* Added fixture-driven CER simulation/API equivalence coverage using incremental
  stage-wise raw p-values, selection, and adapted sample-size inputs.

## Corrections

* Declared `visNetwork` and `reshape2` as required dependencies for graph
  plotting and stopped attaching them to the user's search path.

* Unified the non-interactive CER setup and analysis lifecycle: `SetupAnalysisCER()`
  returns the initial `CERAnalysisState`, `AnalyzeLookCER()` advances that state
  without a separate design argument, and `PlotGraphCER()` reads plotting
  metadata from the state. Removed the `CERDesign` class.

* `PlotAnalysisGraph()` renames its `stage` parameter to `nStage` to follow the
  documented integer naming convention; callers using the named `stage`
  argument must update their calls.

* Removed `bSelection` and `bUpdateStrategy` from the non-interactive
  `SetupAnalysisPC()` and `SetupAnalysisPEPC()` APIs. Selection and strategy
  changes are requested directly through look-level inputs; strategy changes
  require both `vWeights` and `mGMatrix`. Look-1 adaptation inputs continue to
  be ignored with a warning while the initial design is used.

* Corrected parametric CER covariance calculations for unequal allocation
  ratios so treatment indices consistently skip the leading control ratio.

* CER design inputs now expose consistent control/treatment arm names across
  allocation ratios, endpoint-specific standard deviations, and proportions;
  CER Look 2 sample-size adaptations are interpreted positionally in control
  and unique continuing-treatment arm order, regardless of names, and must
  specify exactly that number of arms.

* Removed the redundant strategy-update argument from `AnalyzeLookCER()`;
  strategy adaptations are supplied directly through `vWeights` and
  `mGMatrix`.

* Removed the duplicate stage-2 cumulative sample-size argument from
  `AnalyzeLookCER()`; cumulative Look 2 sample-size adaptations now use
  `vNewSampleSizes` exclusively.

* Non-interactive CER Look 1 analysis now reuses the planned design computed by
  `SetupDesignCER()` instead of recalculating it; the legacy interactive CER
  API retains its existing planning behavior.

* Improved `print.PCAnalysisState()` output so setup states show the design
  boundary and inverse-normal weights, while analyzed states show only the
  current look's adjusted p-values, combined p-values when applicable, and
  primary-hypothesis rejection statuses.

* CER adapted-boundary analysis now derives stage-2 allocation ratios from
  incremental stage-2 accrual, matching the simulation workflow.
* CER stage-2 analysis marks arms without continuing hypotheses unavailable
  after selection or sample-size adaptation, preserving simulation compatibility.

* `SetupAnalysisPC()` now initializes the hypothesis map used to validate
  interim hypothesis selection.

### Non-Interactive Conditional Error Rate Analysis

* Added `SetupDesignCER()`, `AnalyzeLookCER()`, and `PlotGraphCER()` for
  deterministic two-look CER analyses.
* Added design/state S3 objects, structured look history and CER/PCER results,
  deterministic selection, sample-size, and strategy adaptations, validation,
  plotting, and a worked non-interactive example.
* Corrected CER stage-2 cumulative p-value handling and endpoint/hypothesis
  indexing, and hardened mixed and non-parametric CER planning paths.

## Quality Improvements

* Added a clean Windows source-installation and CER graphing smoke test to PR
  and release checks.
* Added fixture-driven numerical equivalence tests between `adaptGMCP_CER()`
  and the non-interactive `SetupDesignCER()`/`AnalyzeLookCER()` workflow
  across all shared CER regression scenarios.
* Added reusable PC API test fixtures/assertion helpers and expanded
  `SetupAnalysisPC()`/`AnalyzeLookPC()`/`PlotAnalysisGraph()` test coverage:
  state-transition and completion-semantics tests (`completion_reason`,
  `look_history` integrity, post-completion error stability), remaining
  `typeOfDesign` and `chooseMVTAlgo()` branch coverage, and `PlotAnalysisGraph()`
  stage edge-case/validation tests.

---

# AdaptGMCP 2.2.0 (2026-09-04)

## New Features

### Non-Interactive Interface for Population-Enrichment Analysis using P-Value Combination Method

* `SetupAnalysis_PE_PC()`: Creates a non-interactive population-enrichment
  P-value-combination analysis state from design parameters.
* `AnalyzeLook_PE_PC()`: Advances the analysis state by one look using raw
  p-values and cumulative full-population and subgroup sample sizes. The
  look-specific correlation matrix is calculated from those sample sizes.
* Refreshed the population-enrichment PE-PC example and user documentation
  with the finalized two-look workflow, planned-versus-observed sample-size
  guidance, p-value interpretation, and input troubleshooting notes. The
  generic PC example remains a separate multi-look workflow.

## Quality Improvements

* Added regression testing for `adaptGMCP_CER()`

---

# AdaptGMCP 2.1.0 (2026-04-11)

## New Features

### Non-Interactive Analysis Interface (P-Value Combination Method)
* `SetupAnalysis_PC()`: New non-interactive setup function that initialises a
  `PCAnalysisState` object from design parameters (graph weights, transition matrix, test
  type, alpha level, information fractions, group-sequential design, and correlation). No
  console prompts — all inputs are passed as function arguments.
* `AnalyzeLook_PC()`: Advances a `PCAnalysisState` object by exactly one look. Accepts the
  raw p-values for active hypotheses and optional adaptation inputs (selection, weight/graph
  update, correlation update). Returns the updated state object.
* `PlotAnalysisGraph()`: Plots the hypothesis graph stored in a `PCAnalysisState` object at
  any stage of the analysis (initial graph, after a specific look, or current).

These functions are designed for automated pipelines, batch processing, and scripted analyses
where interactive console input is not appropriate. They replicate the behaviour of the
existing interactive `adaptGMCP_PC()` function.

---

# AdaptGMCP 2.0.0 (2026-01-16)

## Major Release

This is the first stable production release of AdaptGMCP, transitioning from date-based versioning to semantic versioning.

## New Features

### Multi-Endpoint Support
* **Multiple Continuous Endpoints**: Full support for analysis and simulations for adaptive multi-arm trials with multiple continuous endpoints
* **Multiple Binary Endpoints**: Complete implementation of analysis and simulations for trials with multiple binary endpoints  
* **Mixed Endpoints**: Support for analysis and simulations for trials combining continuous and binary endpoints

### Analysis Functions
* `adaptGMCP_CER()`: Adaptive GMCP analysis using Conditional Error Rate (CER) method and closed testing
  - Supports continuous, binary, and mixed endpoints
  - Parametric, non-parametric, and partly-parametric test options
  - Two-stage adaptive designs with optional stage 2 adaptation
  - Multiple winner selection strategies
  - Flexible update strategies
  - Interactive graph visualization
  
* `adaptGMCP_PC()`: Adaptive GMCP analysis using Combined P-Value (PVCombo) method and closed testing
  - Supports continuous, binary, and mixed endpoints
  - Parametric, non-parametric, and partly-parametric test options
  - Two-stage adaptive designs with optional stage 2 adaptation
  - Multiple winner selection strategies
  - Flexible update strategies
  - Interactive graph visualization

### Simulation Capabilities
* `simMAMSMEP()`: Comprehensive simulation capability for Multi-Arm Multi-Endpoint trials with 2 stages
  - Supports continuous, binary, and mixed endpoints
  - Supports both PVCombo and CER methods
  - Parametric, non-parametric, and partly-parametric test options
  - Uses closed testing for strong FWER control
  - Configurable test statistics for continuous (t-test equal/unequal variance) and binary (pooled/unpooled) endpoints
  - Endpoint correlation modeling
  - Parallel processing support for large-scale simulations

## Breaking Changes

* Version numbering changed from date-based (13.6.24) to semantic versioning (2.0.0)
* This marks the transition to a stable, production-ready API
* Functions removed: simMAMSMEP_CONT(), gmcpPlot(), adaptGMCP_BIN_CER(), adaptGMCP_CONT_CER(), MAMSMEP_sim2(), mnMAMSMEP_sim(), SingleSimAnalysis(), adaptGMCP_CER()

---

# AdaptGMCP 13.6.24 (2024-12-03)

## Pre-release: MAMSMEP Binary

Initial pre-release focusing on continuous and binary endpoint functionality for multi-arm multi-stage multi-endpoint trials.

* Working and well tested implementation of analysis and simulations with multiple continuous endpoints
* Untested implementation of binary endpoints
* Comprehensive test suite added
* Documentation expanded with detailed examples
