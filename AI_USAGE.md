# AI Usage

## 1. AI Systems Used

- ChatGPT (OpenAI)

## 2. Scope of AI Assistance

ChatGPT assisted with the following aspects of package development:

- Interpretation of the project instructions and SPIDER Algorithm Specification.
- R package initialization, dependency management, and troubleshooting.
- Implementation of the baseline SPIDER algorithm and required S3 return object.
- Implementation of `print.spider()`, `summary.spider()`, `plot.spider()`, and `extract_models()`.
- Development of manual and automated tests for algorithm correctness, invariants, reproducibility, and edge cases.
- Identification and correction of implementation issues.
- Development of README.md, roxygen2 documentation, and vignette sections describing implementation bugs and package validation.
- Establishment of an outline for DESIGN.md.
- Development of the correlated Gaussian simulation generator and simulation analysis.
- Development of the College training/test analysis, Rashomon filtering, predictor inclusion analysis, and Jaccard diversity calculations.
- Implementation and testing of the rank-weighted SPIDER variant.
- Interpretation of empirical results and preparation of the corresponding vignette sections.

AI-generated code was implemented incrementally and evaluated through manual calculations, independent comparisons, and automated testing.

An initial AI-generated explanation for DESIGN.md was rejected in favor of an outline containing guiding questions. The final explanations will be written independently by the group in accordance with the instructor's requirements.

## 3. Validation and Correction of AI Suggestions

### Example 1 — Package Initialization

**AI Suggestion:** Initialize the R package using `usethis::create_package(path = ".")`.

**Identified Problem:** The command produced an unexpected nested-project warning within the existing RStudio project.

**Correction:** Cancel the initialization and replace `path = "."` with `path = getwd()` to explicitly identify the repository directory.

**Verification:** Inspect the resulting package structure and DESCRIPTION metadata to confirm successful initialization in the correct directory.

### Example 2 — Random Number Generator State Preservation

**AI Suggestion:** Use `withr::local_seed(seed)` to establish reproducible candidate sampling while preserving the global random number generator (RNG) state.

**Identified Problem:** The global RNG state changed following SPIDER execution. Independent testing reproduced the failure outside the SPIDER implementation, and subsequent random number sequences differed from the control condition.

**Correction:** Replace `withr::local_seed()` with `withr::with_seed()` and enclose the complete model search within the temporary seed scope.

**Verification:** The corrected implementation preserved `.Random.seed` and subsequent random number sequences. Previously validated candidate matrices, criterion values, and retained model indices remained unchanged. Permanent regression tests were added to verify RNG preservation.

The underlying cause of the original behavior in the testing environment was not established.

### Example 3 — Package Namespace Conflict

**AI Suggestion:** Transition from manually sourcing R files to loading the development package using `devtools::load_all()`.

**Identified Problem:** A previously sourced copy of `spider()` masked the package function, causing the returned package version metadata to be missing.

**Correction:** Remove the globally sourced function using `rm(list = c("spider"))`, reload the development package, and explicitly call `spider::spider()`.

**Verification:** Confirm that the function belongs to the package namespace, the returned metadata reports version 0.0.1, and previously validated criterion values remain unchanged.

### Example 4 — Graphical Argument Conflicts

**AI Suggestion:** Implement `plot.spider()` using predefined graphical arguments while forwarding additional user-supplied arguments through `...`.

**Identified Problem:** Supplying custom graphical arguments produced duplicate arguments in the underlying plotting functions. Custom titles generated a warning, while custom colors generated an execution error.

**Correction:** Store default graphical arguments in a named list, replace matching defaults with user-supplied arguments, and execute the plotting function using `do.call()`.

**Verification:** Customized plots executed successfully without altering the underlying criterion vectors or model count matrices. Default and edge-case plots remained functional, and automated regression tests were added to verify graphical customization.

## 4. Independent Verification

All testing and package validation commands were executed locally by the group.

### Automated Testing

| Testing Category | Passing Expectations |
|---|---:|
| Structural and selection invariants | 107 |
| Reproducibility | 27 |
| Edge cases | 91 |
| Methods and helpers | 56 |
| Rank-weighted invariant | 172 |
| **Total** | **453** |

The complete test suite passed with zero failures, warnings, or skipped tests. The 453 passing expectations are reflected int he total. 
Simulation, College analysis, and equal-budget variant comparisons were executed locally and interpreted using the observed results.

### Package Validation

The baseline package successfully passed `devtools::check()` with:

- 0 errors
- 0 warnings
- 0 notes

Local installation and package loading were subsequently verified in a fresh R session.

### Testing Environment

- R version: 4.5.2
- Operating system: Windows 11 x64
- withr version: 3.0.2
- RNG settings: Mersenne-Twister, Inversion, Rejection

These results reflect validation of the baseline package and associated methods as of December 2, 2026, before the remaining empirical studies and variant development.

## 5. Conversation Records

- ChatGPT conversation link or export: [https://chatgpt.com/share/6b1074a6-9468-83ea-b75e-96d9891855c3]
