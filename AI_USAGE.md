# AI Usage

## AI Systems Used

- ChatGPT (OpenAI)

## Session 1 — December 1, 2026

### Purpose

- Review the final project instructions and SPIDER Algorithm Specification.
- Establish the local GitHub repository and RStudio development environment.
- Initialize the R package structure, metadata, and licensing.
- Troubleshoot package development tools and dependencies.
- Develop the baseline SPIDER algorithm, including input validation, data structure initialization, model evaluation, predictor screening, candidate generation, and iterative model selection.
- Construct the required S3 return object and associated metadata.
- Develop and execute preliminary tests to verify algorithm correctness, reproducibility, and edge-case behavior.
- Develop package documentation and establish an outline for DESIGN.md.

### AI Contributions

ChatGPT assisted with generating R code, explaining programming operations, identifying potential implementation issues, proposing test cases, troubleshooting errors, and drafting package documentation.

Suggested implementations were developed incrementally and evaluated through manual calculations, independent comparisons, and targeted tests before being accepted or modified.

### Validation and Correction of AI Suggestions

#### Example 1 — Package Initialization

**AI Suggestion:** Initialize the R package within the existing GitHub repository using `usethis::create_package(path = ".")`.

**Identified Problem:** The command produced an unexpected warning indicating that the new project would be nested within an existing RStudio project.

**Correction:** The original initialization was cancelled, and the command was revised to use `path = getwd()` to explicitly identify the existing repository directory.

**Verification:** The revised command successfully initialized the package. The resulting file structure and DESCRIPTION metadata were inspected using `list.files()` and `read.dcf()` to confirm that the package was created in the correct directory.

#### Example 2 — Random Number Generator State Preservation

**AI Suggestion:** Use `withr::local_seed(seed)` to ensure reproducible candidate sampling without permanently altering the user's global random number generator (RNG) state.

**Identified Problem:** Testing the iterative SPIDER search revealed that the global RNG state changed following function execution. An independent minimal example reproduced the failure outside the SPIDER implementation. A comparison of subsequent random number sequences also confirmed that RNG preservation was unsuccessful.

**Correction:** Replace `withr::local_seed()` with `withr::with_seed()` and enclose the complete SPIDER search within the temporary seed scope.

**Verification:** The revised implementation passed all six verification checks:

- Independent testing confirmed that `withr::with_seed()` preserved the global RNG state.
- The complete SPIDER function preserved `.Random.seed`.
- Subsequent random number sequences were identical to those generated without executing SPIDER.
- Previously validated candidate model matrices remained unchanged.
- Previously validated criterion values remained unchanged.
- Previously validated retained model indices remained unchanged.

The underlying reason for the original behavior of `withr::local_seed()` was not established. However, the alternative implementation resolved the observed failure without altering previously verified algorithm results.

**Testing Environment:**

- R version: 4.5.2
- withr version: 3.0.2
- RNG generator: Mersenne-Twister
- Normal generator: Inversion
- Sampling method: Rejection

#### Example 3 — Package Namespace Conflict

**AI Suggestion:** Transition from manually sourcing R/spider.R to loading the development package using `devtools::load_all()`.

**Identified Problem:** A previously sourced copy of `spider()` remained in the global environment and masked the exported package function. Consequently, the initial package execution test returned a missing package version in the metadata.

**Correction:** Remove the globally sourced function using `rm(list = c("spider"))`, reload the development package, and explicitly execute the exported function using `spider::spider()`.

**Verification:** The function environment was confirmed to be the spider package namespace. The returned metadata correctly reported package version 0.0.1, and the criterion values remained identical to those obtained during preliminary algorithm testing.

### Documentation Assistance

#### README.md

ChatGPT assisted with drafting the package overview, GitHub installation instructions, and reproducible end-to-end example. The initial draft was simplified to more closely reflect the instructor's explicit documentation requirements.

The baseline example has been verified during development. Installation directly from GitHub remains to be formally tested.

#### DESIGN.md

ChatGPT initially generated a detailed explanation of the baseline implementation. Following a review of the instructor's requirement that DESIGN.md be written in the group's own words, the generated explanation was replaced with an outline containing guiding questions.

The outline addresses the algorithm, data structures, invariants, and stopping behavior. The final explanations will be independently written by the group.

#### Function Documentation

ChatGPT assisted with generating roxygen2 documentation for the baseline `spider()` function, including argument descriptions, implementation details, return components, and a reproducible example.

Documentation generation, function export, help-page accessibility, and development package loading were successfully verified.

### Conversation Record

- ChatGPT conversation link or export: [To be added]

## Session 2 — December 2, 2026

### Purpose

- Implement the required S3 methods and model extraction helper.
- Generate documentation and register the S3 methods.
- Manually verify standard searches, early termination, failed evaluations, and single-dimension searches.
- Develop automated tests covering all instructor-required invariants and edge cases.
- Establish automated reproducibility and regression tests.
- Improve graphical customization and test the user-facing methods.

### AI Contributions

ChatGPT assisted with developing `print.spider()`, `summary.spider()`, `plot.spider()`, and `extract_models()`, including their associated roxygen2 documentation.

ChatGPT also assisted with designing automated tests, identifying potential implementation limitations, explaining programming operations, and proposing corrections. The suggested implementations were evaluated through manual execution and automated testing before acceptance.

### Validation and Correction of AI Suggestions

#### Example 4 — Graphical Argument Conflicts

**AI Suggestion:** Implement `plot.spider()` using base R plotting functions with predefined graphical arguments and additional user-supplied arguments passed through `...`.

**Identified Problem:** The original implementation passed predefined arguments directly to the underlying plotting functions. When users supplied arguments with the same names, duplicate arguments were generated.

Testing a custom title in the criterion plot produced a warning indicating that the duplicated `main` argument was disregarded. Testing custom colors in the model counts plot produced an error indicating that the formal argument `col` was matched by multiple actual arguments.

**Correction:** Replace directly supplied graphical defaults with a named list of default arguments. Collect user-supplied arguments through `list(...)`, validate their names, and replace corresponding defaults before calling the underlying plotting function with `do.call()`.

**Verification:** Both previously problematic customization examples executed successfully following the correction. The returned criterion vectors and model count matrices remained identical to their original values. Default plots, early-stopping plots, failed-evaluation plots, and single-dimension plots also continued to execute successfully.

Automated regression tests were added to verify graphical customization and preservation of plotted data.

### Automated Testing Results

Four automated testing scripts were developed and executed using `testthat`:

| Testing Script | Passing Expectations |
|---|---:|
| test-spider-invariants.R | 107 |
| test-spider-reproducibility.R | 27 |
| test-spider-edge-cases.R | 91 |
| test-methods.R | 56 |
| Total | 281 |

The combined test suite completed with zero failures, warnings, or skipped tests.

### Formal Package Validation

ChatGPT assisted with establishing the package validation workflow and interpreting the results of `devtools::check()`.

The package was successfully built and checked under R version 4.5.2 on Windows 11 x64. The formal check returned zero errors, zero warnings, and zero notes.

The package was subsequently installed locally and loaded in a restarted R session. Its package version, title, and exported functions were independently verified.

All validation commands were executed locally by the group, and the reported results were obtained from the actual R console output.

### Documentation Assistance

ChatGPT assisted with generating roxygen2 documentation for the four required methods and helpers. Documentation generation, S3 method registration, function exports, and preliminary execution were verified in the development package.

### Conversation Record

- ChatGPT conversation link or export: [To be added]
