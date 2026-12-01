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
