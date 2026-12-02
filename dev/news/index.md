# Changelog

## epichains (development version)

### Bug fixes

- Fixed a bug where
  [`simulate_chains()`](https://epiverse-trace.github.io/epichains/dev/reference/simulate_chains.md)
  and
  [`simulate_chain_stats()`](https://epiverse-trace.github.io/epichains/dev/reference/simulate_chain_stats.md)
  would error when `statistic` was not specified, even when it is not
  required (e.g., when `stat_threshold = Inf`). The `statistic` argument
  now correctly defaults to `"size"` when not specified.

## epichains 0.1.1.9000

### Package

- The package now has websites for the [development version on
  GitHub](https://epiverse-trace.github.io/epichains/dev/) and [CRAN
  version](https://epiverse-trace.github.io/epichains/). By
  [@jamesmbaazam](https://github.com/jamesmbaazam) in
  [\#293](https://github.com/epiverse-trace/epichains/issues/293) and
  self-reviewed.
- Fixed an issue where equations in the pkgdown function reference were
  not being rendered.
- The minimum required R version was raised from 3.6.0 to 4.1.0
  ([\#348](https://github.com/epiverse-trace/epichains/issues/348)).

### Documentation

- The README now has badges for CRAN monthly and total downloads as well
  as the package’s Zenodo DOI.
- The theory vignette now has a references section. By
  [@Degoot-AM](https://github.com/Degoot-AM) in
  [\#316](https://github.com/epiverse-trace/epichains/issues/316).
- Added alternative text to images in the README and the
  `projecting_incidence` vignette to improve screen-reader accessibility
  ([\#338](https://github.com/epiverse-trace/epichains/issues/338)).
- The package-level documentation
  ([`?epichains`](https://epiverse-trace.github.io/epichains/dev/reference/epichains-package.md))
  now lists all authors and contributors recorded in `DESCRIPTION` and
  displays the package logo. Two people were previously missing from the
  rendered lists
  ([\#355](https://github.com/epiverse-trace/epichains/issues/355)).
- The `covid19_sa` dataset documentation now includes a source citation,
  licensing information, and details of the data preparation steps. It
  also corrects the documented number of rows, which was previously
  stated as 19 rather than 14
  ([\#339](https://github.com/epiverse-trace/epichains/issues/339)).

### Bug fixes

- A bug was fixed where the validation that an offspring distribution
  returns integers was inverted, so that output mixing integer and
  non-integer values, or containing `NA`, passed the check instead of
  raising an error
  ([\#348](https://github.com/epiverse-trace/epichains/issues/348)).

### Internal changes

- Checking functions previously named `check_*()` have been renamed to
  `assert_*()` to align with naming conventions used in the
  [checkmate](https://mllg.github.io/checkmate/) package.
- The `simulate_*()` functions now ensure integer operations are safely
  maintained in computations to ensure memory and computational
  efficiency.
- Added a CLAUDE.md file to provide workflow instructions and guardrails
  to AI agents
  ([\#347](https://github.com/epiverse-trace/epichains/issues/347)).
- AI assistant files (`CLAUDE.md`, `CLAUDE.local.md`, and `.claude/`)
  are now excluded from the package build
  ([\#352](https://github.com/epiverse-trace/epichains/issues/352)).
- Resolved outstanding linting issues across the package source and
  vignettes to keep the codebase compliant with the project’s
  [lintr](https://lintr.r-lib.org) configuration
  ([\#348](https://github.com/epiverse-trace/epichains/issues/348)).
- Documentation is now generated with
  [roxygen2](https://roxygen2.r-lib.org/) 8.1.0
  ([\#355](https://github.com/epiverse-trace/epichains/issues/355)).
- Tests now use `expect_identical()` instead of
  `expect_true(identical())` for clearer failure messages
  ([\#337](https://github.com/epiverse-trace/epichains/issues/337)).

## epichains 0.1.1

CRAN release: 2024-10-14

This is the first CRAN release of
[epichains](https://github.com/epiverse-trace/epichains).

### Package

- Removed the `as_is = TRUE` setting in vignette YAML headers to avoid
  partial incompatibility with incoming pkgdown versions.

## epichains 0.1.0

We are excited to announce the first minor release of
[epichains](https://github.com/epiverse-trace/epichains).

[epichains](https://github.com/epiverse-trace/epichains) re-implements
[{bpmodels}](https://github.com/epiforecasts/bpmodels/), focusing on a
unified simulation framework using branching processes to simulate
transmission chains data. The framework incorporates susceptible
depletion and pre-existing immunity and provides dedicated data
structures for handling and analysing transmission chains in both
tabular and vector formats. The goal is to provide seamless
interoperability with other packages within the Epiverse-TRACE
Initiative and the broader epidemiological tool ecosystem.

### New Features

#### Documentation

- **Dedicated Website:** Explore all features and documentation on the
  [epichains website](https://epiverse-trace.github.io/epichains/).
- **Help:** Each function comes with extensive documentation. We welcome
  your feedback and suggestions for improvements.
- **Vignettes:** This release comes with five detailed vignettes:
  - **Getting Started:** A quick guide to the key functions.
  - **Modelling Disease Control Interventions:** Learn how to model
    various intervention strategies.
  - **Projecting Infectious Disease Incidence:** A case study on
    projecting COVID-19 incidence.
  - **Literature:** A curation of literature on branching process
    applications in epidemiology.
  - **Theoretical Background:** A deep dive into the theoretical
    background of the functions in the package (Contributor
    documentation).
  - **Design principles**: The design principles of
    [epichains](https://github.com/epiverse-trace/epichains)
    (Contributor documentation).

#### Simulation

- **[`simulate_chains()`](https://epiverse-trace.github.io/epichains/dev/reference/simulate_chains.md)**:
  Simulate independent transmission chains from a specified number of
  initial cases, incorporating susceptible depletion and pre-existing
  immunity.
- **[`simulate_chain_stats()`](https://epiverse-trace.github.io/epichains/dev/reference/simulate_chain_stats.md)**:
  Generate a vector of chain sizes or lengths from a specified number of
  initial cases, incorporating susceptible depletion and pre-existing
  immunity.

#### Inference

- **[`likelihood()`](https://epiverse-trace.github.io/epichains/dev/reference/likelihood.md)**:
  Estimate the (log)likelihood of transmission chain sizes or lengths,
  with support for numeric vectors or `<epichains>` and
  `<epichains_summary>` objects.

#### Transmission Chain Data Manipulation

- **[`summary()`](https://rdrr.io/r/base/summary.html)**: Extract
  vectors of chain sizes or lengths from `<epichains>` objects.
- **[`aggregate()`](https://rdrr.io/r/stats/aggregate.html)**: Generate
  case time series by aggregating by generation or time of infection.
- **[`plot()`](https://rdrr.io/r/graphics/plot.default.html)**:
  Visualize individual transmission chains filtered by their id.
