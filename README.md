# fmridesign

<!-- badges: start -->
[![R-CMD-check](https://github.com/bbuchsbaum/fmridesign/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/bbuchsbaum/fmridesign/actions/workflows/R-CMD-check.yaml)
[![pkgdown](https://github.com/bbuchsbaum/fmridesign/actions/workflows/pkgdown.yaml/badge.svg)](https://bbuchsbaum.github.io/fmridesign/)
[![Codecov test coverage](https://codecov.io/gh/bbuchsbaum/fmridesign/branch/main/graph/badge.svg)](https://app.codecov.io/gh/bbuchsbaum/fmridesign?branch=main)
<!-- badges: end -->

**fmridesign** constructs and inspects design matrices for fMRI analyses.
It provides a formula interface for event-related designs with flexible
HRF bases (via [fmrihrf](https://bbuchsbaum.github.io/fmrihrf/)),
parametric modulators, and trialwise terms; baseline and nuisance
regressors; contrast helpers; and utilities for naming, validation, and
visualization. Fitting and inference live in companion packages such as
[fmrireg](https://github.com/bbuchsbaum/fmrireg).

[Documentation](https://bbuchsbaum.github.io/fmridesign/) ·
[Introduction](https://bbuchsbaum.github.io/fmridesign/articles/a_01_introduction.html) ·
[Event models](https://bbuchsbaum.github.io/fmridesign/articles/a_04_event_models.html) ·
[Baseline](https://bbuchsbaum.github.io/fmridesign/articles/a_03_baseline_model.html) ·
[Contrasts](https://bbuchsbaum.github.io/fmridesign/articles/a_05_contrasts.html) ·
[Reference](https://bbuchsbaum.github.io/fmridesign/reference/) ·
[Changelog](NEWS.md)

## Installation

```r
# install.packages("remotes")
remotes::install_github("bbuchsbaum/fmridesign")
```

Requires R (>= 4.1.0) and fmrihrf (>= 0.5.0).

## Quick start

Build an event model and a baseline model, then extract their design
matrices. `sampling_frame()`, `hrf()`, and related HRF helpers are
re-exported from fmrihrf.

```r
library(fmridesign)

event_data <- data.frame(
  condition = factor(c("A", "B", "A", "B")),
  onsets = c(1, 10, 20, 80),
  run = c(1, 1, 1, 1)
)

sframe <- sampling_frame(blocklens = 100, TR = 2)

ev_model <- event_model(
  onsets ~ hrf(condition),
  data = event_data,
  block = ~ run,
  sampling_frame = sframe
)

base_model <- baseline_model(
  basis = "bs",
  degree = 3,
  sframe = sframe
)

event_dm <- design_matrix(ev_model)
baseline_dm <- design_matrix(base_model)

# Named A − B contrast over the event conditions
contrast_weights(
  pair_contrast(~ condition == "A", ~ condition == "B", name = "A_vs_B"),
  ev_model
)
```

## Scope

- **Event models** — `event_model()` with `hrf()`, `trialwise()`, and
  `feature()` terms; multi-run `sampling_frame` designs; parametric
  modulators and flexible HRF bases from fmrihrf.
- **Baseline / nuisance** — `baseline_model()` for drift bases
  (`constant`, `poly`, `bs`, `ns`), run intercepts, and per-block
  nuisance matrices.
- **Contrasts** — `pair_contrast()`, `unit_contrast()`,
  `oneway_contrast()`, `poly_contrast()`, `interaction_contrast()`,
  `column_contrast()`, and `contrast_weights()` / `Fcontrasts()`.
- **Inspection** — design-matrix accessors, column maps, estimability
  and collinearity checks, and ggplot2-based plots.

## Related packages

- [fmrihrf](https://bbuchsbaum.github.io/fmrihrf/) — HRF bases and
  event-related regressors
- [fmrireg](https://github.com/bbuchsbaum/fmrireg) — fMRI regression
  analysis and model fitting
- [fmridataset](https://github.com/bbuchsbaum/fmridataset) — spatially
  typed fMRI dataset structures

## Documentation

- Site: https://bbuchsbaum.github.io/fmridesign/
- Articles: https://bbuchsbaum.github.io/fmridesign/articles/
- Coverage: https://app.codecov.io/gh/bbuchsbaum/fmridesign?branch=main

From an installed copy:

```r
vignette("a_01_introduction", package = "fmridesign")
vignette("a_04_event_models", package = "fmridesign")
vignette("a_03_baseline_model", package = "fmridesign")
vignette("a_05_contrasts", package = "fmridesign")
```

## License

MIT
