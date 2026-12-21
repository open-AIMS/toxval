<!-- NEWS.md is maintained by https://fledge.cynkra.com, contributors should not edit this file -->

# toxval 2.0.0.9000 (2026-12-21)

- Add realisations, labels and a control position to the plot methods (#130, #170).
- Let users build a prediction from their own realisations (#130, #169).
- Add `nec()` for a single threshold fit (#25, #168).
- Add a `direction` argument to `ecx()`, `nsec()` and `effect_at()` (#130, #167).
- Add `summary()` for a toxval prediction (#130, #166).
- Refit the stored `bayesnec` fits of the bayesnec case study (#158, #164).
- Draw the slope and threshold of a `drc` NEC fit on the log scale (#106, #162).
- Use the `sig_val` recorded on a `bayesnec` fit in `nsec()` (#147, #160).
- Recognise an additive `ogl()` offset under subtraction (#148, #159).
- Add `effect_at()`, the effect at supplied concentrations (#153, #156).
- Add a vignette on writing a `toxval_predict()` method (#79, #154).
- Cite the published Luter et al. (2027) paper in the multivariate brms case study (#151).
- Estimate grouped, joint and hurdle `bayesnec` fits (#124, #149).
- Estimate observed levels and per-group controls (#80, #98, #146).
- Take the asymptote of a zero-inflated fit as the limit of its curve (#141, #145).
- Support `type = "relative"` for a `bnec()` fit on a log or logit link (#138, #142).
- Add `type = "relative_deviation"`; `nsec()` takes several types (#136, #140).
- Compare toxval and `bayesnec` on a hormetic fit in the bayesnec case study (#139, #144).
- Compare the NSEC of the glm case study with ΩAr projected for 2100 under SSP2-4.5 and SSP3-7.0 (#137, #143).
- Censoring and exclusion warnings give the share of realisations affected (#134, #135).
- Simplify the vignette and case-study code (#129, #131).
- Add a key to the estimate marks of `plot()` and `autoplot()` (#132, #133).
- Add `plot()` and `autoplot()` methods for toxval predictions (#95, #127).
- Add `exceedance()` for ECx and NSEC estimates (#41, #126).
- Add `group_contrast()` to compare an ECx or NSEC between groups (#91, #125).
- Add `pool` to `ecx()` and `nsec()` for grouped fits (#96, #123).
- Add an `extrapolate` limit to `ecx()` and `nsec()` (#100, #122).
- Search inline `bayesnec` predictors on the fitted scale (#82, #102, #104, #120).
- Take the NSEC effect at each realisation's own NSEC (#103, #119).
- Add the glm case study (#71, #116).
- Report censored and excluded shares as columns (#94, #118).
- Support relative ECx for `drc` Weibull fits (#115, #117).
- Average ECx and NSEC over a set of `drc` fits (#92, #114).
- Add a `toxval_predict()` method for `glm` fits (#70, #113).
- Accept several types in `ecx()` (#90, #111).
- Default to a `bayesnec` fit's recorded control (#99, #110).
- Estimate the NSEC of `drc` NEC fits (#108).
- Warn once per session about `type = "relative"` (#107).
- Refit the bayesnec case study with `bayesnec` 3.0.0 (#109).
- Add the bayesnec, brms, multivariate brms and drc case studies as pkgdown articles (#97).

# toxval 2.0.0 (2026-10-30)

toxval 2.0.0 restructures the package so that every model class is handled the same way and every metric returns the same shape.
Code written for toxval 1.0.0 needs the changes listed under Breaking changes.

## Breaking changes

- `ecx()` and `nsec()` return a `toxval` tibble rather than a vector with attributes. The per-realisation values that `posterior = TRUE` returned are in a `draws` list column with `draws = TRUE`; `posterior` is defunct.
- Both directions are estimated every time and reported in the `direction` column. `hormesis_def` and `horme` are deprecated and ignored (#20).
- `ecx_val` is deprecated in favour of `proportion`, a proportion rather than a percentage, so an EC10 is `proportion = 0.1` rather than `ecx_val = 10`. Under `type = "direct"` the response value is supplied as `reference` (#3).
- `type = "relative"` now measures from the control to the asymptote of the fitted curve, and warns when supplied. What it measured before is now `type = "range"` (#19).
- The ECx and NSEC references are computed for each realisation from that realisation's own control, so estimates differ from toxval 1.0.0 (#19, #49).
- `nsec_multi()` is defunct. `nsec()` gives one row per response and direction for a multivariate `brms` fit; see `?nsec_multi` for how to convert a call.
- `curveid` and `by_group` are deprecated. Supply `group_var` to get one row per level.
- Arguments after `object` must be named, and a misspelt or unused argument is an error rather than being ignored (#55).
- The default `resolution` is 500 for every model class, so estimates can differ slightly from toxval 1.0.0.
- The intervals of `nsec()` for a `drc` fit come from parametric bootstrap replicates rather than from inverting a confidence band (#43).

## Features

- `ecx()` supports `drc` fits. The realisations of a `drc` fit are parametric bootstrap replicates, so supply `seed` for reproducible results. A parameter that must be positive, such as `e` in `LL.4()`, is drawn on the log scale (#76).
- `bayesnec` is suggested rather than imported. `ecx()` and `nsec()` accept model averages (`bayesmanecfit`) as well as single fits (`bayesnecfit`) when `bayesnec` is installed (#68).
- `nsec()` gains `type`, which names the span that `ecnsec` is a proportion of, and `anchor`, which sets the control of a model-averaged fit.
- New `x_control` argument. The control response is predicted at the lowest concentration in the data by default rather than at the first grid value (#73).
- A warning is given when an interval limit is censored at the highest concentration, or when realisations are excluded from the summary (#24).
- `xform` may be a decreasing function (#69).
- New `toxval_predict()` generic and `new_toxval_pred()` constructor. Support for a new model class is added by writing a `toxval_predict()` method that returns a `toxval_pred`, the object every metric computes on. See `?toxval_predict` and `?new_toxval_pred`.
- New vignettes define the ECx and the NSEC.

# toxval 1.0.0.9000 (2026-07-25)

- Package cleaning

# toxval 1.0.0

* Initial package release.
