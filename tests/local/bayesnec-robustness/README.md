# bayesnec robustness check

These scripts fit one example of each model structure that `bayesnec` can build, and of the five structures that CR_workflows fits. They then compare `toxval_predict()` on each fit with `bayesnec`'s own `posterior_epred()`, and run the ECx and NSEC computations on every prediction.

With `resolution = 50`, all 128 predicted objects (33 fits and 95 components) were identical to the corresponding `bayesnec` `posterior_epred()` matrices. `ecx()` and the NSEC computation ran without error on every prediction. Four structures could not be fitted: the zero-truncated count part of `bnec_hurdle()`, `disp(~z)` with a covariate other than `x`, addition of fits with different numbers of draws, and `pull_out()` with two equations.

The scripts assert nothing, and R CMD check does not run them. They print what they find. One test in `tests/local/test-bayesnec-compare.R` uses these saved fits and skips when they are absent.

## Order of the scripts

Each script is run with `Rscript` from the toxval repository root. A fit script skips any fit already saved, so an interrupted run can be resumed.

1. `fit-families.R`, which also saves the data that `fit-ops.R` reads.
2. `fit-allset.R`, the model set that `fit-ops.R` passes to `amend()` and `pull_out()`.
3. `fit-features.R` once for each of the arguments `groups`, `terms`, `families`, `classes` and `thin`.
4. `fit-cr.R` once for each of the arguments `algal_growth`, `fish_larval_survival`, `daphnia_reproduction`, `coral_bleaching` and `bioluminescence_inhibition`.
5. `fit-ops.R`.
6. `compare-fits.R`, which prints the comparison table and saves it as `compare-all.rds` in the fit folder.
7. `check-edges.R`, the checks that the comparison does not make.

The runs in steps 3 and 4 are independent of each other and can be made in parallel. For example:

```bash
Rscript tests/local/bayesnec-robustness/fit-features.R groups
```

## Settings

| variable | default | purpose |
|---|---|---|
| `BAYESNEC_SOURCE` | unset, so the installed `bayesnec` is used | a `bayesnec` source tree, loaded with `pkgload::load_all()` |
| `TOXVAL_ROBUSTNESS_DIR` | `bayesnec-robustness` in `tools::R_user_dir("toxval", "cache")` | where the fits and the comparison table are written |
| `CR_WORKFLOWS` | `../CR_workflows` | the CR_workflows checkout whose datasets `fit-cr.R` refits |

The fits are written outside the repository because they take about 3.3 GB. Inside it, R CMD build would copy them into the package tarball.

## Provenance

The robustness run was made on 2026-10-23 with R 4.6.1, `brms` 2.23.0 and `rstan` 2.32.7, under WSL2. `bayesnec` was `predev` at `116ea91b` (2.1.3.42), exported with `git archive` and loaded through `BAYESNEC_SOURCE`, so nothing was installed. Steps 1 to 5 took about 75 minutes, with the runs of steps 3 and 4 made in parallel.
