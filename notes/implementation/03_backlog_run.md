# The backlog run into `predev`

Written 2026-11-27, revised 2026-12-14 and 2026-12-17, and brought up to date
2026-12-21. This file sets which open issues of
`open-AIMS/toxval` are worked on, in what order, and how each fix is merged into
`predev`. That work is called the run below. The rulings it relies on are T43 to
T46 in `02_decisions.md`, and T47 to T53 there record rulings made during the
run. `01_work_queue.md`, the queue of tiers written before the refactor, is kept
as a record and no longer sets the order of work.

## Summary

On 2026-12-14 all 21 issues with which the run began are fixed in `predev`, by
18 pull requests; the last, #79, merged as #154. Eleven issues opened during the
run were also fixed in `predev`, the last of them #153 as #156, and six pull
requests made changes for which no issue was opened. On 2026-12-15 the
remaining items merged: #148 as #159, #147 as #160, item 23 as #161 and #106 as
#162, after #157 had recorded the rule for merging them. #158 merged as #164 on
2026-12-17. After RF's review, items 25 to 29 merged on 2026-12-18 and
2026-12-19: item 27 as #166, item 25 as #167, item 26 as #168, item 29 as #169
and item 28 as #170. Item 30 merged as #172 on 2026-12-21, and #25 was closed.
Item 31 merged as #177 on the same day, and #130 was closed. In all, 54 pull
requests have been merged into `predev` since 2026-11-27. Every item of the
queue is now merged, and `predev` waits for RF's review before it is merged
into `main`.

Six issues opened since 2026-11-23 were still open on 2026-12-14. Four of them
join the queue: #153 as item 20, because msPAF now waits for it, then #148 as
item 21, #147 as item 22 and #106 as item 24, after RF accepted its first option
on 2026-12-14. Item 23, which has no issue, removes three exemptions from the
local comparison with `bayesnec`, because `bayesnec` has corrected the
differences they allowed for. #130 awaits RF (2026-12-05) and is not scheduled.
#121 was resolved by #120 and #128 and was closed on 2026-12-14. #158, opened
on 2026-12-14 after this file was revised, concerned the stored `bayesnec`
model set of the case study. RF accepted a refit that reproduced its posterior,
model weights and realisations, and #164 fixed it on 2026-12-17.

Items 20 to 24 had merged by 2026-12-15. On 2026-12-17 RF added two issues to
the run as items 25 to 31: #130, of which RF accepted items 1, 2, 3 and 5, and
#25, the NEC and the model-averaged N(S)EC. Each of these items adds an
exported function or argument, so each waits for RF's review before it merges.
Item 30 merged as #172 on 2026-12-21. Item 31, which waited for it because both
edit the `bayesnec` case study, merged as #177 on the same day.
#171, opened on 2026-12-19, was not in the queue. #174 fixed it by setting the
version of `predev` to 2.0.0.9000, and merged on 2026-12-21.
None of the open issues is a phase of the refactor set out in
[REFACTOR-human.md](https://github.com/open-AIMS/toxval/blob/0dc5789f3d9da58ce0c4ff5c24505dd67e87c2f7/REFACTOR-human.md):
phases 2 to 5 and 7 merged in #59 as toxval 2.0.0, #97 added the case studies as
pkgdown articles, and only phase 6, the CRAN release (#45), remains. The three
statements in `CLAUDE.md` §2 that this file listed for correction on 2026-11-27
were corrected by #152.

## Procedure for each item

Each fix is merged first into `predev`, a branch of `open-AIMS/toxval` that
collects the fixes until RF has reviewed them together. Each item is fixed on
its own branch, `issue-<n>-<slug>`, cut from the tip of `predev`. A Codex
session implements the fix and its tests in a separate checkout of the
repository (a git worktree). A second session, which has not seen the
instructions given to the first, then reviews the changes, and its findings are
addressed before the pull request opens. The pull request runs from
`beckyfisher/toxval` into `predev`, and R CMD check and the pkgdown build run on
it. It then waits for RF's review before it is merged, unless RF has cleared
the item to be merged once those checks and the independent review have passed
(RF, 2026-12-14). RF reviews a change before it is merged where it alters an
existing default or exported argument, changes values that users already get,
or is large, because a fault found only when `predev` is reviewed as a whole
would leave more to correct. RF cleared items 21 to 24 on 2026-12-14, each on
the condition stated with it under the order and scope of the remaining items.
An item that fails its condition waits for RF's review.

Until 2026-12-17 only one R process ran on the local machine at a time. RF
then allowed two items to run R at once where the machine has the capacity
(2026-12-17). Before a second session that runs R is started, the available
memory and the load are checked; on 2026-12-17 the machine had 26 GB available
and a load of 3 on 22 cores, and the test suite of one session used about
3.5 GB. Each session runs at most one R process itself.

An issue is closed when the pull request that fixes it merges into `predev`,
with a comment naming the pull request (RF, 2026-11-27). GitHub closes an issue
automatically only on a merge into `main`, so this is done by hand. The issues
of the run are in the milestone "Backlog run into predev". An open issue there
is still to be done, and a closed one is fixed in `predev` and awaits RF's full
review of `predev` before `predev` is merged into `main`. The pull request that
merges `predev` into `main` lists them, so an issue fixed in `predev` is added to
the milestone when it is closed if it is not already there.

An item is stopped, with the reason recorded on its issue or pull request, where
the fix needs a ruling this file does not give, a dependency RF has not
approved, or a change to `bayesnec`. A new issue is filed only with RF's
go-ahead.

## Agreement with `bayesnec`

`toxval` on `predev` is compared with `bayesnec` on its own `predev` branch,
not with its CRAN release (T46). The comparison is required only for a change to
a value that `ecx()` or `nsec()` returns, as `CLAUDE.md` §2 sets out, and its
result is recorded on a `bayesnec` issue. On 2026-12-14 `bayesnec` `predev` is
3.0.0 at `061c7b77`, and CI installs `bayesnec` from that branch.

`bayesnec` #602, #604 and #605, which items 16 to 18 waited for, merged into
`bayesnec` `predev` on 2026-11-28. Three later changes there concern the
remaining items:

- `bayesnec` #635 (2026-12-07) makes `bayesnec::nsec()` use the `sig_val`
  recorded on a fit when the call gives none. Item 22 (#147) makes `toxval`
  follow it.
- `bayesnec` #639 (2026-12-08, for `bayesnec` #628) takes the relative ECx of
  a zero-inflated fit towards the limit of its curve, as `toxval` has done
  since #145 and #149. `bayesnec` #654 (2026-12-10, for `bayesnec` #651 and
  #652) uses the plate bounds shared by every level of a pooled estimate.
  Together they remove the three differences recorded on #124, and item 23
  removes the exemptions the local comparison grants for them.
- The comparison made for `bayesnec` #639 found a `toxval` defect, #148, which
  is item 21.

`bayesnec` #617, still open, would combine joint refits of the same grouped
data into a model set. `toxval` would then need to accept such a set. An issue
for that is to be proposed to RF when #617 merges into `bayesnec` `predev`.

## The queue

The items are done one after another, in the order below, because most of them
edit `R/ecx.R`, `R/compute.R`, `R/nsec.R`, `R/summarise.R` or the
`toxval_predict()` methods. Two are in progress at once only where they edit
different parts of the code, and only where the machine has the capacity for
both to run R. The
"After" column names the items that must be merged first. The "State" column
gives the pull request that merged each finished item into `predev`.

| Item | Issue | What changes for a user | After | State |
|---|---|---|---|---|
| 0 | none | `predev` receives #88 and #89, which merged into `phase-2` after `phase-2` had merged into `main`; this file and T43 to T46 are added | | merged, #105 |
| 1 | #93 | `type = "relative"` warns of its change of meaning once per session, not on every call (T43) | | merged, #107 |
| 2 | #72 | `nsec()` accepts a `drc` NEC fit such as `NEC.3()` and finds its NSEC on the curve, as it does for a `bnec()` NEC fit | | merged, #108 |
| 3 | #90 | `ecx(fit, type = c("absolute", "relative"))` returns the rows of both types, computed from one set of realisations | 1 | merged, #111 |
| 4 | #94 | each result gains `censored` and `excluded` columns, and a declining curve under `relative` no longer warns about its increasing direction (T44) | | merged, #118 |
| 5 | #99 | a `bnec()` fit that recorded `x_control` when it was fitted uses that concentration as its default control | | merged, #110 |
| 6 | #100 | `ecx()` and `nsec()` take `extrapolate`, which allows an estimate beyond the tested range without changing the grid inside it, as in `bayesnec` | 5 | merged, #122 |
| 7 | #96 | `pool` combines the groups of a grouped fit into one estimate, by one of three methods (T49) | 4 | merged, #123 |
| 8 | #98, #80 | a group-level term such as `(1 \| plate)`, on plates tested across the whole concentration series, gives each plate its own control, and the plates are pooled; a group with no data at a shared control concentration warns (T53) | 5, 7 | merged, #146 |
| 9 | #91 | `group_contrast()` gives the ratio and the difference of an ECx between two curves of a grouped fit, as `drc::EDcomp()` does | 4 | merged, #125 |
| 10 | #70 | `ecx()` and `nsec()` accept a `glm()` fit; `MASS` and `mgcv` join Suggests for its tests | | merged, #113 |
| 11 | #71 | the glm case study, which reproduces an NSEC from Noonan et al. (2025), is added as a pkgdown article | 10 | merged, #116 |
| 12 | #95 | `plot()` and `autoplot()` draw a fitted curve with its estimates marked (T45), and the case studies use them | | merged, #127 |
| 13 | #92 | a set of `drc` fits of different equations to the same data gives a model-averaged ECx and NSEC, as `drc::maED()` gives the ECx | | merged, #114 |
| 14 | #41 | `exceedance()` gives the probability that an estimate exceeds a threshold concentration, as in `bayesnec` | | merged, #126 |
| 15 | #79 | a vignette sets out how another package adds a `toxval_predict()` method, for developers and against the current `new_toxval_pred()`; `pool` accepts any class whose prediction supplies `meta$group_counts` | | merged, #154 |
| 16 | #82, #102 | the local comparison test calls `bayesnec::ecx()` with `x_scale = "fitted"` for the estimate on the fitted scale | `bayesnec` #602 | merged, #120 |
| 17 | #103 | `ecnsec.draw`, the effect at an NSEC realisation, is 0 where that realisation's NSEC is at the control concentration, and keeps its formula value elsewhere (T47) | `bayesnec` #605 | merged, #119 |
| 18 | #104 | the ECx and NSEC of a `bnec()` fit to `crf(log(x), ...)` are searched for on a grid evenly spaced on the log scale, as in `bayesnec` (T48) | `bayesnec` #604 | merged, #120 |
| 19 | #67 | comments and help pages stop citing the refactor documents and decision numbers, and the five plan documents are removed | | merged, #150 |
| 20 | #153 | a new function gives the effect at concentrations the user supplies, as a proportion of the span named by `type`, for every class `ecx()` accepts and on the same realisations | 15 | merged, #156 |
| 21 | #148 | `ecx(type = "relative")` gives an estimate, in place of `NA`, for the `ecxlin` equation of a `bnec()` fit with an `ogl()` term | 20 | merged, #159 |
| 22 | #147 | `nsec()` on a `bayesnec` fit uses the `sig_val` recorded when the fit was made, as `bayesnec::nsec()` does; 0.01 stays the default for a fit with no record and for other classes, and a value given in the call overrides both | 15, 21 | merged, #160 |
| 23 | none | nothing in the package; the local comparison of grouped, joint and hurdle `bayesnec` fits applies one tolerance to every setting, including the three it now exempts | | merged, #161 |
| 24 | #106 | the bootstrap of a `drc` NEC fit draws `b` and `e` on the log scale, so that every realisation is an NEC curve with a finite control | 20 | merged, #162 |
| 25 | #130 | `ecx()`, `nsec()` and `effect_at()` take `direction = "decreasing"` or `"increasing"` to return one direction; the default returns both, as before | | merged, #167 |
| 26 | #25 | `nec()` gives the NEC of a single `brms`, `drc` NEC or `bayesnec` threshold fit, and `toxval_predict()` fills the threshold slot of the prediction | | merged, #168 |
| 27 | #130 | `summary()` of a prediction gives quantiles of its curves at each concentration, one row per concentration and curve | | merged, #166 |
| 28 | #130 | `plot()` and `autoplot()` of a prediction can draw chosen realisations, a zero control at a chosen position on a log axis, and labels on the NSEC references | | merged, #170 |
| 29 | #130 | `new_toxval_pred()` works out the fields that follow from the grid and the curves, and becomes a function for users | | merged, #169 |
| 30 | #25 | `nec()` on a `bayesnec` model set or a set of `drc` fits gives the model-averaged N(S)EC, under `anchor = "component"` only; the `bayesnec` case study compares the two N(S)ECs | 26 | merged, #172 |
| 31 | #130 | the vignettes and case studies use items 25 and 27 to 29 in place of their own helpers | 25, 27–29 | merged, #177 |

## Work added during the run

The issues and pull requests below were not in the queue on 2026-11-27. Each was
taken up during the run and is merged into `predev`.

| Issue | What changes for a user | Pull request |
|---|---|---|
| none | the `bayesnec` case study is refitted with `bayesnec` 3.0.0, whose sampling checks the stored fit failed | #109 |
| none | this file records that each issue is closed by hand when its fix merges into `predev` | #112 |
| #115 | `type = "relative"` is accepted for a `drc` Weibull fit, whose asymptote is taken from its `c` and `d` parameters | #117 |
| none | the local comparison checks that `toxval` and `bayesnec` apply `xform` to the recorded concentration of a `crf(log(x))` fit | #128 |
| #129 | the vignettes and case studies are written with fewer custom functions, under T50 | #131 |
| #132 | `plot()` and `autoplot()` draw a key to the estimate marks, and `toxval_plot_colours()` becomes internal (T51) | #133 |
| #134 | the censoring and exclusion warnings give the share of realisations affected | #135 |
| #136 | `type = "relative_deviation"` measures the span from the control in both directions, and `nsec()` accepts several types (T52) | #140 |
| #137 | the glm case study compares its NSEC with the aragonite saturation states projected for 2100 under SSP2-4.5 and SSP3-7.0 | #143 |
| #138 | `type = "relative"` is accepted for a `bnec()` fit on a log or logit link | #142 |
| #139 | the `bayesnec` case study compares the two packages on a hormetic fit | #144 |
| #141 | the asymptote of a zero-inflated `bnec()` fit is the limit of its expected-response curve | #145 |
| #124 | `toxval_predict()`, `ecx()` and `nsec()` accept `bnec_group()`, `bnec_joint()` and `bnec_hurdle()` fits | #149 |
| none | the multivariate `brms` case study cites the published Luter et al. (2027) paper | #151 |
| none | `CLAUDE.md` §2 describes the model classes now supported | #152 |
| none | this file states when a pull request into `predev` waits for RF's review | #157 |
| #171 | `predev` declares version 2.0.0.9000, so a package that needs `predev` can require a version above the 2.0.0 released on `main` | #174 |

#124 was fixed in `predev` without being placed in the milestone, and was added
to it on 2026-12-14.

## Order and scope of the remaining items

Item 15 was held from 2026-12-05 until RF ruled on 2026-12-14 that the vignette
is written now, for developers of other packages, against the current
`new_toxval_pred()`, and does not wait for #130. Its independent review found
that `pool_group_counts()` in `R/pool.R` refused `pool` for any class not named
in the package, even where the prediction supplies `meta$group_counts`. The fix
is on the same call path as the vignette's worked example, so it was made and
tested in the same pull request, #154, which merged on 2026-12-14.

Item 20 is first among the items not yet started because msPAF, which is
developed against `toxval` `predev`, needs it (RF, 2026-12-14). msPAF calls
`ecx()` with `proportion`, `type = "absolute"` or `"range"`, `prob_vals`,
`draws = TRUE` and options such as `x_range` passed through `...`, keeps the
decreasing rows, and reads the `censored` column and the realisations in
`draws`. Under msPAF #18 (RF, 2026-12-07) it takes its hazard concentrations for
every concentration–response class from `ecx()`. The new function gives the
other direction, from concentration to proportion, which msPAF now computes with
its own code for `bayesnec` fits only. msPAF's `DESCRIPTION` names
`open-AIMS/toxval`, which installs `main`, so until `predev` merges into `main` a
user of msPAF installs `toxval` `predev` by hand to use the function. The item is likely to edit a new R file
for the exported function; `R/compute.R`, whose `reference_span()` and
`ecnsec_value()` already compute a span and an effect for each realisation;
`R/summarise.R` and `R/toxval-tbl.R` for the result; `R/validate.R` and
`R/toxval-params.R` for its arguments; the reference section of
`_pkgdown.yml`; `NAMESPACE`, `man/` and a new test file. It also edits the
`toxval_predict()` methods in `R/toxval-predict.R`,
`R/toxval-predict-bayesnec.R`, `R/toxval-predict-bayesnec-classes.R` and
`R/toxval-predict-drc-set.R` if it predicts at the supplied concentrations by a
new internal route rather than through the grid.

Item 20 shares no function with item 15. Its implementation began on 2026-12-14,
once item 15 had finished its local R runs, from `predev` at `fb4e00c`. The
function returns both directions, as `ecx()` and `nsec()` do. RF ruled on
2026-12-14 that the `direction` argument proposed as item 3 of #130 is decided
with the rest of #130; if it is accepted, one pull request adds it to `ecx()`,
`nsec()` and the new function together. One point of content links items 15
and 20. Item 15's vignette sets out what a `toxval_predict()`
method must provide. If item 20 asks more of a method, for example a prediction
at concentrations off the grid, the vignette is updated in item 20's pull
request, so that a method written from it also supports the new function. The
function's name is chosen by the implementer and recorded in the pull request,
as #153 asks. It changes no value that `ecx()` or `nsec()` returns, so no
comparison with `bayesnec` is needed. Its tests require that the effect at the
concentration `ecx()` returns for a proportion equals that proportion in each
realisation.

Items 21, 22 and 24 are done after item 20, because each edits the internals
item 20 is likely to edit: item 21 the asymptote of a `bnec()` fit in
`R/toxval-predict-bayesnec.R`, item 22 the same file and `R/nsec.R`, and item 24
the bootstrap in `R/toxval-predict.R`. Done in that order, each later item
changes the new function through the code they share, and its tests check the
new function as well as `ecx()` and `nsec()`.

Item 21 changes `bnec_ogl_kind()` in `R/toxval-predict-bayesnec.R`. On
`predev` that function strips only leading additions before it looks for
`ogl`, so it does not recognise `ogl + top - exp(slope) * x`, whose outermost
operation is a subtraction. The `neclin` equation, whose formula also ends in a
subtracted term, is checked as well. The result is compared with `bayesnec`
`predev` on the `bayesnec_ogl_manec` fixture, whose model average takes 29 of
its 50 draws from `ecxlin`. The item is merged after CI and the independent
review if it changes no value that is finite on `predev`.

Item 22 follows items 15 and 21. It edits `R/toxval-predict-bayesnec.R`, as item
21 does, and it may add the recorded value to the `meta` of a `toxval_pred`,
whose fields the vignette of item 15 lists. #147 names `bayesnecfit` and
`bayesmanecfit` only, because it was filed before #149 added the grouped, joint
and hurdle classes. `bayesnec` #635 uses the record for those classes as well,
so item 22 covers all five. `exceedance()` and `group_contrast()`, which compute
an NSEC through `nsec()`, take the same default. The statements that `sig_val`
is 0.01 by default, in `?nsec` and in the `nsec-definition` vignette, are
qualified for a `bayesnec` fit. The item makes `toxval` follow a rule RF has
reviewed in `bayesnec`, so it is merged after CI and the independent review if
four conditions hold. Under default arguments, `nsec()`, `exceedance()` and
`group_contrast()` agree draw by draw with `bayesnec` `predev` on fits recorded
with a `sig_val` other than 0.01, for all five classes. Their results are
unchanged for a fit with no record or one recorded at 0.01, and for `drc`, `glm`
and `brms` fits. A value given in the call overrides the record. Any field the
item adds to the `meta` of a `toxval_pred` is optional, so a method written from
the vignette of item 15 needs no change.

Item 23 has no issue. The local comparison of the grouped, joint and hurdle
classes, `tests/local/test-bayesnec-classes.R`, exempts three settings from its
tolerance through the argument `known_difference`. These are `pool =
"mean_curve"` under `x_control = "own"` (`bayesnec` #651), the relative ECx of a
joint zero-inflated Poisson level (`bayesnec` #628), and the ECx of a group
level pooled from observed plates (`bayesnec` #652). `bayesnec` `predev` now
follows the same rule as `toxval` in all three. The item removes the
exemptions, runs the file against `bayesnec` `predev`, and records the result on
#124. If a setting still differs, the item is stopped and the difference is
recorded there. It edits no file of another item and can be done whenever no
other item is running R. It changes tests only, so it is merged after CI and the
independent review.

RF accepted option 1 of #106 on 2026-12-14, and item 24 implements it. It edits
`drc_log_classes` and `drc_positive_parms()` in `R/toxval-predict.R` and
changes the NSEC and ECx of every `drc` NEC fit. Those fits appear only in
`tests/testthat/test-nsec.R`, `tests/testthat/test-toxval-predict.R` and one
sentence of the `drc` case study, so no article value changes. A `drc` fit needs
no comparison with `bayesnec`. The item is merged after CI and the independent
review if no realisation of the `NEC.4()` fit to `drc::ryegrass` has a
non-finite control, the ECx and NSEC of the `NEC.3()` fit to `nec_data` change
by less than one grid step, and no value of a fit to another `drc` equation
changes.

RF added items 25 to 31 on 2026-12-17. Items 25, 27, 28 and 29 implement
items 3, 1, 5 and 2 of #130, which RF accepted on 2026-12-17, with the
signatures its implementation detail proposes. Item 4 of #130, a function that
writes an estimate and its interval as text, and the `insight` package it
considered, were not accepted. Accepting item 2 makes `new_toxval_pred()` a
function for users as well as for the developers of other packages. Item 25
adds `direction` to `ecx()`, `nsec()` and `effect_at()` in one pull request, as
RF decided on 2026-12-14. Items 25 and 27 to 29 change no vignette beyond the
help pages, so that each pull request shows one addition. Item 31 then replaces
the helpers and filters in the vignettes and case studies that they make
unnecessary, and comes last because it edits the same documents as item 30.

Items 26 and 30 implement #25. Item 26 adds `nec()` for a single fit under the
two rules RF set on 2026-12-14: a threshold is a parameter named `nec`, or `e`
of a `drc` fit of `NEC.2()`, `NEC.3()` or `NEC.4()`, and it is used as the NEC
of a realisation only where that realisation's curve stays at its control value
up to it; otherwise the realisation's NSEC is used. Item 30 combines these
realisations across a model set into the N(S)EC. RF decided on 2026-12-17 that
it is computed under `anchor = "component"` only, and that `anchor = "model"` is
refused. During her review of item 26, RF changed two of its rules: a threshold
above the grid is censored only where the realisation's curve is flat up to it,
and `metric` is set by the included realisations. #172 applies the same rules
to a model set. Items 25 and 26 edit different parts of the code and are implemented at the same
time.

## Issues not in this run

- #121 asked for the local comparison of a `crf(log(x))` fit to compare
  recorded-scale estimates without `exp()`, and under a matching `xform`. #120
  made the first change and #128 the second, so it was closed on 2026-12-14 and
  added to the milestone.
- #40 asks for the grid to be replaced by root-finding. Items 6 and 18, which
  it waited for, have merged. It is still left, because root-finding would
  change every value `ecx()` and `nsec()` return, and `bayesnec`, which uses the
  same grid, would have to change with it under T42 and T46.
- For #17 (the NOEC) and #63 (further ECx definitions), a definition is to be
  agreed before code is written. #136 took
  up the first option of #63 as `type = "relative_deviation"`; its other options
  (added risk, a standard-deviation span, a `drc` type and `anchor`) remain
  open.
- #21 stays open for the model classes that follow glm, such as `gam` and
  `glmer`; the glm part was done by #113 (#70).
- #22 asks whether toxval should fit models, which is not planned at this stage
  (RF, 2026-10-19).
- #45 was written on the assumption that `bayesnec` would import `toxval`,
  which T35 ruled out. It is to be rescoped as the CRAN release of phase 6,
  which follows the merge of `predev` into `main`.
- #175, opened on 2026-12-21, asks for `nec()` to accept grouped, joint and
  hurdle `bayesnec` fits, which #172 left refused. It waits for RF's ruling on
  how the two components of a hurdle fit are combined.
