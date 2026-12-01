# The pooled estimate is compared within Monte Carlo error under #98.
# The installed bayesnec predev provides the observed-level assignment.
# Compare exact positions, including a largest-remainder tie and an
# unbalanced allocation, with the same weights and number of aligned draws.
testthat::test_that("mixture assignment matches bayesnec predev", {
  testthat::skip_if_not_installed("bayesnec")
  bayesnec_indices <- getFromNamespace("mixture_draw_indices", "bayesnec")
  for (weights in list(c(44, 44, 44, 44), c(1, 3), c(2, 2, 1))) {
    lengths <- rep(101L, length(weights))
    set.seed(51)
    before <- .Random.seed
    ours <- toxval:::mixture_draw_indices(lengths, weights, 101L)
    testthat::expect_identical(.Random.seed, before)
    theirs <- bayesnec_indices(lengths, weights, 101L)
    testthat::expect_identical(ours, theirs)
    testthat::expect_identical(
      sort(unlist(ours, use.names = FALSE)),
      seq_len(101L)
    )
  }
})
