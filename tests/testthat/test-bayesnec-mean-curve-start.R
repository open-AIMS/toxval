test_that("composed plate mean curves censor crossings below their common start", {
  for (case in list(
    list(fit = bayesnec_group_plates, lower = 5L),
    list(fit = bayesnec_joint_plates, lower = 1L)
  )) {
    result <- suppressWarnings(nsec(
      case$fit,
      pool = "mean_curve",
      x_control = "own",
      resolution = 30,
      draws = TRUE
    ))
    values <- result$draws[[which(result$direction == "decreasing")]]$value.draw
    expect_identical(sum(values == -Inf), case$lower)
    expect_false(any(values == Inf))
  }
})

test_that("a mean-curve NSEC placed at its control has zero effect", {
  for (case in list(
    list(fit = bayesnec_ogl_identity, draw = 3L),
    list(fit = bayesnec_ogl_logit, draw = 48L)
  )) {
    pred <- toxval_predict(case$fit, resolution = 30)
    for (object in list(case$fit, pred)) {
      args <- list(object, pool = "mean_curve", draws = TRUE)
      if (!inherits(object, "toxval_pred")) {
        args$resolution <- 30
      }
      result <- suppressWarnings(do.call(nsec, args))
      row <- which(result$direction == "decreasing")
      draws <- result$draws[[row]]
      expect_identical(draws$ecnsec.draw[case$draw], 0)
      expect_true(is.finite(draws$value.draw[case$draw]))
      expect_equal(draws$value.draw[case$draw], min(draws$value.draw))
    }
  }
})
