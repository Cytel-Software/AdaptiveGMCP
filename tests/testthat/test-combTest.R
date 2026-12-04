testthat::test_that("comb.test defaults to Formula 2 and preserves its outputs", {
  lCases <- list(
    one_correlated_group = list(
      p = c(0.12, 0.35),
      w = c(0.4, 0.6),
      cr = matrix(c(1, 0.3, 0.3, 1), nrow = 2)
    ),
    two_correlated_groups = list(
      p = c(0.04, 0.20, 0.08, 0.32),
      w = c(0.1, 0.2, 0.3, 0.4),
      cr = matrix(
        c(
          1, 0.5, NA, NA,
          0.5, 1, NA, NA,
          NA, NA, 1, 0.5,
          NA, NA, 0.5, 1
        ),
        nrow = 4,
        byrow = TRUE
      )
    ),
    correlated_group_and_singleton = list(
      p = c(0.08, 0.20, 0.40),
      w = c(0.2, 0.3, 0.5),
      cr = matrix(
        c(
          1, 0.4, NA,
          0.4, 1, NA,
          NA, NA, 1
        ),
        nrow = 3,
        byrow = TRUE
      )
    ),
    all_singletons = list(
      p = c(0.10, 0.15, 0.40),
      w = c(0.2, 0.3, 0.5),
      cr = matrix(
        c(
          1, NA, NA,
          NA, 1, NA,
          NA, NA, 1
        ),
        nrow = 3,
        byrow = TRUE
      )
    ),
    one_hypothesis = list(
      p = c(0.12),
      w = c(0.4),
      cr = matrix(1, nrow = 1)
    ),
    correlated_group_lost_weight = list(
      p = c(0.12, 0.18),
      w = c(0.3, 0.4),
      cr = matrix(c(1, 0.5, 0.5, 1), nrow = 2)
    )
  )

  lExpected <- list(
    one_correlated_group = list(
      AdjPvalue = 0.260053445385311,
      adjMethod = "Parametric"
    ),
    two_correlated_groups = list(
      AdjPvalue = 0.225476795671533,
      adjMethod = "Mixed"
    ),
    correlated_group_and_singleton = list(
      AdjPvalue = 0.348649933101147,
      adjMethod = "Mixed"
    ),
    all_singletons = list(
      AdjPvalue = 0.5,
      adjMethod = "Bonferroni"
    ),
    one_hypothesis = list(
      AdjPvalue = 0.3,
      adjMethod = "NA"
    ),
    correlated_group_lost_weight = list(
      AdjPvalue = 0.32676994945765,
      adjMethod = "Parametric"
    )
  )

  lActualDefault <- vector("list", length(lCases))
  lActualFormula2 <- vector("list", length(lCases))
  names(lActualDefault) <- names(lCases)
  names(lActualFormula2) <- names(lCases)

  for (iCase in seq_along(lCases)) {
    lCase <- lCases[[iCase]]
    mvtnorm_algo <- chooseMVTAlgo(length(lCase$p))

    lActualDefault[[iCase]] <- comb.test(
      p = lCase$p,
      cr = lCase$cr,
      w = lCase$w,
      mvtnorm_algo = mvtnorm_algo
    )
    lActualFormula2[[iCase]] <- comb.test(
      p = lCase$p,
      cr = lCase$cr,
      w = lCase$w,
      mvtnorm_algo = mvtnorm_algo,
      nFormula = 2
    )
  }

  testthat::expect_equal(lActualDefault, lExpected)
  testthat::expect_equal(lActualFormula2, lExpected)
  testthat::expect_equal(lActualDefault, lActualFormula2)
})

testthat::test_that("comb.test rejects invalid formula selectors", {
  lInvalidFormula <- list(0, 3, 1.5, NA_real_, c(1, 2), "1", TRUE, 1 + 0i)
  p <- c(0.12, 0.35)
  cr <- matrix(c(1, 0.3, 0.3, 1), nrow = 2)
  w <- c(0.4, 0.6)
  mvtnorm_algo <- chooseMVTAlgo(length(p))

  for (nFormula in lInvalidFormula) {
    testthat::expect_error(
      comb.test(p, cr, w, mvtnorm_algo, nFormula = nFormula),
      "nFormula must be 1 \\(Formula 1\\) or 2 \\(Formula 2\\)"
    )
  }
})
