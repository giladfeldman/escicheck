test_that("scientific E-notation effect sizes are parsed without truncation", {
  res <- check_text("t(98) = 2.48, p = .015, d = 5e-1")
  expect_equal(nrow(res), 1L)
  expect_equal(res$effect_reported_name[1], "d")
  expect_equal(res$effect_reported[1], 0.5, tolerance = 1e-12)
  expect_equal(res$effect_reported_decimals[1], 1L)
  expect_equal(res$status[1], "PASS")

  res_frac <- check_text("t(98) = 2.48, p = .015, d = 1.5e-1")
  expect_equal(res_frac$effect_reported[1], 0.15, tolerance = 1e-12)
  expect_equal(res_frac$effect_reported_decimals[1], 2L)

  res_upper <- check_text("t(98) = 2.48, p = .015, D = 5.0E-1")
  expect_equal(res_upper$effect_reported[1], 0.5, tolerance = 1e-12)
  expect_equal(res_upper$effect_reported_decimals[1], 2L)

  res_neg <- check_text("t(98) = -2.48, p = .015, d = -5e-1")
  expect_equal(res_neg$effect_reported[1], -0.5, tolerance = 1e-12)

  res_plus <- check_text("t(98) = 2.48, p = .015, d = 1.5e+0")
  expect_equal(res_plus$effect_reported[1], 1.5, tolerance = 1e-12)
})

test_that("scientific E-notation works across effect-size families and regression terms", {
  cases <- list(
    list(txt = "t(98) = 2.48, p = .015, Hedges' g = 4.9e-1", name = "g", val = 0.49),
    list(txt = "t(98) = 2.48, p = .015, dz = 2.5e-1", name = "dz", val = 0.25),
    list(txt = "F(1, 98) = 6.15, p = .015, eta2 = 5.9e-2", name = "eta2", val = 0.059),
    list(txt = "F(1, 98) = 6.15, p = .015, partial eta-squared = 5.9e-2", name = "etap2", val = 0.059),
    list(txt = "F(1, 98) = 6.15, p = .015, omega2 = 5.0e-2", name = "omega2", val = 0.05),
    list(txt = "F(1, 98) = 6.15, p = .015, Cohen's f = 2.5e-1", name = "f", val = 0.25),
    list(txt = "F(1, 98) = 6.15, p = .015, f2 = 6.3e-2", name = "f2", val = 0.063),
    list(txt = "F(1, 98) = 6.15, p = .015, R2 = 5.9e-2", name = "R2", val = 0.059),
    list(txt = "chi2(1, N = 100) = 6.15, p = .013, phi = 2.48e-1", name = "phi", val = 0.248),
    list(txt = "chi2(1, N = 100) = 6.15, p = .013, Cramer's V = 2.48e-1", name = "V", val = 0.248),
    list(txt = "chi2(1, N = 100) = 6.15, p = .013, OR = 5e-1", name = "OR", val = 0.5),
    list(txt = "t(98) = 2.48, p = .015, beta = 2.4e-1", name = "beta", val = 0.24)
  )
  for (cs in cases) {
    r <- check_text(cs$txt)
    expect_equal(nrow(r), 1L, info = cs$txt)
    expect_equal(r$effect_reported_name[1], cs$name, info = cs$txt)
    expect_equal(r$effect_reported[1], cs$val, tolerance = 1e-12, info = cs$txt)
  }

  reg <- check_text("b = 5e-3, SE = 2e-3, p = .012")
  expect_equal(nrow(reg), 1L)
  expect_equal(reg$test_type[1], "regression")
  expect_equal(reg$b_coeff[1], 0.005, tolerance = 1e-12)
  expect_equal(reg$SE_coeff[1], 0.002, tolerance = 1e-12)
})

test_that("scientific E-notation CIs are captured across CI patterns", {
  r1 <- check_text("t(98) = 2.48, p = .015, d = 0.50, 95% CI [1e-2, 2e-1]")
  expect_equal(nrow(r1), 1L)
  expect_equal(r1$ciL_reported[1], 0.01, tolerance = 1e-12)
  expect_equal(r1$ciU_reported[1], 0.2, tolerance = 1e-12)
  expect_equal(r1$ciL_reported_decimals[1], 2L)
  expect_equal(r1$ciU_reported_decimals[1], 1L)

  r2 <- check_text("t(98) = 2.48, p = .015, d = 0.50, CI 95% [1.0e-1, 9.0e-1]")
  expect_equal(r2$ciL_reported[1], 0.1, tolerance = 1e-12)
  expect_equal(r2$ciU_reported[1], 0.9, tolerance = 1e-12)

  r3 <- check_text("t(98) = 2.48, p = .015, d = 5e-1 [1e-1, 9e-1]")
  expect_equal(r3$effect_reported[1], 0.5, tolerance = 1e-12)
  expect_equal(r3$ciL_reported[1], 0.1, tolerance = 1e-12)
  expect_equal(r3$ciU_reported[1], 0.9, tolerance = 1e-12)

  r4 <- check_text("t(98) = 2.48, p = .015, d = 5e-1, 95% CI (1e-1; 9e-1)")
  expect_equal(r4$ciL_reported[1], 0.1, tolerance = 1e-12)
  expect_equal(r4$ciU_reported[1], 0.9, tolerance = 1e-12)

  r_bare_d <- check_text("Post-hoc contrast showed d = 5e-1, 95% CI [1e-1, 9e-1].")
  expect_equal(nrow(r_bare_d), 1L)
  expect_equal(r_bare_d$test_type[1], "d_reported_only")
  expect_equal(r_bare_d$effect_reported[1], 0.5, tolerance = 1e-12)
  expect_equal(r_bare_d$ciL_reported[1], 0.1, tolerance = 1e-12)
  expect_equal(r_bare_d$ciU_reported[1], 0.9, tolerance = 1e-12)

  r_hr <- check_text("Cox regression gave HR = 5e-1, 95% CI 1e-1 to 9e-1, p = .02.")
  expect_equal(nrow(r_hr), 1L)
  expect_equal(r_hr$test_type[1], "hazard_ratio")
  expect_equal(r_hr$effect_reported[1], 0.5, tolerance = 1e-12)
  expect_equal(r_hr$ciL_reported[1], 0.1, tolerance = 1e-12)
  expect_equal(r_hr$ciU_reported[1], 0.9, tolerance = 1e-12)

  # Decimal and multi-digit mantissas on pat_CI_medical_range (to, -, en-dash, +exp)
  # and pat_CI_medical_comma must not truncate the upper bound at the mantissa.
  med_cases <- list(
    list(txt = "Cox regression gave HR = 1.5e-1, 95% CI 1.2e-1 to 9.5e-1, p = .02.",
         eff = 0.15, lo = 0.12, hi = 0.95, lo_dec = 2L, hi_dec = 2L),
    list(txt = "Cox regression gave HR = 5e-1, 95% CI 1.0e-1 to 9.0e-1, p = .02.",
         eff = 0.5, lo = 0.1, hi = 0.9, lo_dec = 2L, hi_dec = 2L),
    list(txt = "Cox regression gave HR = 5e-1, 95% CI 1.2e-1-9.5e-1, p = .02.",
         eff = 0.5, lo = 0.12, hi = 0.95, lo_dec = 2L, hi_dec = 2L),
    list(txt = "Cox regression gave HR = 5e-1, 95% CI 1.2e-1\u20139.5e-1, p = .02.",
         eff = 0.5, lo = 0.12, hi = 0.95, lo_dec = 2L, hi_dec = 2L),
    list(txt = "Cox regression gave HR = 5e-1, 95% CI 25e-2 to 75e-2, p = .02.",
         eff = 0.5, lo = 0.25, hi = 0.75, lo_dec = 2L, hi_dec = 2L),
    list(txt = "Cox regression gave HR = 5e-1, 95% CI 1e-1 to 10e-2, p = .02.",
         eff = 0.5, lo = 0.1, hi = 0.1, lo_dec = 1L, hi_dec = 2L),
    list(txt = "Cox regression gave HR = 1.2e+1, 95% CI 1.0e+1 to 1.5e+1, p = .02.",
         eff = 12, lo = 10, hi = 15, lo_dec = 0L, hi_dec = 0L),
    list(txt = "Cox regression gave HR = 5e-1, 95% CI: 1.2e-1, 9.5e-1, p = .02.",
         eff = 0.5, lo = 0.12, hi = 0.95, lo_dec = 2L, hi_dec = 2L)
  )
  for (mc in med_cases) {
    rm <- check_text(mc$txt)
    expect_equal(nrow(rm), 1L, info = mc$txt)
    expect_equal(rm$test_type[1], "hazard_ratio", info = mc$txt)
    expect_equal(rm$effect_reported[1], mc$eff, tolerance = 1e-12, info = mc$txt)
    expect_equal(rm$ciL_reported[1], mc$lo, tolerance = 1e-12, info = mc$txt)
    expect_equal(rm$ciU_reported[1], mc$hi, tolerance = 1e-12, info = mc$txt)
    expect_equal(rm$ciL_reported_decimals[1], mc$lo_dec, info = mc$txt)
    expect_equal(rm$ciU_reported_decimals[1], mc$hi_dec, info = mc$txt)
  }
})

test_that("non-exponent trailing 'e' and estimate-in-CI invariants behave cleanly", {
  # Trailing 'e' not followed by an exponent integer must not alter parsing.
  r_text <- check_text("t(98) = 2.48, p = .015, d = 0.5effect")
  expect_equal(r_text$effect_reported[1], 0.5, tolerance = 1e-12)

  # Estimate outside CI still fires accurately using scientific-notation precision.
  r_out <- check_text("t(98) = 2.48, p = .015, d = 5e-1, 95% CI [1e-2, 2e-1]")
  expect_true(isTRUE(r_out$estimate_outside_ci[1]))
})
