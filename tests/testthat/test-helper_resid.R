test_that("lme Pearson residuals handle homogeneous and heterogeneous variances", {
  skip_if_not_installed("nlme")

  fit_hom <- nlme::lme(
    weight ~ Time + Diet,
    data = ChickWeight,
    random = ~ 1 | Chick
  )

  fit_het <- nlme::lme(
    weight ~ Time + Diet,
    data = ChickWeight,
    random = ~ 1 | Chick,
    weights = nlme::varIdent(form = ~ 1 | Diet)
  )

  fit_pow <- nlme::lme(
    weight ~ Time + Diet,
    data = ChickWeight,
    random = ~ 1 | Chick,
    weights = nlme::varPower()
  )

  expect_equal(
    helper_resid(type = "pearson", model = fit_hom),
    resid(fit_hom, type = "pearson")
  )
  expect_equal(
    helper_resid(type = NA, model = fit_hom),
    resid(fit_hom, type = "pearson")
  )
  expect_equal(
    helper_resid(type = "response", model = fit_hom),
    resid(fit_hom, type = "response")
  )

  expect_equal(
    helper_resid(type = "pearson", model = fit_het),
    resid(fit_het, type = "pearson")
  )
  expect_equal(
    helper_resid(type = NA, model = fit_het),
    resid(fit_het, type = "pearson")
  )
  expect_equal(
    helper_resid(type = "response", model = fit_het),
    resid(fit_het, type = "response")
  )

  expect_equal(
    helper_resid(type = "pearson", model = fit_pow),
    resid(fit_pow, type = "pearson")
  )

  p_panel <- resid_panel(
    fit_het,
    plots = "resid",
    type = "pearson",
    return_plot_list = TRUE
  )[[1]]
  p_panel_default <- resid_panel(
    fit_het,
    plots = "resid",
    return_plot_list = TRUE
  )[[1]]
  p_aux <- resid_auxpanel(
    residuals = resid(fit_het, type = "pearson"),
    predicted = predict(fit_het),
    plots = "resid",
    return_plot_list = TRUE
  )[[1]]

  expect_equal(p_panel$data$Residual, p_aux$data$Residual)
  expect_equal(p_panel_default$data$Residual, p_aux$data$Residual)
})
