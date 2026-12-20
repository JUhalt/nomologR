# A partial guidance list is completed from nomo_defaults() by every function
# that takes `guidance` (helppages-1).

test_that("a guidance list is completed from the defaults, and a complete one is kept", {
  complete <- nomologR:::nomo_guidance_complete
  defaults <- nomo_defaults()

  # A complete list is returned as given, in its own order.
  expect_identical(complete(defaults), defaults)
  reordered <- rev(defaults)
  expect_identical(complete(reordered), reordered)

  # A list holding only the settings to change gets the defaults for the rest,
  # in their order, as nomo_efa() had done alone.
  stricter <- defaults
  stricter$efa_loading_reference <- 0.60
  expect_identical(complete(list(efa_loading_reference = 0.60)), stricter)
  expect_identical(complete(list()), defaults)

  # A setting held as NULL is read as absent.
  expect_identical(complete(list(item_total_reference = NULL)), defaults)
  expect_identical(complete(c(defaults[-1L], list(profile = NULL)))$profile, "teaching")

  # fit_reference is completed the same way.
  loose <- complete(list(fit_reference = list(cfi = 0.90)))
  expect_identical(loose$fit_reference,
                   list(cfi = 0.90, tli = 0.95, rmsea = 0.06, srmr = 0.08))
  expect_identical(loose$cfa_loading_reference, 0.50)

  # A value that is not a list is left for the caller's own check.
  expect_identical(complete(1), 1)
  expect_null(complete(NULL))
})


test_that("a name that is not a setting is refused, so a typo never changes nothing", {
  complete <- nomologR:::nomo_guidance_complete
  expect_error(
    complete(list(efa_loading_referance = 0.60)),
    paste("`guidance` has an unknown setting: efa_loading_referance. The settings",
          "are the names of `nomo_defaults()`."),
    fixed = TRUE
  )
  expect_error(complete(list(a = 1, b = 2)), "`guidance` has unknown settings: a, b.",
               fixed = TRUE)
  expect_error(
    complete(list(fit_reference = list(cfi = 0.90, gfi = 0.90))),
    "`guidance$fit_reference` has an unknown index: gfi. The indices are cfi, tli, rmsea, and srmr.",
    fixed = TRUE
  )
  expect_error(complete(list(0.60)),
               "Every entry of `guidance` must be named, as in `nomo_defaults()`.", fixed = TRUE)
  expect_error(complete(list(efa_loading_reference = 0.60, 0.30)),
               "Every entry of `guidance` must be named", fixed = TRUE)

  # The exported functions refuse it before anything is fitted.
  expect_error(nomo_screen(nomo_demo_continuous, guidance = list(item_total_ref = 0.2)),
               "unknown setting: item_total_ref", fixed = TRUE)
  expect_error(nomo_cfa("A =~ a1 + a2 + a3", nomo_demo_continuous,
                        guidance = list(fit_reference = list(rmsea_ref = 0.08))),
               "unknown index: rmsea_ref", fixed = TRUE)
})


test_that("nomo_screen() keeps its flags with a partial guidance list (helppages-1)", {
  dat <- nomo_demo_continuous
  full <- nomo_screen(dat)
  partial <- nomo_screen(dat, guidance = list(long_string_min_items = 5L))
  # The item-rest review of b5 is no longer lost.
  expect_identical(partial$decision_log, full$decision_log)
  expect_identical(partial$guidance$item_total_reference, 0.30)
  expect_identical(partial$guidance$long_string_min_items, 5L)
  expect_true(any(partial$decision_log$severity == "review" &
                    partial$decision_log$object == "b5"))

  # A complete list with the same change gives the same result.
  whole <- nomo_defaults()
  whole$long_string_min_items <- 5L
  expect_identical(nomo_screen(dat, guidance = whole)$decision_log, partial$decision_log)
})


test_that("nomo_reliability() keeps its fit context with a partial guidance list (helppages-1)", {
  skip_on_cran()
  cfa <- nomo_cfa("A =~ a1 + a2 + a3 + a4 + a5\nB =~ b1 + b2 + b3 + b4 + b5",
                  nomo_demo_continuous, modification_indices = FALSE)
  # Before, the five fit references were recycled against nine values, two
  # recycling warnings reached the user, and the fit context was empty.
  expect_no_warning(
    partial <- nomo_reliability(cfa, guidance = list(reliability_reference = 0.80))
  )
  whole <- nomo_defaults()
  whole$reliability_reference <- 0.80
  complete <- nomo_reliability(cfa, guidance = whole)
  expect_identical(nrow(partial$fit_context), 9L)
  expect_identical(partial$fit_context, complete$fit_context)
  expect_identical(partial$model_strain, complete$model_strain)
  expect_identical(partial$decision_log, complete$decision_log)
})


test_that("the other functions complete a partial list as well (helppages-1)", {
  dat <- nomo_demo_continuous[, c(paste0("a", 1:5), paste0("b", 1:5))]
  one <- list(factor_small_n_reference = 600L)
  split <- nomo_split(dat, guidance = one, seed = 1)
  expect_s3_class(split, "nomo_split")
  expect_true(any(split$decision_log$metric == "split_sample_size"))

  skip_on_cran()
  fit <- nomo_cfa("A =~ a1 + a2 + a3 + a4 + a5", dat,
                  guidance = list(fit_reference = list(cfi = 0.999)),
                  modification_indices = FALSE)
  expect_identical(fit$guidance$fit_reference$rmsea, 0.06)
  expect_identical(fit$guidance$cfa_loading_reference, 0.50)
})


test_that("the checks behind the completion still refuse what is not guidance", {
  # Completion never leaves a list without the settings these checks need, so
  # they are reached with a value that is not a list, or called directly.
  expect_error(nomologR:::nomo_cfa_validate_guidance(list()),
               "`guidance` is missing required setting(s): cfa_loading_reference, fit_reference.",
               fixed = TRUE)
  expect_error(nomo_split(nomo_demo_continuous, guidance = "teaching"),
               "`guidance` must include `factor_small_n_reference`", fixed = TRUE)
  expect_error(nomo_reliability(list(), guidance = 1),
               "`guidance` is missing required setting `reliability_reference`.", fixed = TRUE)
  # A guidance list stored by an older release, without the long-string
  # minimum, still gets the default.
  expect_identical(nomologR:::nomo_screen_long_string_min(list()), 20L)
})


test_that("a resumed run compares guidance completed as the run completed it (helppages-1)", {
  same <- nomologR:::nomo_run_same_guidance
  partial <- list(fit_reference = list(cfi = 0.90))
  stored <- nomologR:::nomo_guidance_complete(partial)
  # The partial fit_reference the run was started with resumes it.
  expect_true(same(partial, stored))
  expect_true(same(list(cfa_loading_reference = 0.50), nomo_defaults()))
  # A changed value differs; a name that is not a setting is named as such.
  expect_false(same(list(fit_reference = list(cfi = 0.92)), stored))
  expect_error(same(list(fit_reference = list(cfi = 0.90, gfi = 0.90)), stored),
               "unknown index: gfi", fixed = TRUE)

  skip_on_cran()
  dat <- make_m8_full_data(n = 180L, seed = 8603L)
  run <- nomo_run(data = dat, scales = list(WellBeing = c("i1", "i2", "i3", "i4")),
                  settings = m8_full_settings(), guidance = partial)
  expect_identical(run$guidance$fit_reference$cfi, 0.90)
  resumed <- nomo_run(resume = run, guidance = partial, decisions = list(factor_count = 1L))
  expect_identical(resumed$next_stage, "cfa")
  expect_error(nomo_run(resume = run, guidance = list(item_total_ref = 0.2)),
               "unknown setting: item_total_ref", fixed = TRUE)
})
