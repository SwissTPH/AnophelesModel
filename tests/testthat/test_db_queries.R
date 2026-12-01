library(AnophelesModel)
library(testthat)

########################################
# Tests for list_activity()
########################################
# This test checks whether all activity patterns for An. gambiae are listed.
test_that("test: check An. gambiae activities", {
    an_gambiae_activity = list_activity()

    c_sol = activity_patterns[which(activity_patterns$species ==
                                                        "Anopheles gambiae" &
                                        activity_patterns$sampling ==
                                        "HBI"), ]

    expect_equal(c_sol, an_gambiae_activity)
})

########################################
# Tests for get_ITN_params(): host-seeking killing rescaled by alpha_0
########################################
db  = ITN_parameterisations_Champagne2025
row = function(net, EHT, par) db[db$netType == net & db$EHT == EHT &
                                     db$parameter == par, ]

test_that("dummy-host HSK is rescaled by the control alpha_0 of the same arm", {
    hsk  = row("Interceptor G2", "Kibondo", "KillingDuringHostSeekingRelative")
    ctrl = row("control", "Kibondo", "alpha_0")
    abs_U = hsk$Unwashed * ctrl$Unwashed
    abs_W = hsk$Washed   * ctrl$Washed

    p = get_ITN_params("Interceptor G2", "Kibondo", mode = "dummy_host",
                       verbose = FALSE)
    expect_equal(p$alpha_0, c(Unwashed = ctrl$Unwashed, Washed = ctrl$Washed))
    expect_equal(p$efficacy[["KillingDuringHostSeekingAbsolute"]], abs_U)
    expect_equal(p$halflife_insecticide[["KillingDuringHostSeekingAbsolute"]],
                 3 / (1 - abs_W / abs_U))

    pw = get_ITN_params("Interceptor G2", "Kibondo", mode = "dummy_host",
                        washed = TRUE, verbose = FALSE)
    expect_equal(pw$efficacy[["KillingDuringHostSeekingAbsolute"]], abs_W)

    # Other components are not rescaled
    post = row("Interceptor G2", "Kibondo", "Postprandialkilling")
    expect_equal(p$efficacy[["PostPrandial"]], post$Unwashed)
})

test_that("rescale_hsk = FALSE returns the stored relative values, under their name", {
    hsk = row("Interceptor G2", "Kibondo", "KillingDuringHostSeekingRelative")
    p = get_ITN_params("Interceptor G2", "Kibondo", mode = "dummy_host",
                       rescale_hsk = FALSE, verbose = FALSE)
    expect_null(p$alpha_0)
    expect_false("KillingDuringHostSeekingAbsolute" %in% names(p$efficacy))
    expect_equal(p$efficacy[["KillingDuringHostSeekingRelative"]], hsk$Unwashed)
    expect_equal(p$halflife_insecticide[["KillingDuringHostSeekingRelative"]],
                 hsk$halflife_insecticide)
    # The model does not take a relative value
    expect_error(build_intervention(efficacy = p$efficacy, mode = "dummy_host",
                                    duration_years = 1, model_p = build_model_obj(
                                        def_vector_params(), def_host_params())),
                 "KillingDuringHostSeekingRelative not accepted")
})

test_that("the dummy-host efficacy names are in the same order after rescaling", {
    p = get_ITN_params("Interceptor G2", "Kibondo", mode = "dummy_host",
                       verbose = FALSE)
    r = get_ITN_params("Interceptor G2", "Kibondo", mode = "dummy_host",
                       rescale_hsk = FALSE, verbose = FALSE)
    expect_equal(sub("Absolute$", "Relative", names(p$efficacy)), names(r$efficacy))
    expect_equal(names(p$halflife_insecticide), names(p$efficacy))
})

test_that("standard mode is unaffected by the rescaling", {
    p = get_ITN_params("Interceptor G2", "Kibondo", verbose = FALSE)
    expect_null(p$alpha_0)
    expect_false("KillingDuringHostSeekingAbsolute" %in% names(p$efficacy))
})

test_that("list_ITN_params lists pairs usable by get_ITN_params in both modes", {
    itns = list_ITN_params()
    expect_named(itns, c("netType", "EHT", "reference"))
    expect_false("control" %in% itns$netType)
    expect_false(anyDuplicated(itns[, c("netType", "EHT")]) > 0)
    expect_silent(head(itns))                      # returned, not printed
    for (i in seq_len(nrow(itns))) for (mode in c("standard", "dummy_host"))
        expect_no_error(get_ITN_params(itns$netType[i], itns$EHT[i], mode = mode,
                                       verbose = FALSE))
})

test_that("an ambiguous control alpha_0 gives a clear error", {
    fake = data.frame(netType = "control", EHT = "X", parameter = "alpha_0",
                      reference = "same ref", Unwashed = c(0.8, 1.7),
                      Washed = c(0.7, 1.6), stringsAsFactors = FALSE)
    expect_error(AnophelesModel:::control_alpha_0(fake, "X", "same ref"),
                 "unique control alpha_0")
    fake$reference = c("ref A", "ref B")
    expect_equal(AnophelesModel:::control_alpha_0(fake, "X", "ref B"),
                 c(Unwashed = 1.7, Washed = 1.6))
    # Same reference, several fits: matched on the fit
    fake$reference = "same ref"
    fake$fit = 1:2
    expect_equal(AnophelesModel:::control_alpha_0(fake, "X", "same ref", fit = 2),
                 c(Unwashed = 1.7, Washed = 1.6))
})

test_that("each net is rescaled by the control of its own fit (Sovegnon)", {
    skip_if(is.null(ITN_parameterisations_Champagne2025$fit),
            "dataset without the fit column (regenerate it)")
    # Controls of the source table (ITNcascades): treatment -1 with
    # Interceptor G2, treatment -2 with Pyrethroid-only
    a0 = function(net) get_ITN_params(net, "Sovegnon", mode = "dummy_host",
                                      verbose = FALSE)$alpha_0
    expect_equal(a0("Interceptor G2"),  c(Unwashed = 0.81, Washed = 0.73))
    expect_equal(a0("Pyrethroid-only"), c(Unwashed = 1.72, Washed = 1.66))
})

test_that("the rescaled host-seeking killing decays over the trial's own aging time", {
    db = ITN_parameterisations_Champagne2025
    expect_false(is.null(db$aged_time))
    hsk_hl = function(net, eht) get_ITN_params(net, eht, mode = "dummy_host",
                                               verbose = FALSE)$halflife_insecticide[["KillingDuringHostSeekingAbsolute"]]
    # Sovegnon: washed arm = 2 years (1.94 x 0.81 unwashed, 1.32 x 0.73 washed)
    expect_equal(unique(db$aged_time[db$EHT == "Sovegnon"]), 2)
    expect_equal(hsk_hl("Interceptor G2", "Sovegnon"),
                 2 / (1 - (1.32 * 0.73) / (1.94 * 0.81)), tolerance = 1e-10)
    # Without rescaling, the dataset's own value (also computed with 2 years)
    stored = db$halflife_insecticide[db$netType == "Interceptor G2" & db$EHT == "Sovegnon" &
                                     db$parameter == "KillingDuringHostSeekingRelative"]
    expect_equal(get_ITN_params("Interceptor G2", "Sovegnon", mode = "dummy_host",
                                rescale_hsk = FALSE, verbose = FALSE)$halflife_insecticide[[
                                    "KillingDuringHostSeekingRelative"]], stored)
    expect_equal(stored, 2 / (1 - 1.32 / 1.94), tolerance = 1e-10)
    # Other trials: 3 years
    k = db[db$netType == "Interceptor G2" & db$EHT == "Kibondo", ]
    expect_equal(unique(k$aged_time), 3)
    a0 = get_ITN_params("Interceptor G2", "Kibondo", mode = "dummy_host", verbose = FALSE)$alpha_0
    h  = k[k$parameter == "KillingDuringHostSeekingRelative", ]
    expect_equal(hsk_hl("Interceptor G2", "Kibondo"),
                 3 / (1 - (h$Washed * a0[["Washed"]]) / (h$Unwashed * a0[["Unwashed"]])),
                 tolerance = 1e-10)
})

########################################
# Tests for get_IRS_params()
########################################
irs_db  = IRS_parameterisations
irs_row = function(product, par) irs_db[irs_db$product == product & irs_db$EHT == "Tchicaya" &
                                            irs_db$parameter == par, ]
weib = function(t, L, k) exp(-(t / L)^k * log(2))

test_that("the IRS dataset holds Tchicaya only, a Weibull decay per effect, k >= 1", {
    expect_setequal(unique(irs_db$reference), "Tchicaya et al. 2014")
    prod = irs_db[irs_db$product != "control", ]
    expect_true(all(table(prod$product) == 4L))
    expect_true(all(is.finite(prod$L) & prod$L > 0))
    expect_true(all(prod$k >= 1))
    expect_equal(prod$decay_source == "derived", prod$parameter == "Preprandialkilling")
    expect_equal(sort(irs_db$parameter[irs_db$product == "control"]), c("alpha_0", "mu_0"))
})

test_that("get_IRS_params returns the stored values and Weibull decays", {
    p = get_IRS_params("ACTELLIC 300 CS", "Tchicaya", verbose = FALSE)
    expect_named(p$efficacy, c("Deterrency", "PrePrandial", "PostPrandial"))
    expect_named(p$component_decay, names(p$efficacy))
    expect_equal(p$mode, "standard")
    expect_null(p$alpha_0)
    expect_equal(p$efficacy[["PostPrandial"]], irs_row("ACTELLIC 300 CS", "Postprandialkilling")$map)
    expect_equal(p$component_decay$Deterrency,
                 list(decay = "weibull", L = irs_row("ACTELLIC 300 CS", "Repellent")$L,
                      kappa = irs_row("ACTELLIC 300 CS", "Repellent")$k))
})

test_that("IRS host-seeking killing is rescaled by alpha_0, its decay unchanged", {
    hsk = irs_row("ICON 10 CS", "KillingDuringHostSeekingRelative")
    a0  = irs_row("control", "alpha_0")$map
    p = get_IRS_params("ICON 10 CS", "Tchicaya", mode = "dummy_host", verbose = FALSE)
    expect_named(p$efficacy, c("Deterrency", "KillingDuringHostSeekingAbsolute", "PostPrandial"))
    expect_equal(p$alpha_0, a0)
    expect_equal(p$efficacy[["KillingDuringHostSeekingAbsolute"]], hsk$map * a0)
    expect_equal(p$component_decay$KillingDuringHostSeekingAbsolute$L, hsk$L)
    expect_equal(p$component_decay$KillingDuringHostSeekingAbsolute$kappa, hsk$k)

    r = get_IRS_params("ICON 10 CS", "Tchicaya", mode = "dummy_host", rescale_hsk = FALSE,
                       verbose = FALSE)
    expect_null(r$alpha_0)
    expect_equal(r$efficacy[["KillingDuringHostSeekingRelative"]], hsk$map)
    expect_error(build_intervention(r$efficacy, decay_attrition = "none", mode = "dummy_host",
                                    duration_years = 1, model_p = build_model_obj(
                                        def_vector_params(), def_host_params())),
                 "KillingDuringHostSeekingRelative not accepted")
})

test_that("the derived pre-prandial decay follows the hut model of the fits", {
    # Pre-prandial killing = 1 - Pf / Pf_control, Pf the probability of feeding
    # in the hut, from the decaying repellency and host-seeking killing
    p_fed = function(alpha, mu) (1 - exp(-alpha - mu)) * alpha / (alpha + mu)
    a0 = irs_row("control", "alpha_0")$map
    m0 = irs_row("control", "mu_0")$map
    days = 0:364
    for (product in c("ACTELLIC 300 CS", "ICON 10 CS")) {
        rep = irs_row(product, "Repellent")
        hsk = irs_row(product, "KillingDuringHostSeekingRelative")
        pre = 1 - p_fed((1 - rep$map * weib(days, rep$L, rep$k)) * a0,
                        m0 + hsk$map * weib(days, hsk$L, hsk$k) * a0) / p_fed(a0, m0)
        stored = irs_row(product, "Preprandialkilling")
        expect_lt(sqrt(mean((weib(days, stored$L, stored$k) - pre / pre[1])^2)), 0.03)
    }
})

test_that("list_IRS_params lists pairs usable by get_IRS_params in both modes", {
    irs = list_IRS_params()
    expect_named(irs, c("product", "EHT", "reference"))
    expect_false("control" %in% irs$product)
    for (i in seq_len(nrow(irs))) for (mode in c("standard", "dummy_host"))
        expect_no_error(get_IRS_params(irs$product[i], irs$EHT[i], mode = mode, verbose = FALSE))
    expect_error(get_IRS_params("Unknown", "Tchicaya", verbose = FALSE), "not found")
    expect_error(get_IRS_params("ICON 10 CS", "Unknown", verbose = FALSE), "not found for product")
})

test_that("IRS decays reach the model and the OpenMalaria export unchanged", {
    p = get_IRS_params("ACTELLIC 300 CS", "Tchicaya", verbose = FALSE)
    model_p = build_model_obj(def_vector_params(verbose = FALSE), def_host_params(verbose = FALSE))
    irs = suppressMessages(build_intervention(
        p$efficacy, decay_attrition = "none", component_decay = p$component_decay,
        mode = p$mode, duration_years = 1, model_p = model_p))
    t = 0:364
    post = irs_row("ACTELLIC 300 CS", "Postprandialkilling")
    expect_equal(irs[[1]]$effects$PCi[, 1] / model_p$host_params$PCi[1],
                 1 - post$map * weib(t, post$L, post$k), tolerance = 1e-10)

    spec = suppressMessages(om_vector_control(p, decay_attrition = "none"))
    expect_identical(spec$component_decay, p$component_decay)
    om = suppressMessages(get_OM_ento_snippet("Anopheles gambiae ss/coluzzii",
                                              activity = def_activity_patterns()))
    gvi = suppressMessages(get_OM_GVI_snippet(irs, om, "IRS"))[[1]]
    dec = gvi$postprandialKillingEffect$decay
    expect_equal(dec[["function"]], "weibull")
    expect_equal(as.numeric(dec$L) * 365, post$L, tolerance = 1e-5)
    expect_equal(as.numeric(dec$k), post$k, tolerance = 1e-5)
})
