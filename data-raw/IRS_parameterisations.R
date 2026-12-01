# Run this script once from the package root to (re)generate the dataset:
#   devtools::load_all(); source("data-raw/IRS_parameterisations.R")
#
# Source: IRS experimental hut trial fits (maximum a posteriori, MAP),
# data-raw/fitted_parameters_IRS_Tchicaya.csv: the Tchicaya et al. 2014 rows
# of the fit table. The other trials are not public yet: the full table
# (fitted_parameters_IRS.csv) is not tracked.
#
# Hut model of the fits (one Markov chain per hut-night):
#   alpha_i(t) = (1 - Repellency * g_pi(t)) * alpha_0
#   mu_i(t)    = mu_0 + KillingDuringHostSeeking * g_kappa(t) * alpha_0
#   pB_i(t)    = pB_0 * (1 - PostprandialKilling * g_xi(t))
# with Weibull decays g(t) = exp(-(t / L)^k * log(2)) (L half-life in days, k
# constrained to >= 1, i.e. no faster than exponential). Host-seeking killing
# is therefore relative to alpha_0, and the absolute value
# KillingDuringHostSeeking * alpha_0 has the same decay (alpha_0 constant).
#
# Pre-prandial killing (standard model) is not fitted: it is the reduction of
# the probability of feeding, 1 - Pf / Pf_control, with
# Pf = (1 - exp(-alpha - mu)) * alpha / (alpha + mu). Its decay is recomputed
# here from the fitted repellency and host-seeking killing over one year,
# relative to day 0 (MAP values of the components), and a Weibull (k >= 1) is
# fitted to it. The initial value is the MAP of the fits (the MAP of a derived
# quantity is not the same function of the component MAPs).

raw = read.csv("data-raw/fitted_parameters_IRS_Tchicaya.csv",
               stringsAsFactors = FALSE, check.names = FALSE)
stopifnot(all(raw$EHT == "Tchicaya et al. 2014"))

# "value (low-high)" -> c(value, low, high)
split_ci = function(x) {
    x = trimws(x)
    out = matrix(NA_real_, length(x), 3, dimnames = list(NULL, c("est", "lo", "hi")))
    ok  = !is.na(x) & x != "NA"
    out[ok, "est"] = as.numeric(sub("\\s*\\(.*$", "", x[ok]))
    ci = sub("^.*\\((.*)\\)\\s*$", "\\1", x[ok])
    lohi = do.call(rbind, strsplit(ci, "(?<![eE])-", perl = TRUE))
    out[ok, c("lo", "hi")] = as.numeric(lohi)
    out
}

par_names = c("Repellency"                  = "Repellent",
              "Preprandial killing"         = "Preprandialkilling",
              "Postprandial killing"        = "Postprandialkilling",
              "Killing during host-seeking" = "KillingDuringHostSeekingRelative")
stopifnot(all(raw$parameter %in% names(par_names)))

L = split_ci(raw[["L (half-life)"]])
k = split_ci(raw[["lambda (shape parameter)"]])
products = data.frame(
    product   = raw[["IRS product"]],
    EHT       = "Tchicaya",
    reference = "Tchicaya et al. 2014",
    parameter = unname(par_names[raw$parameter]),
    map = raw$map, mean = raw$mean, q2.5 = raw[["q2.5"]], q97.5 = raw[["q97.5"]],
    L = L[, "est"], L_q2.5 = L[, "lo"], L_q97.5 = L[, "hi"],
    k = k[, "est"], k_q2.5 = k[, "lo"], k_q97.5 = k[, "hi"],
    decay_source = ifelse(is.na(L[, "est"]), NA_character_, "fitted"),
    stringsAsFactors = FALSE)

# Control availability and death rate of the trial (MAP and 95% interval)
a0 = unique(raw$alpha_0); m0 = unique(raw$mu_0)
stopifnot(length(a0) == 1L, length(m0) == 1L)
ctrl_row = function(par, x) {
    v = split_ci(x)
    data.frame(product = "control", EHT = "Tchicaya", reference = "Tchicaya et al. 2014",
               parameter = par, map = v[, "est"], mean = NA_real_,
               q2.5 = v[, "lo"], q97.5 = v[, "hi"],
               L = NA_real_, L_q2.5 = NA_real_, L_q97.5 = NA_real_,
               k = NA_real_, k_q2.5 = NA_real_, k_q97.5 = NA_real_,
               decay_source = NA_character_, stringsAsFactors = FALSE)
}
control = rbind(ctrl_row("alpha_0", a0), ctrl_row("mu_0", m0))

# Decay of pre-prandial killing, recomputed from the hut model over one year
weib  = function(t, L, k) exp(-(t / L)^k * log(2))
p_fed = function(alpha, mu) (1 - exp(-alpha - mu)) * alpha / (alpha + mu)
days  = 0:364
alpha_0 = control$map[control$parameter == "alpha_0"]
mu_0    = control$map[control$parameter == "mu_0"]
for (p in unique(products$product)) {
    r   = products[products$product == p, ]
    get = function(par) r[r$parameter == par, ]
    rep = get("Repellent"); hsk = get("KillingDuringHostSeekingRelative")
    stopifnot(nrow(rep) == 1L, nrow(hsk) == 1L, is.finite(c(rep$L, rep$k, hsk$L, hsk$k)))
    pre_t = 1 - p_fed((1 - rep$map * weib(days, rep$L, rep$k)) * alpha_0,
                      mu_0 + hsk$map * weib(days, hsk$L, hsk$k) * alpha_0) /
                p_fed(alpha_0, mu_0)
    stopifnot(pre_t[1] > 0)
    fit = fit_weibull_decay(pre_t / pre_t[1], days, kappa_start = 1.5, kappa_min = 1)
    i = products$product == p & products$parameter == "Preprandialkilling"
    products$L[i] = fit[["L"]]; products$k[i] = fit[["kappa"]]
    products$decay_source[i] = "derived"
    message(p, ": pre-prandial decay L = ", signif(fit[["L"]], 4), " days, k = ",
            signif(fit[["kappa"]], 4), " (rmse ", signif(fit[["rmse"]], 2), ")")
}

IRS_parameterisations = rbind(products, control)
rownames(IRS_parameterisations) = NULL

# Checks: four parameters per product, each with a decay; one control per trial
prod = IRS_parameterisations[IRS_parameterisations$product != "control", ]
stopifnot(all(table(prod$product) == 4L),
          all(is.finite(prod$L) & prod$L > 0),
          all(is.finite(prod$k) & prod$k >= 1),
          all(prod$map >= 0),
          sum(IRS_parameterisations$parameter == "alpha_0") == 1L)

save(IRS_parameterisations, file = "data/IRS_parameterisations.RData")
message("Saved data/IRS_parameterisations.RData")
