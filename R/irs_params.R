# Functions for querying the built-in IRS parameterisation database.

#########list_IRS_params############
#' @title List available IRS parameterisations
#'
#' @description Lists all product / experimental hut trial combinations
#' available in the built-in \code{\link{IRS_parameterisations}} dataset.
#'
#' Every pair has both parameterisations (standard and dummy-host model),
#' chosen with \code{mode} in \code{\link{get_IRS_params}}.
#'
#' @return Data frame with columns \code{product}, \code{EHT} and
#' \code{reference}; \code{product} and \code{EHT} are the arguments of
#' \code{\link{get_IRS_params}}.
#'
#' @author Clara Champagne, \email{clara.champagne@swisstph.ch}
#'
#' @examples
#' list_IRS_params()
#'
#' @export
#'
list_IRS_params = function() {
    db  = IRS_parameterisations
    out = unique(db[db$product != "control", c("product", "EHT", "reference")])
    out = out[order(out$EHT, out$product), ]
    rownames(out) = NULL
    out
}


#########get_IRS_params############
#' @title Load IRS efficacy parameters from the built-in database
#'
#' @description Returns the initial efficacies (at spraying) and their decays
#' for an IRS product and experimental hut trial (EHT), ready to be passed to
#' \code{\link{build_intervention}} or \code{\link{om_vector_control}}.
#'
#' Two model modes are supported, as in \code{\link{get_ITN_params}}:
#' \itemize{
#'   \item \code{"standard"} (default): \code{Deterrency}, \code{PrePrandial}
#'     and \code{PostPrandial}.
#'   \item \code{"dummy_host"}: \code{Deterrency},
#'     \code{KillingDuringHostSeekingAbsolute} and \code{PostPrandial}.
#' }
#'
#' Each effect decays with a Weibull fitted to the hut trial
#' (\code{component_decay}, \code{L} = half-life in days, shape \code{kappa}
#' >= 1). The decay of pre-prandial killing is derived from those of
#' repellency and host-seeking killing (see \code{\link{IRS_parameterisations}}).
#' The decay is that of the sprayed product: use it with
#' \code{decay_attrition = "none"}.
#'
#' Host-seeking killing is fitted \strong{relative} to the availability
#' \code{alpha_0} of the trial's control arm; with \code{rescale_hsk = TRUE},
#' the returned \code{KillingDuringHostSeekingAbsolute} is
#' \code{KillingDuringHostSeekingRelative * alpha_0}, the value used by the
#' model. Its decay is unchanged (\code{alpha_0} is constant over time).
#'
#' @param product Character string; IRS product as in the \code{product}
#'   column of \code{\link{IRS_parameterisations}}. Use
#'   \code{\link{list_IRS_params}} to see available values.
#' @param EHT Character string; experimental hut trial as in the \code{EHT}
#'   column.
#' @param mode Character; \code{"standard"} (default) or \code{"dummy_host"}.
#' @param rescale_hsk Logical (default \code{TRUE}); dummy-host mode only. If
#'   \code{FALSE}, host-seeking killing is returned as fitted, under the name
#'   \code{KillingDuringHostSeekingRelative}, which
#'   \code{\link{build_intervention}} does not accept.
#' @param verbose Logical (default \code{TRUE}). Print a summary of the
#'   loaded parameterisation.
#'
#' @return Named list with:
#' \itemize{
#'   \item \code{efficacy}: named numeric vector of initial efficacies, for
#'     the \code{efficacy} argument of \code{\link{build_intervention}}.
#'   \item \code{component_decay}: named list, one Weibull decay per efficacy
#'     (\code{list(decay = "weibull", L = , kappa = )}, \code{L} in days), for
#'     the \code{component_decay} argument of \code{\link{build_intervention}}.
#'   \item \code{mode}: the model structure, for \code{build_intervention(mode = )}.
#'   \item \code{name}: suggested intervention label (\code{"product (EHT)"}).
#'   \item \code{reference}: citation of the trial.
#'   \item \code{alpha_0}: control availability used to rescale host-seeking
#'     killing, or \code{NULL} if no rescaling was done.
#' }
#'
#' @author Clara Champagne, \email{clara.champagne@swisstph.ch}
#'
#' @seealso \code{\link{list_IRS_params}}, \code{\link{build_intervention}},
#'   \code{\link{om_vector_control}}
#'
#' @examples
#' irs_p = get_IRS_params("ACTELLIC 300 CS", "Tchicaya")
#' irs_p$efficacy
#' irs_p$component_decay$PostPrandial
#'
#' model_p = build_model_obj(def_vector_params(), def_host_params())
#' irs = build_intervention(irs_p$efficacy, decay_attrition = "none",
#'                          component_decay = irs_p$component_decay,
#'                          mode = irs_p$mode, name = irs_p$name,
#'                          duration_years = 1, model_p = model_p)
#'
#' @export
#'
get_IRS_params = function(product, EHT, mode = "standard", rescale_hsk = TRUE,
                          verbose = TRUE) {
    mode = match.arg(mode, c("standard", "dummy_host"))
    param_map = if (mode == "standard") .ITN_STANDARD_MAP else .ITN_DUMMYHOST_MAP

    db = IRS_parameterisations
    available = unique(db$product[db$product != "control"])
    if (!(product %in% available))
        stop("product '", product, "' not found. ",
             "Use list_IRS_params() to see available options.")
    available_EHT = unique(db$EHT[db$product == product])
    if (!(EHT %in% available_EHT))
        stop("EHT '", EHT, "' not found for product '", product, "'. ",
             "Available: ", paste(available_EHT, collapse = ", "), ".")

    rows = db[db$product == product & db$EHT == EHT &
                  db$parameter %in% names(param_map), ]
    rows = rows[order(match(rows$parameter, names(param_map))), ]
    comps = unname(param_map[rows$parameter])
    efficacy = stats::setNames(rows$map, comps)
    component_decay = stats::setNames(
        lapply(seq_len(nrow(rows)), function(i)
            list(decay = "weibull", L = rows$L[i], kappa = rows$k[i])),
        comps)

    ref  = rows$reference[1]
    name = paste0(product, " (", EHT, ")")

    alpha_0  = NULL
    rel_name = "KillingDuringHostSeekingRelative"
    abs_name = "KillingDuringHostSeekingAbsolute"
    if (rescale_hsk && rel_name %in% names(efficacy)) {
        ctrl = db[db$product == "control" & db$EHT == EHT & db$parameter == "alpha_0", ]
        if (nrow(ctrl) != 1L)
            stop("Cannot identify a unique control alpha_0 for EHT '", EHT,
                 "': found ", nrow(ctrl), " control rows.")
        alpha_0 = ctrl$map
        efficacy[[rel_name]] = efficacy[[rel_name]] * alpha_0
        names(efficacy)[names(efficacy) == rel_name] = abs_name
        names(component_decay)[names(component_decay) == rel_name] = abs_name
    }

    if (verbose) {
        cat("IRS parameterisation loaded:", name, "\n")
        cat("Mode:", mode, "\n")
        cat("Reference:", ref, "\n")
        cat("Efficacy at spraying:\n")
        print(round(efficacy, 3))
        if (!is.null(alpha_0))
            cat("Host-seeking killing rescaled by the control alpha_0 (", alpha_0, ")\n",
                sep = "")
        cat("Weibull decay (L half-life in days, kappa shape):\n")
        print(data.frame(L = round(vapply(component_decay, `[[`, 0, "L"), 1),
                         kappa = round(vapply(component_decay, `[[`, 0, "kappa"), 3)))
    }

    list(efficacy        = efficacy,
         component_decay = component_decay,
         mode            = mode,
         name            = name,
         reference       = ref,
         alpha_0         = alpha_0)
}
