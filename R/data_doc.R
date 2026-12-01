#' @title Vector-specific estimated entomological parameters
#' @description Bionomic parameterisations for 57 \emph{Anopheles} species,
#' 17 complexes and the genus, from the AnophelesBionomics package
#' (\url{https://github.com/SwissTPH/AnophelesBionomics}; Lemant et al.,
#' "Estimating mosquito bionomics parameters with a hierarchical Bayesian
#' model", Current Research in Parasitology & Vector-Borne Diseases, 10,
#' 100411, 2026, \doi{10.1016/j.crpvbd.2026.100411}). Each parameter is estimated
#' with a hierarchical Bayesian model (genus, complex, species) from published
#' field data; the values are posterior means and standard deviations.
#'
#' Taxa are identified by \code{species_name} \strong{and} \code{level}.
#' Complexes are named by their label (e.g. \code{"Gambiae"}; \code{"Funestus"}
#' is a group). A species alone in its complex is listed once, as a species
#' (no complex row). \emph{An. gambiae s.s.} and \emph{An. coluzzii} are
#' merged as \code{"Anopheles gambiae ss/coluzzii"}. Taxa without data for a
#' parameter carry the value imputed from their complex or the genus, flagged
#' in \code{imputed_traits}. \emph{An. freeborni} and \emph{An. nivipes} have
#' no parent complex in the AnophelesBionomics taxonomy.
#'
#' The dataset is regenerated with \code{data-raw/vec_ent_param_from_AnophelesBionomics.R}
#' (from the AnophelesBionomics posterior draws) and \code{data-raw/vec_ent_param.R};
#' its provenance is stored in \code{attr(vec_ent_param, "source")}.
#'
#' @format A \code{data frame} with the following columns:
#' \itemize{
#' \item \code{species_name:} name of the taxon
#' \item \code{level:} \code{"species"}, \code{"complex"} or \code{"genus"}
#' \item \code{complex:} parent complex of a species; \code{NA} for complexes,
#' the genus, species alone in their complex and species without a complex
#' \item \code{imputed_traits:} parameters without data for this taxon,
#' separated by \code{";"} (empty if all are estimated from its own data)
#' \item \code{M}, \code{M.sd:} parous rate (proportion of host-seeking
#' mosquitoes that have laid eggs at least once)
#' \item \code{Chi}, \code{Chi.sd:} human blood index used by the model
#' (proportion of blood meals taken on humans); by default the indoor human
#' blood index (see \code{hbi} in \code{\link{def_vector_params}})
#' \item \code{HBI_indoor}, \code{HBI_indoor.sd}, \code{HBI_outdoor},
#' \code{HBI_outdoor.sd:} indoor and outdoor human blood indices
#' \item \code{A0}, \code{A0.sd:} sac rate (proportion of mosquitoes who laid
#' eggs the same day)
#' \item \code{zeta.3:} relative availability of different non-human hosts
#' (fixed to 1)
#' \item \code{td:} proportion of a day that a mosquito actively seeks a host
#' (fixed to 0.33)
#' \item \code{tau}, \code{tau.sd:} resting duration (days), time required for
#' a mosquito that has encountered a host to return to host-seeking. Estimated
#' as \eqn{1/q}, with \eqn{q = fed / (fed + gravid)} the proportion of fed
#' females among fed and gravid females in field resting collections (i.e.
#' assuming a one-day fed stage). This may underestimate the resting duration
#' if gravid females are under-sampled indoors or if digestion lasts more than
#' a day. Rounded to whole days in the survival over the extrinsic incubation
#' period.
#' \item \code{ts:} duration of the extrinsic incubation period (fixed to 10)
#' \item \code{to:} oocyst development time (fixed to 5)
#' \item \code{endophily}, \code{endophily.sd:} proportion of indoor resting
#' mosquitoes
#' \item \code{endophagy}, \code{endophagy.sd:} proportion of indoor feeding
#' mosquitoes
#' }
#' @author Monica Golumbeanu, \email{monica.golumbeanu@swisstph.ch}
#' @author Clara Champagne, \email{clara.champagne@swisstph.ch}
#'
#' @seealso \code{\link{def_vector_params}}, \code{\link{list_all_species}},
#' \code{\link{read_bionomics_table}}
#'
#' @examples
#' # Print the first lines of the data frame
#' head(vec_ent_param)
#'
#' @return vector-specific entomological parameters
#'
"vec_ent_param"

#' @title Human and mosquito behavioural patterns
#' @description This data object contains time series of measurements of mosquito
#' biting behavior, as well as of human activity.
#'
#' @format A \code{data frame} with 7 columns consisting of:
#' \itemize{
#' \item \code{id:} database record ID (a unique value per time series)
#' \item \code{species:} for mosquito activity entries: name of the mosquito
#' species; for human activity entries: "Homo sapiens"
#' \item \code{sampling:} for mosquito activity entries can be one of:
#' HBI (human biting indoors),
#' HBO (human biting outdoors),
#' ABO (animal biting outdoors), or
#' HB (human biting); for human activity entries can be one of BED
#' (humans in bed) or IND (humans indoors)
#' \item \code{country:} the country where the measurements have been taken
#' \item \code{site:} the name of the location where the measurements have been
#' taken
#' \item \code{hour:} hour when the measurement was done
#' \item \code{value:} for mosquito activity entries: proportion of overall
#' mosquito bites at a given time in the corresponding location;
#' for human activity entries: proportion of
#' overall humans in the corresponding location at a given time.
#' }
#'
#' @author Monica Golumbeanu, \email{monica.golumbeanu@swisstph.ch}
#' @author Olivier Briët, \email{olivier.briet@swisstph.ch}
#' @author Nakul Chitnis, \email{nakul.chitnis@swisstph.ch}
#' @author Tom Smith, \email{thomas.smith@swisstph.ch}
#'
#' @references TO DO
#' @examples
#' # Print the first lines of the data frame
#' head(activity_patterns)
#'
#' @return activity cycle data
#'
"activity_patterns"

#' @title Host-specific estimated parameters for the entomological model of
#' malaria transmission
#' @description This data object contains, for humans (without intervention)
#' and animals, estimated parameters for the entomological model of malaria
#' transmission. The values do not depend on the mosquito species;
#' \code{\link{def_host_params}} uses the first human and animal rows.
#'
#' @format A \code{data frame} with one row per mosquito species and host
#' type, and the columns:
#' \itemize{
#' \item \code{species_name:} name of the mosquito species
#' \item \code{host:} host type, \code{"human"} or \code{"animal"}
#' \item \code{PBi}, \code{PCi}, \code{PDi}, \code{PEi}: probabilities that a
#' mosquito completes the next stage of the oviposition cycle, conditional on
#' having reached that stage: PBi (a mosquito that has encountered a host of
#' type i bites it), PCi (it finds a resting place after biting), PDi (it
#' survives the resting phase), PEi (it lays eggs and returns to host
#' seeking)
#' \item \code{Kvi:} proportion of susceptible mosquitoes that become infected
#' after biting a host of type i
#' }
#' @author Monica Golumbeanu, \email{monica.golumbeanu@swisstph.ch}
#' @author Olivier Briët, \email{olivier.briet@swisstph.ch}
#' @author Nakul Chitnis, \email{nakul.chitnis@swisstph.ch}
#' @author Tom Smith, \email{thomas.smith@swisstph.ch}
#'
#' @references TO DO
#'
#' @examples
#' # Print the first lines of the data frame object
#' head(host_ent_param)
#'
#' @return host-specific entomological parameters
#'
"host_ent_param"


#' @title ITN efficacy parameterisations from experimental hut trials
#'
#' @description Efficacy estimates and per-component insecticide half-lives
#' for pyrethroid-only and next-generation ITNs, fitted to experimental hut
#' trial (EHT) data from multiple sites (Champagne et al. 2025).
#'
#' Efficacy components are provided for the standard three-host model
#' (\code{Repellent}, \code{Preprandialkilling}, \code{Postprandialkilling})
#' and the dummy-host model (\code{KillingDuringHostSeekingRelative}).
#'
#' Use \code{\link{get_ITN_params}} to load a specific net type / EHT
#' combination into a format ready for \code{\link{build_intervention}}.
#'
#' @format A data frame with columns:
#' \itemize{
#'   \item \code{netType}: ITN product name
#'     (e.g. \code{"Interceptor G2"}, \code{"Pyrethroid-only"}).
#'   \item \code{EHT}: experimental hut trial site identifier.
#'   \item \code{reference}: citation for the underlying EHT data.
#'   \item \code{parameter}: efficacy component
#'     (\code{Repellent}, \code{Preprandialkilling},
#'      \code{Postprandialkilling}, \code{KillingDuringHostSeekingRelative},
#'      \code{alpha_0}, \code{mu_0}).
#'     \code{KillingDuringHostSeekingRelative} is relative to the control-arm
#'     availability \code{alpha_0} (rows with \code{netType == "control"});
#'     \code{\link{get_ITN_params}} rescales it to the absolute value used by
#'     the model, \code{KillingDuringHostSeekingAbsolute}. (Named
#'     \code{KillingDuringHostSeeking} in the source table.)
#'   \item \code{Unwashed}: fitted efficacy for a new (unwashed) net.
#'   \item \code{Washed}: fitted efficacy after washing / ageing.
#'   \item \code{aged_time}: years represented by the washed arm (3, or 2
#'     for Sovegnon).
#'   \item \code{halflife_insecticide}: per-component linear insecticide
#'     decay (years), computed as \code{aged_time / (1 - Washed / Unwashed)}.
#'     Despite the name, it is the time at which the effect reaches zero under
#'     linear decay, calibrated so that efficacy after \code{aged_time} years
#'     equals \code{Washed}. Negative values indicate the component efficacy
#'     increased with washing; they are kept as fitted (the effect then
#'     increases linearly over time).
#'   \item \code{fit}: fit of the trial the row belongs to (1, or 1 and 2
#'     when a trial was fitted in several parts, each with its own control,
#'     e.g. Sovegnon); host-seeking killing is rescaled by the control
#'     \code{alpha_0} of the same fit.
#' }
#'
#' @author Clara Champagne, \email{clara.champagne@swisstph.ch}
#'
#' @references Champagne, C., Lemant, J., Assenga, A., et al. (2025).
#' Cascades of effectiveness of next-generation insecticide-treated nets
#' against malaria, from entomological trials to real-life conditions.
#' \emph{Nature Communications}, 16, 11162.
#' \doi{10.1038/s41467-025-66130-y}
#'
#' @examples
#' head(ITN_parameterisations_Champagne2025)
#' list_ITN_params()
#'
#' @return ITN efficacy parameters from experimental hut trials.
#'
"ITN_parameterisations_Champagne2025"


#########IRS_parameterisations############
#' @title IRS efficacy parameters from experimental hut trials
#'
#' @description Initial efficacies (at spraying) and Weibull decays of IRS
#' products, fitted to experimental hut trial (EHT) data (maximum a
#' posteriori estimates, with 95\% credible intervals). Currently the
#' products of Tchicaya et al. (2014).
#'
#' The hut model of the fits is that of the ITN fits
#' (\code{\link{ITN_parameterisations_Champagne2025}}), with a Weibull decay
#' \eqn{g(t) = \exp(-(t / L)^k \log 2)} of each fitted effect (\eqn{L}
#' half-life in days, \eqn{k} constrained to \eqn{\ge 1}, i.e. no faster
#' than exponential): availability \eqn{(1 - \mathrm{Repellent}\, g(t))
#' \alpha_0}, host-seeking death rate \eqn{\mu_0 +
#' \mathrm{KillingDuringHostSeekingRelative}\, g(t)\, \alpha_0} and
#' post-prandial killing \eqn{\mathrm{Postprandialkilling}\, g(t)}.
#'
#' Pre-prandial killing (standard model) is not fitted but derived, as the
#' reduction of the probability of feeding in the hut. Its decay
#' (\code{decay_source = "derived"}) is recomputed from the fitted repellency
#' and host-seeking killing over one year and approximated by a Weibull
#' (\eqn{k \ge 1}); its initial value is the fits' estimate.
#'
#' Use \code{\link{get_IRS_params}} to load a product into a format ready for
#' \code{\link{build_intervention}} or \code{\link{om_vector_control}}.
#'
#' @format A data frame with columns:
#' \itemize{
#'   \item \code{product}: IRS product (\code{"control"} for the control arm).
#'   \item \code{EHT}: experimental hut trial identifier.
#'   \item \code{reference}: citation for the underlying EHT data.
#'   \item \code{parameter}: \code{Repellent}, \code{Preprandialkilling},
#'     \code{Postprandialkilling}, \code{KillingDuringHostSeekingRelative}
#'     (relative to \code{alpha_0}), and for the control arm \code{alpha_0}
#'     (availability) and \code{mu_0} (host-seeking death rate).
#'   \item \code{map}, \code{mean}, \code{q2.5}, \code{q97.5}: initial value
#'     (maximum a posteriori, posterior mean, 95\% credible interval).
#'   \item \code{L}, \code{L_q2.5}, \code{L_q97.5}: half-life of the Weibull
#'     decay (days; maximum a posteriori and 95\% credible interval).
#'   \item \code{k}, \code{k_q2.5}, \code{k_q97.5}: shape of the Weibull decay.
#'   \item \code{decay_source}: \code{"fitted"}, or \code{"derived"} for
#'     pre-prandial killing (no credible interval).
#' }
#'
#' @references Tchicaya, E. S., Nsanzabana, C., Smith, T. A., et al. (2014).
#' Micro-encapsulated pirimiphos-methyl shows high insecticidal efficacy and
#' long residual activity against pyrethroid-resistant malaria vectors in
#' central Côte d'Ivoire. \emph{Malaria Journal}, 13, 332.
#' \doi{10.1186/1475-2875-13-332}
#'
#' @examples
#' IRS_parameterisations
#' list_IRS_params()
#'
#' @return IRS efficacy parameters from experimental hut trials.
#'
"IRS_parameterisations"
