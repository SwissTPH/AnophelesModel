# IRS efficacy parameters from experimental hut trials

Initial efficacies (at spraying) and Weibull decays of IRS products,
fitted to experimental hut trial (EHT) data (maximum a posteriori
estimates, with 95% credible intervals). Currently the products of
Tchicaya et al. (2014).

The hut model of the fits is that of the ITN fits
([`ITN_parameterisations_Champagne2025`](https://swisstph.github.io/AnophelesModel/reference/ITN_parameterisations_Champagne2025.md)),
with a Weibull decay \\g(t) = \exp(-(t / L)^k \log 2)\\ of each fitted
effect (\\L\\ half-life in days, \\k\\ constrained to \\\ge 1\\, i.e. no
faster than exponential): availability \\(1 - \mathrm{Repellent}\\ g(t))
\alpha_0\\, host-seeking death rate \\\mu_0 +
\mathrm{KillingDuringHostSeekingRelative}\\ g(t)\\ \alpha_0\\ and
post-prandial killing \\\mathrm{Postprandialkilling}\\ g(t)\\.

Pre-prandial killing (standard model) is not fitted but derived, as the
reduction of the probability of feeding in the hut. Its decay
(`decay_source = "derived"`) is recomputed from the fitted repellency
and host-seeking killing over one year and approximated by a Weibull
(\\k \ge 1\\); its initial value is the fits' estimate.

Use
[`get_IRS_params`](https://swisstph.github.io/AnophelesModel/reference/get_IRS_params.md)
to load a product into a format ready for
[`build_intervention`](https://swisstph.github.io/AnophelesModel/reference/build_intervention.md)
or
[`om_vector_control`](https://swisstph.github.io/AnophelesModel/reference/om_vector_control.md).

## Usage

``` r
IRS_parameterisations
```

## Format

A data frame with columns:

- `product`: IRS product (`"control"` for the control arm).

- `EHT`: experimental hut trial identifier.

- `reference`: citation for the underlying EHT data.

- `parameter`: `Repellent`, `Preprandialkilling`, `Postprandialkilling`,
  `KillingDuringHostSeekingRelative` (relative to `alpha_0`), and for
  the control arm `alpha_0` (availability) and `mu_0` (host-seeking
  death rate).

- `map`, `mean`, `q2.5`, `q97.5`: initial value (maximum a posteriori,
  posterior mean, 95% credible interval).

- `L`, `L_q2.5`, `L_q97.5`: half-life of the Weibull decay (days;
  maximum a posteriori and 95% credible interval).

- `k`, `k_q2.5`, `k_q97.5`: shape of the Weibull decay.

- `decay_source`: `"fitted"`, or `"derived"` for pre-prandial killing
  (no credible interval).

## Value

IRS efficacy parameters from experimental hut trials.

## References

Tchicaya, E. S., Nsanzabana, C., Smith, T. A., et al. (2014).
Micro-encapsulated pirimiphos-methyl shows high insecticidal efficacy
and long residual activity against pyrethroid-resistant malaria vectors
in central Côte d'Ivoire. *Malaria Journal*, 13, 332.
[doi:10.1186/1475-2875-13-332](https://doi.org/10.1186/1475-2875-13-332)

## Examples

``` r
IRS_parameterisations
#>            product      EHT            reference
#> 1  ACTELLIC 300 CS Tchicaya Tchicaya et al. 2014
#> 2  ACTELLIC 300 CS Tchicaya Tchicaya et al. 2014
#> 3  ACTELLIC 300 CS Tchicaya Tchicaya et al. 2014
#> 4  ACTELLIC 300 CS Tchicaya Tchicaya et al. 2014
#> 5       ICON 10 CS Tchicaya Tchicaya et al. 2014
#> 6       ICON 10 CS Tchicaya Tchicaya et al. 2014
#> 7       ICON 10 CS Tchicaya Tchicaya et al. 2014
#> 8       ICON 10 CS Tchicaya Tchicaya et al. 2014
#> 9          control Tchicaya Tchicaya et al. 2014
#> 10         control Tchicaya Tchicaya et al. 2014
#>                           parameter        map      mean        q2.5      q97.5
#> 1  KillingDuringHostSeekingRelative 0.84976636 0.8203919 0.678211133 0.97225728
#> 2               Postprandialkilling 0.97615944 0.9755473 0.934749067 0.99902782
#> 3                Preprandialkilling 0.44786506 0.4532854 0.388070331 0.54210070
#> 4                         Repellent 0.08316249 0.1444880 0.004300092 0.45092996
#> 5  KillingDuringHostSeekingRelative 0.23172922 0.2310330 0.182269079 0.30582081
#> 6               Postprandialkilling 0.43411137 0.4427634 0.414359961 0.47451254
#> 7                Preprandialkilling 0.19162913 0.1934500 0.159328982 0.24306114
#> 8                         Repellent 0.25437935 0.2718653 0.241071169 0.30524206
#> 9                           alpha_0 1.63365728        NA 1.608743459 1.66919362
#> 10                             mu_0 0.08754464        NA 0.080361284 0.09428704
#>             L      L_q2.5    L_q97.5        k   k_q2.5  k_q97.5 decay_source
#> 1   48.407762  42.4981744  63.246964 1.056768 1.002281 1.264538       fitted
#> 2  179.435686 168.9786193 189.842142 1.273802 1.164358 1.510483       fitted
#> 3   52.931453          NA         NA 1.033065       NA       NA      derived
#> 4    0.979518   0.3366929   6.968586 2.020896 1.033503 3.261283       fitted
#> 5   91.752903  66.9277954 121.392039 1.852297 1.252978 2.846127       fitted
#> 6  142.405973 130.7431764 149.030353 3.819718 3.023360 4.578002       fitted
#> 7  217.120633          NA         NA 1.045244       NA       NA      derived
#> 8  465.663580 340.1422243 598.915402 2.485966 1.262976 3.469033       fitted
#> 9          NA          NA         NA       NA       NA       NA         <NA>
#> 10         NA          NA         NA       NA       NA       NA         <NA>
list_IRS_params()
#>           product      EHT            reference
#> 1 ACTELLIC 300 CS Tchicaya Tchicaya et al. 2014
#> 2      ICON 10 CS Tchicaya Tchicaya et al. 2014
```
