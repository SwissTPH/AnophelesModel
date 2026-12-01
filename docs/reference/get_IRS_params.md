# Load IRS efficacy parameters from the built-in database

Returns the initial efficacies (at spraying) and their decays for an IRS
product and experimental hut trial (EHT), ready to be passed to
[`build_intervention`](https://swisstph.github.io/AnophelesModel/reference/build_intervention.md)
or
[`om_vector_control`](https://swisstph.github.io/AnophelesModel/reference/om_vector_control.md).

Two model modes are supported, as in
[`get_ITN_params`](https://swisstph.github.io/AnophelesModel/reference/get_ITN_params.md):

- `"standard"` (default): `Deterrency`, `PrePrandial` and
  `PostPrandial`.

- `"dummy_host"`: `Deterrency`, `KillingDuringHostSeekingAbsolute` and
  `PostPrandial`.

Each effect decays with a Weibull fitted to the hut trial
(`component_decay`, `L` = half-life in days, shape `kappa` \>= 1). The
decay of pre-prandial killing is derived from those of repellency and
host-seeking killing (see
[`IRS_parameterisations`](https://swisstph.github.io/AnophelesModel/reference/IRS_parameterisations.md)).
The decay is that of the sprayed product: use it with
`decay_attrition = "none"`.

Host-seeking killing is fitted **relative** to the availability
`alpha_0` of the trial's control arm; with `rescale_hsk = TRUE`, the
returned `KillingDuringHostSeekingAbsolute` is
`KillingDuringHostSeekingRelative * alpha_0`, the value used by the
model. Its decay is unchanged (`alpha_0` is constant over time).

## Usage

``` r
get_IRS_params(
  product,
  EHT,
  mode = "standard",
  rescale_hsk = TRUE,
  verbose = TRUE
)
```

## Arguments

- product:

  Character string; IRS product as in the `product` column of
  [`IRS_parameterisations`](https://swisstph.github.io/AnophelesModel/reference/IRS_parameterisations.md).
  Use
  [`list_IRS_params`](https://swisstph.github.io/AnophelesModel/reference/list_IRS_params.md)
  to see available values.

- EHT:

  Character string; experimental hut trial as in the `EHT` column.

- mode:

  Character; `"standard"` (default) or `"dummy_host"`.

- rescale_hsk:

  Logical (default `TRUE`); dummy-host mode only. If `FALSE`,
  host-seeking killing is returned as fitted, under the name
  `KillingDuringHostSeekingRelative`, which
  [`build_intervention`](https://swisstph.github.io/AnophelesModel/reference/build_intervention.md)
  does not accept.

- verbose:

  Logical (default `TRUE`). Print a summary of the loaded
  parameterisation.

## Value

Named list with:

- `efficacy`: named numeric vector of initial efficacies, for the
  `efficacy` argument of
  [`build_intervention`](https://swisstph.github.io/AnophelesModel/reference/build_intervention.md).

- `component_decay`: named list, one Weibull decay per efficacy
  (`list(decay = "weibull", L = , kappa = )`, `L` in days), for the
  `component_decay` argument of
  [`build_intervention`](https://swisstph.github.io/AnophelesModel/reference/build_intervention.md).

- `mode`: the model structure, for `build_intervention(mode = )`.

- `name`: suggested intervention label (`"product (EHT)"`).

- `reference`: citation of the trial.

- `alpha_0`: control availability used to rescale host-seeking killing,
  or `NULL` if no rescaling was done.

## See also

[`list_IRS_params`](https://swisstph.github.io/AnophelesModel/reference/list_IRS_params.md),
[`build_intervention`](https://swisstph.github.io/AnophelesModel/reference/build_intervention.md),
[`om_vector_control`](https://swisstph.github.io/AnophelesModel/reference/om_vector_control.md)

## Author

Clara Champagne, <clara.champagne@swisstph.ch>

## Examples

``` r
irs_p = get_IRS_params("ACTELLIC 300 CS", "Tchicaya")
#> IRS parameterisation loaded: ACTELLIC 300 CS (Tchicaya) 
#> Mode: standard 
#> Reference: Tchicaya et al. 2014 
#> Efficacy at spraying:
#>   Deterrency  PrePrandial PostPrandial 
#>        0.083        0.448        0.976 
#> Weibull decay (L half-life in days, kappa shape):
#>                  L kappa
#> Deterrency     1.0 2.021
#> PrePrandial   52.9 1.033
#> PostPrandial 179.4 1.274
irs_p$efficacy
#>   Deterrency  PrePrandial PostPrandial 
#>   0.08316249   0.44786506   0.97615944 
irs_p$component_decay$PostPrandial
#> $decay
#> [1] "weibull"
#> 
#> $L
#> [1] 179.4357
#> 
#> $kappa
#> [1] 1.273802
#> 

model_p = build_model_obj(def_vector_params(), def_host_params())
irs = build_intervention(irs_p$efficacy, decay_attrition = "none",
                         component_decay = irs_p$component_decay,
                         mode = irs_p$mode, name = irs_p$name,
                         duration_years = 1, model_p = model_p)
#> build_intervention: using standard (3-host) model with PrePrandial.
```
