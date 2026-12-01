# List available IRS parameterisations

Lists all product / experimental hut trial combinations available in the
built-in
[`IRS_parameterisations`](https://swisstph.github.io/AnophelesModel/reference/IRS_parameterisations.md)
dataset.

Every pair has both parameterisations (standard and dummy-host model),
chosen with `mode` in
[`get_IRS_params`](https://swisstph.github.io/AnophelesModel/reference/get_IRS_params.md).

## Usage

``` r
list_IRS_params()
```

## Value

Data frame with columns `product`, `EHT` and `reference`; `product` and
`EHT` are the arguments of
[`get_IRS_params`](https://swisstph.github.io/AnophelesModel/reference/get_IRS_params.md).

## Author

Clara Champagne, <clara.champagne@swisstph.ch>

## Examples

``` r
list_IRS_params()
#>           product      EHT            reference
#> 1 ACTELLIC 300 CS Tchicaya Tchicaya et al. 2014
#> 2      ICON 10 CS Tchicaya Tchicaya et al. 2014
```
