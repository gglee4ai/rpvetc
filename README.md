
<!-- README.md is generated from README.Rmd. Please edit that file -->

# rpvetc: Reactor Pressure Vessel Embrittlement Trend Curve

<!-- badges: start -->

<!-- badges: end -->

## Overview

The **rpvetc** package provides models for predicting Reactor Pressure
Vessel (RPV) embrittlement trend curves based on multiple regulatory and
research models. This package is designed for engineers and researchers
working in the field of nuclear materials, allowing them to assess the
effects of neutron irradiation on RPV materials.

## Model naming

Research models use the lead author’s surname and year. The R file uses
the same stem. When one paper presents several models, append the model
name, as in `Randall_1986_Guthrie()` and `Randall_1986_Odette()`.

Report identifiers are aliases for the same calculation. Append the
publication year after an underscore. Use `V` for volume and `R` for
revision when needed to identify the source.

| Primary function | Report alias      | Earlier name |
|------------------|-------------------|--------------|
| `Guthrie_1984()` | `CR3391V2_1984()` | `CR3391()`   |
| `Odette_1984()`  | `NP3319_1984()`   | `NP3319()`   |

For compatibility, `CR3391()` defaults to plate when calculating FF
without a product form. `RG199R2_1988()` implements Position 1.1 of
Regulatory Guide 1.99 Rev. 2. Its helpers keep the `RG199R2_` prefix.

### E900 implementations

The `ASTM_` prefix identifies an implementation of the equations and
numerical coefficients printed in the standard. The `15` in E900-15
already identifies the 2015 edition, so the year is included only once.
The prefix describes the source of the calculation and does not imply
ASTM endorsement of this R package.

| Function | Calculation source |
|----|----|
| `ASTM_E900_15()` | ASTM E900-15e2 as printed. Use this for calculations following the standard. |
| `E900_15_plotter()` | Mark Kirk’s PLOTTER Excel/VBA implementation. Retained for reproducing spreadsheet results. |
| `E900_15_flux()` | E900-Flux model from EPRI MRP-462 (2021), Appendix B, Eq. B-5a. Includes neutron flux and its own fitted coefficients. |
| `MRP462_2021()` | The same total shift, with the term numbering and copper multiplier of Eq. B-5a. |

For `E900_15_flux()`, compare components by mechanism. The R output
`TTS1` is the matrix damage contribution (the report’s TTS₂ term). The R
output `TTS2` includes the copper multiplier on the report’s TTS₁ term.
Both outputs include the temperature difference conversion for the
requested unit. Their sum gives `TTS`.

All three E900 functions select coefficients by product code. When
reproducing older `E900_15_flux()` results, check the levels of any
`product_form` factor. Earlier versions used its integer codes, so
reordering or dropping levels could change the selected coefficients.
This also affected direct calls to the internal PLOTTER helpers.

For `MRP462_2021()`, combine the two outputs in the same unit as
`TTS = pmax(pmin(Cu, 0.30) - 0.046, 0) * TTS1 + TTS2`. Use
`output_unit = "Fahrenheit"` to inspect the terms before the 5/9
conversion in Eq. B-5a.

Both `MRP462_2021()` and `E900_15_flux()` support `output = "SD"`. They
apply Eq. B-5b (p. B-17) to the total shift in Celsius and convert the
resulting standard deviation to the requested output unit.

## Installation

To install the development version from
[GitHub](https://github.com/gglee4ai/rpvetc), run:

``` r
# install.packages("devtools")
devtools::install_github("gglee4ai/rpvetc")
```

## Usage

Enter compositions in wt%, fluence in n/cm² and flux in n/cm²/s. Use
`temperature_unit` for irradiation temperature and `output_unit` for
temperature differences. Both default to Celsius. A change of 10 °C
equals a change of 18 °F. The fluence factor (FF) is dimensionless.

### Choosing a historical correlation

These models return the transition temperature shift (TTS) by default.
Use `output = "CF"` for the chemistry factor or `output = "FF"` for the
fluence factor. Their product gives TTS.

| Function | Product form | Meaning of `output = "SD"` |
|----|----|----|
| `Guthrie_1982()` | One common equation, omit `product_form` | Unavailable |
| `Guthrie_1983()`, `Guthrie_1984()` | Plate or weld | Published residual SD |
| `Odette_1984()` | Base or weld | Unavailable |
| `Randall_1986_Guthrie()`, `Randall_1986_Odette()` | Base or weld | SD quoted by Randall |
| `RG199R2_1988()` | Base or weld | Nominal shift SD before the margin cap |

Use `"W"` for welds. For these correlations, `"B"`, `"P"` and `"F"`
select the same base metal or plate equation. Randall’s rounded
coefficients can give different predictions from the original 1984
equations.

### Example: Computing TTS using ASTM E900-15e2

This example demonstrates how to use the `ASTM_E900_15` function to
estimate the **TTS (TTS1 + TTS2)** for a plate material:

``` r
library(rpvetc)

# Compute TTS for a plate material under neutron irradiation
ASTM_E900_15(
  product_form = "P", Cu = 0.2, Ni = 0.18, Mn = 1.36,
  P = 0.012, temperature = 290, fluence = 2.56894e18
)
#> [1] 31.74372
```

### Example: Considering Flux Effects in TTS Calculation

The following example uses `E900_15_flux` to compute TTS while
incorporating flux effects:

``` r
E900_15_flux(
  product_form = "P", Cu = 0.2, Ni = 0.18, Mn = 1.36,
  P = 0.012, temperature = 290, fluence = 2.56894e18, flux = 1e13
)
#> [1] 31.81079
```

### Example: Using Regulatory Guide 1.99 Rev. 2

`RG199R2_1988()` returns TTS by default and also supports CF, FF and
nominal SD. Use `RG199R2_fluence()` to calculate fluence at a depth in
inches from the inner wetted surface. Both fluences are in n/cm².

``` r
fluence <- RG199R2_fluence(1e19, depth_in = c(0, 1, 2))
RG199R2_1988("W", Cu = 0.2, Ni = 0.6, fluence = fluence)
#> [1] 88.88889 82.90419 76.93655
```

For the margin, supply CF, shift SD and initial reference temperature SD
in the same input unit. The default `sd_initial = 0` preserves the
shift-only margin. Only the shift SD is capped at half the predicted
TTS.

``` r
cf <- RG199R2_P11("W", Cu = 0.2, Ni = 0.6)
sd_shift <- RG199R2_P11("W", output = "SD")
RG199R2_TTS(cf, fluence, sd_shift, output = "Margin", sd_initial = 5)
#> [1] 32.67876 32.67876 32.67876
```

For surveillance data from one material, `RG199R2_P21()` fits CF through
the origin using measured shifts and their fluence factors. With
`output = "SD"` it checks the maximum absolute residual against the
nominal SD. It returns half the nominal SD up to that limit and the full
SD above it. Assess the other credibility criteria separately.

## Model References

- **NUREG/CR-2805, Vol. 2 (1982)**
- **HEDL-SA-3011 (1983)**
- **NUREG/CR-3391, Vol. 2 (April 1984)**
- **EPRI NP-3319 (1984)**
- **Randall (1986), Basis for Revision 2 of Regulatory Guide 1.99,
  p. 153**
- **Regulatory Guide 1.99 Rev. 2 (1988)**
- **ASTM E900-15e2 (2015)**
- **MRP-462 (2021)**

For more details on each model, refer to the corresponding
documentation.

## License

This package is licensed under the MIT License.

------------------------------------------------------------------------
