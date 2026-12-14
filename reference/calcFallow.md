# calcFallow

Returns fallow land as calculated in calcCroparea: the residual between
cropland of calcLanduseInitialisation and physical croparea (LandInG).

## Usage

``` r
calcFallow(cellular = FALSE)
```

## Arguments

- cellular:

  TRUE for cellular outputs

## Value

MAgPIE object containing fallow land in Mha

## See also

[`readLandInG`](readLandInG.md)

## Author

David Hoetten, Felicitas Beier, Benjamin Bodirsky

## Examples

``` r
if (FALSE) { # \dontrun{
calcOutput("Fallow")
} # }
```
