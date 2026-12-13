# Retrieve person object after running createShinyGUI

This function returns a suitable person object identical to the result
returned by
[`mirtCAT`](https://philchalmers.github.io/mirtCAT/reference/mirtCAT.md),
and is only required when the GUI is launched by the
[`createShinyGUI`](https://philchalmers.github.io/mirtCAT/reference/createShinyGUI.md)
method.

## Usage

``` r
getPerson()
```

## References

Chalmers, R., P. (2012). mirt: A Multidimensional Item Response Theory
Package for the R Environment. *Journal of Statistical Software, 48*(6),
1-29. [doi:10.18637/jss.v048.i06](https://doi.org/10.18637/jss.v048.i06)

Chalmers, R. P. (2016). Generating Adaptive and Non-Adaptive Test
Interfaces for Multidimensional Item Response Theory Applications.
*Journal of Statistical Software, 71*(5), 1-39.
[doi:10.18637/jss.v071.i05](https://doi.org/10.18637/jss.v071.i05)

## See also

[`mirtCAT`](https://philchalmers.github.io/mirtCAT/reference/mirtCAT.md),
[`mirtCAT_preamble`](https://philchalmers.github.io/mirtCAT/reference/mirtCAT_preamble.md),
[`createShinyGUI`](https://philchalmers.github.io/mirtCAT/reference/createShinyGUI.md)

## Author

Phil Chalmers <rphilip.chalmers@gmail.com>

## Examples

``` r
if (FALSE) { # \dontrun{

mirtCAT_preamble(df=df)
runApp(createShinyGUI(), port = 8000)

person <- getPerson()
summary(person)
} # } 
```
