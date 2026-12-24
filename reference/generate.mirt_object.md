# Generate a mirt object from population parameters

This function generates a `mirt` object from known population
parameters, which is then passed to
[`mirtCAT`](https://philchalmers.github.io/mirtCAT/reference/mirtCAT.md)
for running CAT applications.

## Usage

``` r
generate.mirt_object(
  parameters,
  itemtype,
  latent_means = NULL,
  latent_covariance = NULL,
  key = NULL,
  min_category = rep(0L, length(itemtype)),
  K = NULL,
  item_args = list(),
  spline_args = list(),
  customItems = NULL
)
```

## Arguments

- parameters:

  a matrix or data.frame of parameters corresponding to the model
  definitions listed in
  [`mirt`](https://philchalmers.github.io/mirt/reference/mirt.html).
  Each row represents a unique item, while the column names correspond
  to the respective parameter names. If a parameter is not relevant for
  a particular item/row then use `NA`'s as placeholders.

  The names are those used by `mirt` for the respective `itemtype`,
  which can be seen with `mirt(..., pars = 'values')` or
  [`coef()`](https://rdrr.io/r/stats/coef.html) (e.g., `'grsm'` uses
  `a1, b1, b2, ..., c`). Slopes that are missing for an item are set to
  0 if the item has other slopes, `g`, `u`, `c`, and `logS` are set to
  values where they have no effect, and parameters that `mirt` fixes for
  identification (e.g., the `ak` values in `'gpcm'`) are left as they
  are. An error is thrown if any other parameter is missing

- itemtype:

  a character vector indicating the type of item with which the
  parameters refer. See the `itemtype` argument in
  [`mirt`](https://philchalmers.github.io/mirt/reference/mirt.html). All
  itemtypes are supported except for `'lca'` and `'crm'`, though note
  that
  [`mirtCAT`](https://philchalmers.github.io/mirtCAT/reference/mirtCAT.md)
  does not accept all of the remaining types (e.g., `'ULL'` and the
  count models). If only a single value is provided then all items types
  will be assumed identical

- latent_means:

  (optional) a numeric vector used to define the population latent mean
  structure. By default the mean structure is centered at a 0 vector

- latent_covariance:

  (optional) a matrix used to define the population variance-covariance
  structure between the latent traits. By default the relationship is
  assumed to be orthogonal standard normal (i.e., an identity matrix)

- key:

  scoring key required for nested-logit models, and used by `'mcm'`
  items. The values refer to the observed responses, and therefore start
  at `min_category`. See
  [`mirt`](https://philchalmers.github.io/mirt/reference/mirt.html) for
  details

- min_category:

  the value representing the lowest category index. By default this is
  0, therefore the response suitable for the first category is 0, second
  is 1, and so on up to `K - 1`

- K:

  (optional) an integer vector, or single value, indicating the number
  of response categories for each item. By default this is determined
  from the names of the supplied parameters, and is therefore only
  required when these do not depend on the number of categories (e.g.,
  `'btm'`, count, and user-defined items). `NA`s can be used for the
  other items

- item_args:

  a list of additional options for the items, passed to
  [`mirt`](https://philchalmers.github.io/mirt/reference/mirt.html)
  (e.g., `list(monopoly.k = 2)`). Items are named `'Item.1'`,
  `'Item.2'`, and so on. Rating scale items are placed in their own
  blocks unless `grsm.block` or `rsm.block` are supplied

- spline_args:

  a named list of options for the spline items, passed to
  [`mirt`](https://philchalmers.github.io/mirt/reference/mirt.html).
  Uses the same item names as `item_args`

- customItems:

  a named list of items created by
  [`createItem`](https://philchalmers.github.io/mirt/reference/createItem.html),
  where the names are used in `itemtype`. Parameters that are not
  supplied use the values stored in these objects

## References

Chalmers, R., P. (2012). mirt: A Multidimensional Item Response Theory
Package for the R Environment. *Journal of Statistical Software, 48*(6),
1-29. [doi:10.18637/jss.v048.i06](https://doi.org/10.18637/jss.v048.i06)

Chalmers, R. P. (2016). Generating Adaptive and Non-Adaptive Test
Interfaces for Multidimensional Item Response Theory Applications.
*Journal of Statistical Software, 71*(5), 1-39.
[doi:10.18637/jss.v071.i05](https://doi.org/10.18637/jss.v071.i05)

## See also

[`mirt`](https://philchalmers.github.io/mirt/reference/mirt.html),
[`mirtCAT`](https://philchalmers.github.io/mirtCAT/reference/mirtCAT.md),
[`generate_pattern`](https://philchalmers.github.io/mirtCAT/reference/generate_pattern.md)

## Author

Phil Chalmers <rphilip.chalmers@gmail.com>

## Examples

``` r
if (FALSE) { # \dontrun{

### build a unidimensional test with all 3PL items

nitems <- 50
a1 <- rlnorm(nitems, .2,.2)
d <- rnorm(nitems)
g <- rbeta(nitems, 20, 80)

pars <- data.frame(a1=a1, d=d, g=g)
head(pars)

obj <- generate.mirt_object(pars, '3PL')
coef(obj, simplify = TRUE)
plot(obj, type = 'trace')

### build a two-dimensional test  
## all graded items with 5 response categories

nitems <- 30
as <- matrix(rlnorm(nitems*2, .2, .2), nitems)
diffs <- t(apply(matrix(runif(nitems*4, .3, 1), nitems), 1, cumsum)) 
diffs <- -(diffs - rowMeans(diffs)) 
ds <- diffs + rnorm(nitems)
pars2 <- data.frame(as, ds)
colnames(pars2) <- c('a1', 'a2', paste0('d', 1:4))
head(pars2)

obj <- generate.mirt_object(pars2, 'graded')
coef(obj, simplify = TRUE)

### unidimensional mixed-item test

library(plyr)
pars3 <- rbind.fill(pars, pars2) #notice the NA's where parameters do not exist
obj <- generate.mirt_object(pars3, itemtype = c(rep('2PL', 50), rep('graded', 30)))
coef(obj)
itemplot(obj, 51)
itemplot(obj, 1, drop.zeros=TRUE)

### graded rating scale items with different numbers of categories

pars4 <- data.frame(a1 = c(1, 1.2, .8), b1 = c(1, .5, 1.5), b2 = c(-1, -.5, 0), 
                    b3 = c(NA, NA, -1))
obj <- generate.mirt_object(pars4, itemtype = 'grsm')
coef(obj)

} # }
```
