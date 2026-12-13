# 7. Multidimensional CATs

When an item bank measures several correlated traits, a multidimensional
CAT (MCAT) can borrow strength across dimensions: a response to an item
measuring one trait is informative about the others through their
correlation and through items that load on more than one trait. In
`mirtCAT` an MCAT requires only a multidimensional `mo` object and a
selection criterion suited to several dimensions; everything else from
the previous tutorials (stopping rules, constraints, custom functions,
and simulations) carries over.

``` r

library(mirtCAT)
```

## A two-dimensional item bank

The bank below measures two correlated traits (\\r = 0.5\\). Items 1-40
measure the first trait and items 41-80 the second, while ten items in
each half also load on the other trait.

``` r

set.seed(5)
nitems <- 80
a <- matrix(0, nitems, 2)
a[1:40, 1] <- rlnorm(40, .2, .3)
a[41:80, 2] <- rlnorm(40, .2, .3)
a[c(1:10, 41:50), ] <- rlnorm(40, .2, .3)   # within-item multidimensional
pars <- data.frame(a1 = a[,1], a2 = a[,2], d = rnorm(nitems))

sigma <- matrix(c(1, .5, .5, 1), 2)
mo <- generate.mirt_object(pars, itemtype = '2PL', latent_covariance = sigma)
coef(mo, simplify = TRUE)$cov
#>     F1  F2
#> F1 1.0 0.5
#> F2 0.5 1.0
```

The `latent_covariance` (and optionally `latent_means`) inputs define
the population distribution, which serves as the prior for the Bayesian
estimators and the posterior-weighted criteria. When the bank is
calibrated from data instead, an exploratory or confirmatory model
estimated with
[`mirt()`](https://philchalmers.github.io/mirt/reference/mirt.html) is
passed as `mo` in the same way, as long as it is a single-group model.

Response patterns are generated from a matrix of true values with one
column per dimension.

``` r

N <- 50
Theta <- matrix(rnorm(N * 2), N) %*% chol(sigma)
pats <- generate_pattern(mo, Theta = Theta)
```

## Selection criteria for MCATs

Fisher information becomes a matrix in the multidimensional case, so a
criterion must reduce it to a single number. The available rules are

| `criteria` | Rule |
|----|----|
| `'Drule'` | maximize the determinant of the (test plus candidate item) information matrix |
| `'Trule'` | maximize the (weighted) trace of the information matrix |
| `'Arule'` | minimize the (weighted) trace of the asymptotic covariance matrix |
| `'Erule'` | maximize the smallest eigenvalue of the information matrix |
| `'Wrule'` | maximize the weighted information |
| `'DPrule'`, `'TPrule'`, `'APrule'`, `'EPrule'`, `'WPrule'` | the same rules including the prior (posterior information) |
| `'KL'`, `'KLn'` | Kullback-Leibler divergence |

The weights used by the T-, A-, and W-rules are set with
`design$weights` (equal by default), which is useful when one trait
matters more than the other. The posterior versions add the inverse of
the prior covariance matrix to the information, which tends to give more
stable selections early in the test when the information matrix is
nearly singular.

The default stopping rule applies `min_SEM` to every dimension; a vector
gives different targets per dimension.

``` r

res <- mirtCAT(mo = mo, local_pattern = pats[1, ], criteria = 'DPrule',
               design = list(min_SEM = c(0.4, 0.4), max_items = 40))
print(res)
#>  n.items.answered   Theta_1    Theta_2 SE.Theta_1 SE.Theta_2
#>                15 0.2357145 -0.3697289   0.345149   0.396204
plot(res)
```

![](multidimensional_files/figure-html/unnamed-chunk-4-1.png)

``` r

crits <- c('Drule', 'DPrule', 'Trule', 'Arule', 'Erule')
out <- t(sapply(crits, function(cr){
    r <- mirtCAT(mo = mo, local_pattern = pats, criteria = cr,
                 design = list(min_SEM = 0.4, max_items = 40), progress = FALSE)
    est <- t(sapply(r, function(x) x$thetas))
    c(length = mean(sapply(r, function(x) length(x$items_answered))),
      RMSE_1 = sqrt(mean((est[,1] - Theta[,1])^2)),
      RMSE_2 = sqrt(mean((est[,2] - Theta[,2])^2)))
}))
round(out, 3)
#>        length RMSE_1 RMSE_2
#> Drule   20.62  0.398  0.412
#> DPrule  20.86  0.388  0.438
#> Trule   24.78  0.374  0.385
#> Arule   19.88  0.422  0.439
#> Erule   21.12  0.452  0.470
```

## Weighting the dimensions

Suppose the first trait is the primary target and the second is of
secondary interest. Up- weighting the first dimension in the trace-based
rules shifts selection towards items that measure it, while a
dimension-specific `min_SEM` ensures the test continues until the
primary trait is measured precisely.

``` r

res_w <- mirtCAT(mo = mo, local_pattern = pats, criteria = 'Trule',
                 design = list(weights = c(0.8, 0.2), min_SEM = c(0.3, 0.5),
                               max_items = 40), progress = FALSE)
items <- unlist(lapply(res_w, function(x) x$items_answered))
prop.table(table(factor(items > 40, labels = c('trait 1 items', 'trait 2 items'))))
#> 
#> trait 1 items trait 2 items 
#>     0.7762335     0.2237665
round(colMeans(t(sapply(res_w, function(x) x$SE_thetas))), 3)
#> [1] 0.305 0.464
```

## Multi-unidimensional (blocked) MCATs

Some programs prefer that respondents complete all the items for one
scale before moving to the next, while still scoring with the
multidimensional model so that information is shared across scales. This
is achieved with a `customNextItem()` function that restricts the
candidate items with the `subset` argument of
[`findNextItem()`](https://philchalmers.github.io/mirtCAT/reference/findNextItem.md).
Below, the first block of (at most) 12 items is drawn from the trait 1
items, and the second block from the trait 2 items, each selected with
the D-rule.

``` r

block1 <- 1:40
block2 <- 41:80

blocked <- function(design, person, test){
    answered <- na.omit(extract.mirtCAT(person, 'items_answered'))
    n1 <- sum(answered %in% block1)
    n2 <- sum(answered %in% block2)
    if(n1 < 12L)
        return(findNextItem(person = person, design = design, test = test,
                            criteria = 'DPrule', subset = block1))
    if(n2 < 12L)
        return(findNextItem(person = person, design = design, test = test,
                            criteria = 'DPrule', subset = block2))
    NA
}

res_b <- mirtCAT(mo = mo, local_pattern = pats[1, ],
                 design = list(customNextItem = blocked))
res_b$items_answered
#>  [1]  1  7  2 33  5 11 23  6 34 36 32 27 42 77 43 62 51 46 44 75 64 48 52 53
print(res_b)
#>  n.items.answered   Theta_1    Theta_2 SE.Theta_1 SE.Theta_2
#>                24 -0.529248 -0.1164226  0.3329215  0.3376723
```

Because the model includes the correlation between traits, the second
trait’s standard error already decreases during the first block, before
any of its own items have been given.

``` r

round(head(res_b$thetas_SE_history, 14), 3)
#>       Theta_1 Theta_2
#>  [1,]   1.000   1.000
#>  [2,]   0.850   0.910
#>  [3,]   0.584   0.773
#>  [4,]   0.614   0.660
#>  [5,]   0.553   0.666
#>  [6,]   0.551   0.645
#>  [7,]   0.526   0.657
#>  [8,]   0.464   0.648
#>  [9,]   0.464   0.621
#> [10,]   0.440   0.628
#> [11,]   0.406   0.618
#> [12,]   0.379   0.609
#> [13,]   0.355   0.600
#> [14,]   0.352   0.513
```

## Inspecting multidimensional criteria

As in the unidimensional case, the full set of criterion values can be
inspected with
[`computeCriteria()`](https://philchalmers.github.io/mirtCAT/reference/computeCriteria.md).
For MCATs `info_mats = TRUE` returns the information matrix that each
candidate item would produce in combination with the items already
administered, which is helpful when writing custom selection rules.

``` r

CATdesign <- mirtCAT(mo = mo, criteria = 'Drule', design_elements = TRUE)
head(round(computeCriteria(CATdesign, criteria = 'Drule'), 3))
#> 1 2 3 4 5 6 
#> 0 0 0 0 0 0
computeCriteria(CATdesign, criteria = 'Drule', info_mats = TRUE)[[1]]
#>           [,1]       [,2]
#> [1,] 0.3634856 0.17201794
#> [2,] 0.1720179 0.08140672
```

Note that before any item has been administered all D-rule values are 0:
the information matrix of a single item has rank one, so its determinant
vanishes. The first selections under the D-rule are therefore
effectively arbitrary, which is one reason to prefer the posterior
version (`'DPrule'`), a fixed `start_item`, or a short `preCAT` block in
MCATs.

## Notes

- Bi-factor and other higher-dimensional models work the same way,
  although the cost of the integration-based estimators (EAP) and
  criteria grows quickly with the number of dimensions; MAP estimation
  and the information-based rules remain fast.
- The SPRT classification scheme is currently limited to unidimensional
  models, while the confidence interval scheme (`classify`,
  `classify_CI`) accepts one cut-score per dimension.
