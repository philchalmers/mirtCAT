# 2. Item selection and ability estimation

An adaptive test alternates between two steps: estimate the respondent’s
latent trait from the responses collected so far, then select the item
that is most useful given that estimate. In `mirtCAT` the first step is
controlled by the `method` argument and the second by the `criteria`
argument. This tutorial describes both, shows how to control the very
first item(s) through `start_item` and `preCAT`, and then demonstrates
how to step through a session manually with
[`findNextItem()`](https://philchalmers.github.io/mirtCAT/reference/findNextItem.md),
[`computeCriteria()`](https://philchalmers.github.io/mirtCAT/reference/computeCriteria.md),
and
[`updateDesign()`](https://philchalmers.github.io/mirtCAT/reference/updateDesign.md).

``` r

library(mirtCAT)

set.seed(1)
nitems <- 40
pars <- data.frame(a1 = rlnorm(nitems, .2, .3), d = rnorm(nitems))
mo <- generate.mirt_object(pars, itemtype = '2PL')

# a single simulee with true theta = 1
pat <- generate_pattern(mo, Theta = 1)
```

## Item selection criteria

The `criteria` argument determines which of the remaining items is
administered next. The options for unidimensional tests are

| `criteria` | Description |
|----|----|
| `'seq'` | Administer items in the order they appear in the bank (default) |
| `'random'` | Randomly select from the remaining items |
| `'MI'` | Maximum Fisher information at the current estimate |
| `'MEPV'` | Minimum expected posterior variance |
| `'MLWI'`, `'MPWI'` | Maximum likelihood-weighted and posterior-weighted information |
| `'MEI'` | Maximum expected information |
| `'KL'`, `'KLn'` | Point-wise Kullback-Leibler divergence (with `KLn` widening the interval by \\\sqrt{n}\\) |
| `'IKL'`, `'IKLP'`, `'IKLn'`, `'IKLPn'` | Integration-based Kullback-Leibler criteria, with (`P`) and without prior weighting |

The multidimensional rules (`'Drule'`, `'Trule'`, `'Arule'`, `'Erule'`,
`'Wrule'`, and their posterior-weighted versions) are covered in the
*Multidimensional CATs* tutorial. `'seq'` and `'random'` do not require
a model, and are therefore also available for plain questionnaires.

Below, the same response pattern is administered using several criteria.
Each session stops once \\SE(\hat\theta) \< 0.4\\, so the number of
items required gives a rough sense of how efficient each criterion is
for this simulee.

``` r

crits <- c('seq', 'random', 'MI', 'MEPV', 'MLWI', 'MPWI', 'MEI', 'KL')
out <- t(sapply(crits, function(cr){
    res <- mirtCAT(mo = mo, local_pattern = pat, criteria = cr,
                   design = list(min_SEM = 0.4))
    c(n_items = length(res$items_answered), theta = res$thetas,
      SE = res$SE_thetas)
}))
round(out, 3)
#>        n_items theta    SE
#> seq         26 1.074 0.374
#> random      29 1.474 0.396
#> MI          22 1.304 0.379
#> MEPV        22 1.304 0.379
#> MLWI        23 1.307 0.379
#> MPWI        23 1.318 0.376
#> MEI         22 1.304 0.379
#> KL          22 1.304 0.379
```

The adaptive criteria all require far fewer items than the non-adaptive
orderings. Of course, a single simulee says little about the general
behaviour of a criterion; the *Monte Carlo simulations* tutorial shows
how to compare designs over many simulees.

## Ability estimation methods

After each response the latent trait estimate is updated with
[`mirt::fscores()`](https://philchalmers.github.io/mirt/reference/fscores.html),
using the estimator given in `method`:

- `'MAP'` (default): maximum a posteriori
- `'EAP'`: expected a posteriori
- `'ML'`: maximum likelihood
- `'WLE'`: weighted likelihood estimation
- `'fixed'`: keep the estimate fixed at the starting value (useful in
  pre-test blocks)

Maximum likelihood estimates do not exist when all responses are in the
lowest or highest category, which is always the case after the first
response. When `method = 'ML'` the estimator therefore temporarily falls
back to MAP until the response pattern shows some variability.
Additional arguments to
[`fscores()`](https://philchalmers.github.io/mirt/reference/fscores.html),
such as a different number of quadrature points or theta limits, can be
passed through `mirtCAT(...)` or the `design` list (`quadpts`,
`theta_range`).

``` r

methods <- c('MAP', 'EAP', 'ML', 'WLE')
hist <- lapply(methods, function(m){
    res <- mirtCAT(mo = mo, local_pattern = pat, criteria = 'MI', method = m,
                   design = list(min_SEM = 0.4))
    data.frame(method = m, item = seq_len(nrow(res$thetas_history)) - 1,
               theta = res$thetas_history[,1])
})
hist <- do.call(rbind, hist)
lattice::xyplot(theta ~ item, groups = method, data = hist, type = 'b',
                auto.key = list(space = 'right'), abline = list(h = 1, lty = 2),
                xlab = 'Items administered', ylab = expression(hat(theta)))
```

![](selection-estimation_files/figure-html/unnamed-chunk-3-1.png)

Because the Bayesian estimators shrink toward the prior mean they tend
to move more slowly early in the test, while ML and WLE are less biased
but more variable with few items.

## The first item(s)

### `start_item`

By default the first item in the bank is administered first. A different
item can be given by number, or a selection criterion can be supplied as
a character string, in which case the first item is selected using that
criterion at the starting value `design$thetas.start` (default 0).

``` r

res1 <- mirtCAT(mo = mo, local_pattern = pat, criteria = 'MI', start_item = 'MI',
                design = list(min_SEM = 0.4))
res2 <- mirtCAT(mo = mo, local_pattern = pat, criteria = 'MI', start_item = 'MI',
                design = list(min_SEM = 0.4, thetas.start = 1.5))
head(res1$items_answered)
#> [1]  4 11 18 40 25  5
head(res2$items_answered)
#> [1] 18 40 25  5 27 34
```

Note that using `start_item = 'MI'` with a common starting value means
every respondent receives the same first item; the `random` option
(`start_item = 'random'`) or the exposure control methods in the
*Content balancing, exposure control, and constraints* tutorial can be
used to avoid this. For off-line runs with several response patterns, a
vector of starting items may be supplied, one per row of
`local_pattern`.

### Pre-CAT blocks

A `preCAT` list defines an initial block of items administered with its
own selection criterion and estimator before the main CAT begins. A
common choice is to administer a few random items scored with EAP, and
then switch to ML estimation once the response pattern contains both
correct and incorrect responses.

``` r

res_pre <- mirtCAT(mo = mo, local_pattern = pat, criteria = 'MI', method = 'ML',
                   preCAT = list(min_items = 2, max_items = 5, criteria = 'random',
                                 method = 'EAP', response_variance = TRUE),
                   design = list(min_SEM = 0.4))
print(res_pre)
#>  n.items.answered  Theta_1 SE.Theta_1 True.Theta_1
#>                27 1.394584  0.3981843            1
head(res_pre$items_answered)
#> [1]  1 39 11 18 25 27
```

With `response_variance = TRUE` the pre-CAT block terminates as soon as
there is variability in the responses (but only after `min_items` items,
and never after more than `max_items`).

The items in this block come from the item bank and count towards the
ability estimate. To let respondents practise with items that do not
count, see `preCAT$tutorial` in the *Customizing the graphical user
interface* tutorial.

## Under the hood: stepping through a CAT

To understand (or debug) a design it is often useful to run a session
manually. Passing `design_elements = TRUE` returns the internal
`person`, `test`, and `design` objects instead of running the session.
These can then be passed to

- [`computeCriteria()`](https://philchalmers.github.io/mirtCAT/reference/computeCriteria.md):
  the selection criterion evaluated for every item (larger is always
  better; minimization criteria such as MEPV are negated),
- [`findNextItem()`](https://philchalmers.github.io/mirtCAT/reference/findNextItem.md):
  the next item to administer,
- [`updateDesign()`](https://philchalmers.github.io/mirtCAT/reference/updateDesign.md):
  add a response to the session and update the ability estimate.

``` r

CATdesign <- mirtCAT(mo = mo, criteria = 'MI', start_item = 'MI',
                     design_elements = TRUE)
crit <- computeCriteria(CATdesign, criteria = 'MI')
head(round(crit, 3))
#>     1     2     3     4     5     6 
#> 0.254 0.410 0.201 0.900 0.405 0.202
(item <- findNextItem(CATdesign))
#> [1] 4
which.max(crit)
#> 4 
#> 4
```

Suppose this item is answered correctly.
[`updateDesign()`](https://philchalmers.github.io/mirtCAT/reference/updateDesign.md)
records the response (coded from 0 to K-1) and re-estimates \\\theta\\.

``` r

CATdesign <- updateDesign(CATdesign, new_item = item, new_response = 1)
extract.mirtCAT(CATdesign$person, 'thetas')
#>             F1
#> [1,] 0.4045063
findNextItem(CATdesign)
#> [1] 11
```

The `all_index = TRUE` input returns all candidate items ordered from
best to worst, and the `criteria` input can be used to see what an
alternative criterion would choose at the same point in the session.

``` r

head(findNextItem(CATdesign, all_index = TRUE))
#> [1] 11 18 39 31 40 22
findNextItem(CATdesign, criteria = 'MEPV')
#> [1] 18
```

Continuing the process, the history of the session is stored in the
`person` object (`items_answered` is padded with `NA`s for the items not
yet administered).

``` r

CATdesign <- updateDesign(CATdesign, new_item = findNextItem(CATdesign),
                          new_response = 0)
na.omit(extract.mirtCAT(CATdesign$person, 'items_answered'))
#> [1]  4 11
#> attr(,"na.action")
#>  [1]  3  4  5  6  7  8  9 10 11 12 13 14 15 16 17 18 19 20 21 22 23 24 25 26 27
#> [26] 28 29 30 31 32 33 34 35 36 37 38 39 40
#> attr(,"class")
#> [1] "omit"
extract.mirtCAT(CATdesign$person, 'thetas_history')
#>              F1
#> [1,]  0.0000000
#> [2,]  0.4045063
#> [3,] -0.1521564
extract.mirtCAT(CATdesign$person, 'thetas_SE_history')
#>          SE_F1
#> [1,] 1.0000000
#> [2,] 0.7823925
#> [3,] 0.5895948
```

This manual interface is also useful when the CAT engine should be
embedded in some other software, where `mirtCAT` only needs to report
the next item and the current estimates. The same functions are used
inside the `customNextItem()` functions described in the *Customizing
the CAT algorithm* tutorial.

## Polytomous items

Nothing changes for polytomous models other than the model object
itself. Below a graded response model bank is defined from population
parameters (note that the intercepts must be decreasing), and
administered using MEPV with EAP scoring.

``` r

set.seed(2)
nitems_gr <- 20
d <- t(apply(matrix(rnorm(nitems_gr * 3), nitems_gr), 1, sort, decreasing = TRUE))
gpars <- data.frame(a1 = rlnorm(nitems_gr, .2, .3), d1 = d[,1] + 1,
                    d2 = d[,2], d3 = d[,3] - 1)
mo_gr <- generate.mirt_object(gpars, itemtype = 'graded')
pat_gr <- generate_pattern(mo_gr, Theta = -0.5)
pat_gr[1:10]
#>  [1] 2 2 0 2 1 2 0 3 0 1

res_gr <- mirtCAT(mo = mo_gr, local_pattern = pat_gr, criteria = 'MEPV',
                  start_item = 'MI', method = 'EAP', design = list(min_SEM = 0.4))
print(res_gr)
#>  n.items.answered    Theta_1 SE.Theta_1 True.Theta_1
#>                 9 -0.3587388  0.3878431         -0.5
```
