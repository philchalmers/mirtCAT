# 6. Customizing the CAT algorithm

The built-in options cover the most common CAT designs, but research and
operational programs frequently need something slightly different.
`mirtCAT` exposes three hooks in the `design` list that replace parts of
the algorithm with user-defined R functions:

| `design` element | Replaces | Returns |
|----|----|----|
| `customNextItem` | item selection | the next item number, or `NA` to stop |
| `customUpdateThetas` | ability estimation | nothing, or a named list stored in `person$state` |
| `customStop` | (or adds to) the stopping rules | `TRUE` to stop |

All three have the signature `function(design, person, test)`. Within a
session the order of operations after each response is: update the
estimates (`customUpdateThetas`, or `method`), check the stopping rules
(including `customStop`), and, if the session continues, select the next
item (`customNextItem`, or `criteria`). `customStop` was covered in the
*Stopping rules and classification* tutorial; this tutorial focuses on
the other two.

``` r

library(mirtCAT)

set.seed(321)
nitems <- 60
pars <- data.frame(a1 = rlnorm(nitems, .2, .3), d = rnorm(nitems, 0, 1.25))
mo <- generate.mirt_object(pars, itemtype = '2PL')
pats <- generate_pattern(mo, Theta = matrix(c(-1, 0.4, 1.2)))
```

## Accessing the internal objects

The `design`, `person`, and `test` arguments are the internal objects
that drive the session. Their contents are obtained with
[`extract.mirtCAT()`](https://philchalmers.github.io/mirtCAT/reference/extract.mirtCAT.md);
see
[`?extract.mirtCAT`](https://philchalmers.github.io/mirtCAT/reference/extract.mirtCAT.md)
for the full list. The most useful elements are

- `person`: `'thetas'`, `'thetas_SE'`, `'responses'`,
  `'items_answered'`, `'items_in_bank'` (the items still available),
  `'thetas_history'`, `'ID'`, and `'state'`,
- `design`: `'min_items'`, `'max_items'`, `'test_properties'`, and
  `'person_properties'`,
- `test`: `'mo'`, the `mirt` model, from which
  [`mirt::extract.mirt()`](https://philchalmers.github.io/mirt/reference/extract.mirt.html)
  and
  [`mirt::extract.item()`](https://philchalmers.github.io/mirt/reference/extract.item.html)
  can obtain further information.

The easiest way to explore these objects is to place a call to
[`browser()`](https://rdrr.io/r/base/browser.html) inside a custom
function and run a single off-line session.

``` r

explore <- function(design, person, test){
    browser()
    findNextItem(person = person, design = design, test = test)
}
res <- mirtCAT(mo = mo, local_pattern = pats[1, ], criteria = 'MI',
               design = list(customNextItem = explore))
```

## Custom item selection

### Reproducing a built-in criterion

As a first example, the following function reproduces `criteria = 'MI'`
by computing the item information at the current estimate for each
remaining item.

``` r

myMI <- function(design, person, test){
    mo <- extract.mirtCAT(test, 'mo')
    theta <- extract.mirtCAT(person, 'thetas')
    available <- extract.mirtCAT(person, 'items_in_bank')
    info <- sapply(available, function(i) iteminfo(extract.item(mo, i), Theta = theta))
    available[which.max(info)]   # map back to the item's location in the bank
}

res_custom <- mirtCAT(mo = mo, local_pattern = pats[2, ],
                      design = list(customNextItem = myMI, min_SEM = 0.35))
res_MI <- mirtCAT(mo = mo, local_pattern = pats[2, ], criteria = 'MI',
                  design = list(min_SEM = 0.35))
rbind(custom = head(res_custom$items_answered, 10),
      MI = head(res_MI$items_answered, 10))
#>        [,1] [,2] [,3] [,4] [,5] [,6] [,7] [,8] [,9] [,10]
#> custom    1   14   59   34   12   49   38   23   21     7
#> MI        1   14   59   34   12   49   38   23   21     7
```

When writing a custom function remember that
[`which.max()`](https://rdrr.io/r/base/which.min.html) returns a
position within the *remaining* items, which must be mapped back to the
item number in the bank (as done above). Most custom selection functions
can also delegate to the internal machinery with
`findNextItem(person = person, design = design, test = test, ...)` and
`computeCriteria(...)`, which accept the same `criteria` options as
[`mirtCAT()`](https://philchalmers.github.io/mirtCAT/reference/mirtCAT.md)
along with a `subset` argument restricting the candidate items.

### Selecting at a cut-score

For classification tests (see *Stopping rules and classification*) a
common alternative is to choose items that are informative at the
cut-score rather than at the current estimate. This is a one-line
change.

``` r

cutMI <- function(design, person, test){
    mo <- extract.mirtCAT(test, 'mo')
    available <- extract.mirtCAT(person, 'items_in_bank')
    info <- sapply(available, function(i) iteminfo(extract.item(mo, i), Theta = 0))
    available[which.max(info)]
}

cls <- function(customNextItem = NULL, criteria = 'seq')
    mirtCAT(mo = mo, local_pattern = pats, criteria = criteria,
            design = list(classify = 0, classify_CI = 0.95, min_SEM = 0.1,
                          customNextItem = customNextItem), progress = FALSE)
res_cut <- cls(cutMI)
res_est <- cls(criteria = 'MI')
rbind(cut_score = sapply(res_cut, function(x) length(x$items_answered)),
      estimate = sapply(res_est, function(x) length(x$items_answered)))
#>           [,1] [,2] [,3]
#> cut_score    8   45    6
#> estimate     5   38    4
```

Whether selecting at the cut-score actually shortens the test depends on
the bank and on the classification rule; for this bank it does not,
which is exactly the kind of question the simulation tools in the *Monte
Carlo simulations* tutorial are designed to answer before a design is
adopted.

### Multi-stage designs and blocks

A custom function can change its behaviour as the test progresses. Below
the first five items are drawn at random from a set of items of medium
difficulty (a “routing” stage), and thereafter the most informative item
is selected from the remaining bank, with the test stopping after 15
items.

``` r

b <- -pars$d / pars$a1
routing <- which(abs(b) < 0.5)

multistage <- function(design, person, test){
    n <- sum(!is.na(extract.mirtCAT(person, 'items_answered')))
    if(n >= 15L) return(NA)
    if(n < 5L){
        available <- intersect(routing, extract.mirtCAT(person, 'items_in_bank'))
        return(available[sample.int(length(available), 1L)])
    }
    findNextItem(person = person, design = design, test = test, criteria = 'MI')
}

res_ms <- mirtCAT(mo = mo, local_pattern = pats, start_item = sample(routing, 1),
                  design = list(customNextItem = multistage), progress = FALSE)
res_ms[[1]]$items_answered
#>  [1] 54 29 57 22 38  1 14 48 33 19 23 17  9 12 49
```

The `subset` argument of
[`findNextItem()`](https://philchalmers.github.io/mirtCAT/reference/findNextItem.md)
is convenient for designs in which items must be administered in blocks,
such as a multi-unidimensional test in which all the items for one scale
are given before moving to the next (see *Multidimensional CATs*).

### Using test and person properties

Information about the items or the respondents can be passed to the
custom functions with `design$test_properties` (a `data.frame` with one
row per item) and `design$person_properties` (a `data.frame` with one
row per respondent in off-line runs). For example, suppose some items
are only appropriate for older respondents.

``` r

test_properties <- data.frame(min_age = sample(c(8, 10, 12), nitems, replace = TRUE))
test_properties$min_age[1] <- 8   # the common first item suits everyone
person_properties <- data.frame(age = c(9, 11, 13))

ageAppropriate <- function(design, person, test){
    tp <- extract.mirtCAT(design, 'test_properties')
    pp <- extract.mirtCAT(design, 'person_properties')
    age <- pp$age[extract.mirtCAT(person, 'ID')]
    available <- extract.mirtCAT(person, 'items_in_bank')
    ok <- available[tp$min_age[available] <= age]
    if(!length(ok)) return(NA)
    findNextItem(person = person, design = design, test = test, criteria = 'MI',
                 subset = ok)
}

res_age <- mirtCAT(mo = mo, local_pattern = pats, start_item = 1,
                   design = list(customNextItem = ageAppropriate, min_SEM = 0.4,
                                 test_properties = test_properties,
                                 person_properties = person_properties),
                   progress = FALSE)
# oldest minimum age among administered items, per respondent
sapply(res_age, function(x) max(test_properties$min_age[x$items_answered]))
#> [1]  8 10 12
```

In off-line simulations `extract.mirtCAT(person, 'ID')` gives the row of
`local_pattern` being processed, which is used to index the matching row
of `person_properties`. In a live GUI session the person-level
information would instead typically be collected on the demographics
page and accessed via `extract.mirtCAT(person, 'demographics')`. Note
that the starting item is not chosen by `customNextItem()`, hence item 1
was made suitable for all ages above.

### Changing the design during a session

The `design` object is not normally modifiable from inside a custom
function. To change one of its settings (e.g., extending the maximum
test length when the responses look unusual) modify the object, attach
it to the returned item number as the attribute `'design'`, and
`mirtCAT` will use the updated design from that point onward. Below, the
test normally ends after 10 items, but when selecting the 10th item the
maximum is raised to 20 if the standard error is still above 0.4.

``` r

extendIfNeeded <- function(design, person, test){
    n <- sum(!is.na(extract.mirtCAT(person, 'items_answered')))
    SE <- extract.mirtCAT(person, 'thetas_SE')
    item <- findNextItem(person = person, design = design, test = test,
                         criteria = 'MI')
    if(n == 9L && SE[1] > 0.4){
        design@max_items <- 20L
        attr(item, 'design') <- design
    }
    item
}

res_ext <- mirtCAT(mo = mo, local_pattern = pats,
                   design = list(customNextItem = extendIfNeeded, max_items = 10,
                                 min_SEM = 0.1),
                   progress = FALSE)
sapply(res_ext, function(x) length(x$items_answered))
#> [1] 10 10 20
```

## Custom ability estimation

The `customUpdateThetas` function replaces the call to
[`fscores()`](https://philchalmers.github.io/mirt/reference/fscores.html)
after each response. It must update the `person` object through
`person$Update_thetas(theta, theta_SE)`, and may optionally return a
named list; the elements of this list are stored in the `state` of the
person object, are available to the other custom functions via
`extract.mirtCAT(person, 'state')`, and are returned in the `state`
element of the final results.

The example below computes EAP estimates from a slightly informative
prior (\\\theta \sim N(0.5, 1.2^2)\\, e.g., because the population
tested is known to be above average) and also records the posterior
probability that \\\theta\\ exceeds 0. A `customStop` function then uses
this probability to stop the test once the classification is confident.

``` r

Theta_grid <- matrix(seq(-6, 6, length.out = 121))
prior <- dnorm(Theta_grid, mean = 0.5, sd = 1.2)

bayesUpdate <- function(design, person, test){
    mo <- extract.mirtCAT(test, 'mo')
    resp <- extract.mirtCAT(person, 'responses')
    answered <- which(!is.na(resp))
    like <- rep(1, nrow(Theta_grid))
    for(i in answered){
        P <- probtrace(extract.item(mo, i), Theta_grid)
        like <- like * P[, resp[i] + 1L]
    }
    post <- like * prior / sum(like * prior)
    EAP <- sum(Theta_grid * post)
    SE <- sqrt(sum((Theta_grid - EAP)^2 * post))
    person$Update_thetas(EAP, matrix(SE, 1L))
    list(P_above = sum(post[Theta_grid > 0]))
}

bayesStop <- function(design, person, test){
    p <- extract.mirtCAT(person, 'state')$P_above
    !is.null(p) && (p > 0.95 || p < 0.05)
}

res_bayes <- mirtCAT(mo = mo, local_pattern = pats, criteria = 'MI',
                     design = list(customUpdateThetas = bayesUpdate,
                                   customStop = bayesStop, min_SEM = 0.1),
                     progress = FALSE)
t(sapply(res_bayes, function(x)
    c(n_items = length(x$items_answered), EAP = x$thetas[1],
      P_above = x$state$P_above)))
#>      n_items        EAP    P_above
#> [1,]       5 -0.8679145 0.02851356
#> [2,]      32  0.4793328 0.95716506
#> [3,]       3  1.7258908 0.99085652
```

When only the estimator settings need to change (e.g., a different prior
mean or variance in
[`fscores()`](https://philchalmers.github.io/mirt/reference/fscores.html)),
passing arguments through `mirtCAT(...)` is usually simpler; for
instance,
`mirtCAT(..., method = 'EAP', mean = 0.5, cov = matrix(1.44))`. The
`customUpdateThetas` hook is intended for situations where the scoring
cannot be expressed through
[`fscores()`](https://philchalmers.github.io/mirt/reference/fscores.html)
options, such as auxiliary quantities like the posterior classification
probability above.
