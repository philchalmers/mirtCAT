# 3. Stopping rules and classification

The `design` list passed to
[`mirtCAT()`](https://philchalmers.github.io/mirtCAT/reference/mirtCAT.md)
collects the settings that determine *when* a session ends. This
tutorial walks through the built-in rules, the two classification
schemes, and user-defined stopping functions.

``` r

library(mirtCAT)

set.seed(10)
nitems <- 100
pars <- data.frame(a1 = rlnorm(nitems, .2, .3), d = rnorm(nitems, 0, 1.25))
mo <- generate.mirt_object(pars, itemtype = '2PL')
pat <- generate_pattern(mo, Theta = 0.8)

# helper to summarise a session
show <- function(res) c(n_items = length(res$items_answered),
                        theta = round(res$thetas[1], 3),
                        SE = round(res$SE_thetas[1], 3))
```

## How the built-in rules combine

A session terminates as soon as *any* of the following holds, provided
that at least `min_items` items have been administered:

| `design` element | Rule | Default |
|----|----|----|
| `min_SEM` | the standard error of each latent trait is below this value | `0.3` |
| `max_items` | this many items have been administered | length of the bank |
| `delta_thetas` | the change in the estimate(s) from the previous item is below this value | `0` (disabled) |
| `max_time` | the time limit (in seconds) has been reached (GUI sessions) | `Inf` |
| `classify`, `classify_CI` | the confidence interval excludes the cut-score(s) | disabled |
| `sprt_lower`, `sprt_upper` | the sequential probability ratio test reaches a decision | disabled |

When none of these are satisfied before the bank is exhausted, the
session ends after the last item.

## Precision and length

The default rule stops once \\SE(\hat\theta) \< 0.3\\. Tightening or
loosening this value is the most direct way of trading test length for
precision.

``` r

rbind(SE_0.4 = show(mirtCAT(mo = mo, local_pattern = pat, criteria = 'MI',
                            design = list(min_SEM = 0.4))),
      SE_0.3 = show(mirtCAT(mo = mo, local_pattern = pat, criteria = 'MI')),
      SE_0.25 = show(mirtCAT(mo = mo, local_pattern = pat, criteria = 'MI',
                             design = list(min_SEM = 0.25))))
#>         n_items theta    SE
#> SE_0.4        7 0.232 0.391
#> SE_0.3       16 0.292 0.299
#> SE_0.25      29 0.546 0.248
```

Length bounds are often combined with a precision rule. Below the test
must contain at least 15 items, but no more than 20, regardless of the
precision reached.

``` r

rbind(min_15 = show(mirtCAT(mo = mo, local_pattern = pat, criteria = 'MI',
                            design = list(min_SEM = 0.4, min_items = 15))),
      max_20 = show(mirtCAT(mo = mo, local_pattern = pat, criteria = 'MI',
                            design = list(min_SEM = 0.2, max_items = 20))))
#>        n_items theta    SE
#> min_15      15 0.172 0.306
#> max_20      20 0.359 0.279
```

A fixed-length test is obtained by setting `min_items` and `max_items`
to the same value. Conversely, to administer *every* item (e.g., a
fixed-form test scored with IRT) set `min_items` to the length of the
bank.

``` r

show(mirtCAT(mo = mo, local_pattern = pat, criteria = 'MI',
             design = list(min_items = 25, max_items = 25)))
#> n_items   theta      SE 
#>  25.000   0.425   0.259
```

The `delta_thetas` rule stops the test when the estimate has stabilized.
Because a single uninformative response can produce a small change by
chance, it is sensible to combine it with a `min_items` value.

``` r

show(mirtCAT(mo = mo, local_pattern = pat, criteria = 'MI',
             design = list(min_SEM = 0.1, delta_thetas = 0.03, min_items = 10)))
#> n_items   theta      SE 
#>  21.000   0.335   0.274
```

Finally, `max_time` applies a global time limit (in seconds) to
interactive sessions, while the `Timer` column in `df` sets per-item
time limits (see the *Customizing the graphical user interface*
tutorial).

``` r

# end the GUI session after 20 minutes
res <- mirtCAT(df, mo, criteria = 'MI', design = list(max_time = 20 * 60))
```

## Classification

In mastery or certification testing the goal is often to decide whether
a respondent is above or below a cut-score rather than to estimate
\\\theta\\ precisely. Two schemes are available.

### Confidence interval classification

With `classify` and `classify_CI` the test stops once the confidence
interval around \\\hat\theta\\ no longer contains the cut-score. Below,
a 95% interval is used with a cut-score of 0.

``` r

pats <- generate_pattern(mo, Theta = matrix(c(-1.5, 0.1, 1.5)))
res_ci <- mirtCAT(mo = mo, local_pattern = pats, criteria = 'MI',
                  design = list(classify = 0, classify_CI = 0.95, min_SEM = 0.2))
t(sapply(res_ci, show))
#>      n_items  theta    SE
#> [1,]       4 -1.314 0.602
#> [2,]       7  0.822 0.411
#> [3,]       3  1.269 0.618
sapply(res_ci, function(x) x$classification)
#> [1] "below cutoff" "above cutoff" "above cutoff"
```

Respondents whose responses are far from the cut-score are classified
after only a few items, while those close to it require more. If no
decision has been reached when another rule ends the session (e.g.,
`max_items`), the classification is reported as `'no decision'`. Here a
simulee located exactly at the cut-score is given at most 10 items.

``` r

pat_cut <- generate_pattern(mo, Theta = 0)
res_cut <- mirtCAT(mo = mo, local_pattern = pat_cut, criteria = 'MI',
                   design = list(classify = 0, classify_CI = 0.95, max_items = 10))
res_cut$classification
#> [1] "no decision"
```

### Sequential probability ratio test

The SPRT compares the likelihood of the responses at two points,
`sprt_lower` and `sprt_upper`, that bracket the cut-score (the
“indifference region”), with nominal error rates of 0.05. This scheme is
currently limited to unidimensional models.

``` r

res_sprt <- mirtCAT(mo = mo, local_pattern = pats, criteria = 'MI',
                    design = list(sprt_lower = -0.3, sprt_upper = 0.3,
                                  min_SEM = 0.2))
t(sapply(res_sprt, show))
#>      n_items  theta    SE
#> [1,]       6 -1.244 0.493
#> [2,]       7  0.822 0.411
#> [3,]       4  1.534 0.590
sapply(res_sprt, function(x) x$classification)
#> [1] "below cutoff" "above cutoff" "above cutoff"
```

Items may also be selected to be informative at the cut-score rather
than at \\\hat\theta\\ with a `customNextItem()` function, as described
in the *Customizing the CAT algorithm* tutorial.

## Custom stopping rules

### `customStop`

A `customStop` function of the form `function(design, person, test)`
returns `TRUE` to stop the session. By default it acts as an
*additional* rule: the session stops when either the built-in rules or
`customStop` say so, and the function is only evaluated once `min_items`
items have been administered. The elements of the internal objects are
accessed with
[`extract.mirtCAT()`](https://philchalmers.github.io/mirtCAT/reference/extract.mirtCAT.md).

Here the test stops as soon as the 90% confidence interval for
\\\theta\\ is narrower than one logit, or if the respondent has answered
five items in a row incorrectly.

``` r

myStop <- function(design, person, test){
    SE <- extract.mirtCAT(person, 'thetas_SE')
    resp <- extract.mirtCAT(person, 'responses')
    answered <- na.omit(extract.mirtCAT(person, 'items_answered'))
    last5 <- tail(resp[answered], 5)
    narrow <- 2 * qnorm(.95) * SE[1] < 1
    struggling <- length(last5) == 5 && all(last5 == 0)
    narrow || struggling
}

res_cs <- mirtCAT(mo = mo, local_pattern = pat, criteria = 'MI',
                  design = list(customStop = myStop, min_items = 5, min_SEM = 0.1))
show(res_cs)
#> n_items   theta      SE 
#>  16.000   0.292   0.299
res_cs$terminated_early
#> [1] TRUE
```

Sessions stopped by `customStop` are flagged with
`terminated_early = TRUE`.

### `customStop_only`

Setting `customStop_only = TRUE` makes `customStop` the *only* stopping
rule: `min_SEM`, `min_items`, `max_items`, and `max_time` are ignored,
and the function is evaluated after every response. The session then
ends when `customStop` returns `TRUE`, when the bank is exhausted, or
when a `customNextItem()` function returns `NA`. The following stops
once the estimate has moved by less than 0.05 for three consecutive
items.

``` r

stableStop <- function(design, person, test){
    hist <- extract.mirtCAT(person, 'thetas_history')
    if(nrow(hist) < 4) return(FALSE)
    all(abs(diff(tail(hist[,1], 4))) < 0.05)
}
res_only <- mirtCAT(mo = mo, local_pattern = pat, criteria = 'MI',
                    design = list(customStop = stableStop, customStop_only = TRUE))
show(res_only)
#> n_items   theta      SE 
#>  33.000   0.534   0.239
```

### Stopping from `customNextItem()`

A `customNextItem()` function (see *Customizing the CAT algorithm*) can
also end the test by returning `NA` instead of an item number. Defining
stopping logic in `customStop` is usually cleaner, however, since it
keeps item selection and termination separate.

## Item groups and stopping

When `ordered` or `unordered` item sets are declared in
`design$constraints` (see the *Content balancing, exposure control, and
constraints* tutorial), the test will not stop in the middle of a set
unless `allow_constrain_breaks = TRUE` is also supplied. This applies to
both the built-in rules and `customStop`.
