# 4. Monte Carlo simulations

Before a CAT is deployed it is important to know how it will behave
across the population of intended respondents: how long the tests will
be, how accurate the estimates are, and how often each item is used.
Because
[`mirtCAT()`](https://philchalmers.github.io/mirtCAT/reference/mirtCAT.md)
can run sessions off-line from a matrix of response patterns, such
questions can be answered with Monte Carlo simulation using exactly the
same code that will later drive the live interface.

``` r

library(mirtCAT)
```

## The basic recipe

1.  Define the item bank (`mo`).
2.  Draw true latent trait values for \\N\\ simulees.
3.  Generate a complete response pattern for each simulee with
    [`generate_pattern()`](https://philchalmers.github.io/mirtCAT/reference/generate_pattern.md).
4.  Pass the patterns to `mirtCAT(..., local_pattern)`; each row is run
    as an independent session.
5.  Summarise the returned list of results.

``` r

set.seed(2024)
nitems <- 100
pars <- data.frame(a1 = rlnorm(nitems, .2, .3),
                   d = rnorm(nitems, 0, 1.25),
                   g = rbeta(nitems, 5, 30))
mo <- generate.mirt_object(pars, itemtype = '3PL')

N <- 100
Theta <- matrix(rnorm(N))
pats <- generate_pattern(mo, Theta = Theta)
dim(pats)
#> [1] 100 100
```

The generating values are stored in the `'Theta'` attribute of the
patterns, which
[`mirtCAT()`](https://philchalmers.github.io/mirtCAT/reference/mirtCAT.md)
automatically carries through to the results.

``` r

res <- mirtCAT(mo = mo, local_pattern = pats, criteria = 'MI', start_item = 'MI',
               method = 'EAP', design = list(min_SEM = 0.3, max_items = 40),
               progress = FALSE)
length(res)
#> [1] 100
res[[1]]
#>  n.items.answered    Theta_1 SE.Theta_1 True.Theta_1
#>                28 -0.9354342  0.2996521    -1.335167
```

When `local_pattern` has more than one row a `list` of `'mirtCAT'`
objects is returned (one per row); a single row returns the object
itself. When writing general code that may receive either, a useful
idiom is `if(inherits(res, 'mirtCAT')) res <- list(res)`.

## Summarising the results

The quantities of interest are easily extracted with
[`sapply()`](https://rdrr.io/r/base/lapply.html).

``` r

est <- sapply(res, function(x) x$thetas)
SEs <- sapply(res, function(x) x$SE_thetas)
len <- sapply(res, function(x) length(x$items_answered))
true <- sapply(res, function(x) x$true_thetas)

c(bias = mean(est - true),
  RMSE = sqrt(mean((est - true)^2)),
  cor = cor(est, true),
  mean_length = mean(len),
  prop_max_length = mean(len == 40))
#>            bias            RMSE             cor     mean_length prop_max_length 
#>      0.01539885      0.31395047      0.95145150     29.80000000      0.15000000
```

Global summaries can hide important differences across the trait
continuum, so it is common to report conditional results within bins of
the true values.

``` r

bins <- cut(true, breaks = c(-Inf, -1, 1, Inf))
cond <- data.frame(
    n = as.vector(table(bins)),
    bias = tapply(est - true, bins, mean),
    RMSE = tapply(est - true, bins, function(e) sqrt(mean(e^2))),
    length = tapply(len, bins, mean))
round(cond, 3)
#>            n   bias  RMSE length
#> (-Inf,-1] 16  0.220 0.284 34.062
#> (-1,1]    68  0.012 0.296 27.044
#> (1, Inf]  16 -0.174 0.404 37.250
```

``` r

plot(true, est, xlab = expression(theta), ylab = expression(hat(theta)),
     main = 'True vs estimated'); abline(0, 1, lty = 2)
```

![](simulations_files/figure-html/unnamed-chunk-6-1.png)

``` r

plot(true, len, xlab = expression(theta), ylab = 'Number of items',
     main = 'Test length')
```

![](simulations_files/figure-html/unnamed-chunk-6-2.png)

The typically longer tests in the tails reflect where the bank provides
less information, which the test information function confirms.

``` r

plot(mo, type = 'info', theta_lim = c(-3, 3))
```

![](simulations_files/figure-html/unnamed-chunk-7-1.png)

## Item exposure

The proportion of sessions in which each item was administered (its
*exposure rate*) is equally easy to obtain, and is a key output when
evaluating test security.

``` r

used <- unlist(lapply(res, function(x) x$items_answered))
exposure <- tabulate(used, nbins = nitems) / N
summary(exposure)
#>    Min. 1st Qu.  Median    Mean 3rd Qu.    Max. 
#>  0.0000  0.0800  0.2200  0.2980  0.4725  1.0000
mean(exposure == 0)   # proportion of bank never used
#> [1] 0.11
head(sort(exposure, decreasing = TRUE))
#> [1] 1.00 0.86 0.85 0.80 0.80 0.77
```

Maximum-information selection concentrates on a small number of highly
discriminating items, while a large part of the bank is never
administered. Methods that counteract this are described in the *Content
balancing, exposure control, and constraints* tutorial.

## Comparing designs

Because each design is just a different call to
[`mirtCAT()`](https://philchalmers.github.io/mirtCAT/reference/mirtCAT.md)
with the same patterns, designs are compared on identical simulees.
Below a short helper computes the summary statistics, and four designs
are compared. To avoid every simulee receiving the same first item, the
first item is drawn at random (`start_item = 'random'`).

Note that the criteria differ considerably in computational cost: `'MI'`
is very fast, whereas criteria that integrate over possible future
responses or the posterior (e.g., `'MEPV'`, `'MPWI'`, `'MEI'`, and the
`'IKL'` family) can be an order of magnitude slower, which matters for
large simulation studies more than for live sessions.

``` r

evaluate <- function(res){
    est <- sapply(res, function(x) x$thetas)
    true <- sapply(res, function(x) x$true_thetas)
    used <- unlist(lapply(res, function(x) x$items_answered))
    c(RMSE = sqrt(mean((est - true)^2)),
      bias = mean(est - true),
      length = mean(sapply(res, function(x) length(x$items_answered))),
      max_exposure = max(tabulate(used, nbins = nitems)) / length(res))
}

designs <- list(
    random_20 = list(criteria = 'random', design = list(min_items = 20, max_items = 20)),
    MI_20 = list(criteria = 'MI', design = list(min_items = 20, max_items = 20)),
    MI_SE.3 = list(criteria = 'MI', design = list(min_SEM = 0.3, max_items = 40)),
    KL_SE.3 = list(criteria = 'KL', design = list(min_SEM = 0.3, max_items = 40))
)

out <- t(sapply(designs, function(d){
    r <- mirtCAT(mo = mo, local_pattern = pats, criteria = d$criteria,
                 start_item = 'random', method = 'EAP', design = d$design,
                 progress = FALSE)
    evaluate(r)
}))
round(out, 3)
#>            RMSE   bias length max_exposure
#> random_20 0.479 -0.052  20.00         0.29
#> MI_20     0.343  0.029  20.00         0.83
#> MI_SE.3   0.320  0.013  30.16         0.91
#> KL_SE.3   0.313  0.018  30.06         0.89
```

A fixed-length random test is clearly less accurate than an adaptive
test of the same length, which is the usual justification for adaptive
testing, while the variable-length designs trade a few extra items for a
more uniform precision across simulees.

## Per-simulee inputs

Several inputs can vary across simulees in off-line runs:

- `start_item`: a vector with one starting item per row of
  `local_pattern`,
- `design$thetas.start`: a matrix of starting values with one row per
  simulee (e.g., based on a prior test or a covariate),
- `design$person_properties`: a `data.frame` with one row per simulee,
  used by `customNextItem()` functions (see *Customizing the CAT
  algorithm*).

``` r

set.seed(1)
start_vals <- matrix(Theta[1:20] + rnorm(20, 0, 0.5))  # noisy prior information
res_start <- mirtCAT(mo = mo, local_pattern = pats[1:20, ], criteria = 'MI',
                     method = 'EAP',
                     start_item = sample(1:nitems, 20),
                     design = list(min_SEM = 0.3, max_items = 40,
                                   thetas.start = start_vals),
                     progress = FALSE)
sapply(res_start, function(x) x$items_answered[1])
#>  [1]  42  38  20  28  98  44  87  70  40  95  25  93  39  51 100   6  24  32  14
#> [20]   2
```

## Parallel processing and larger studies

Simulations with many simulees or conditions can be distributed across
cores by passing a cluster object from the `parallel` package. Each row
of `local_pattern` is then run on a separate worker.

``` r

library(parallel)
cl <- makeCluster(detectCores() - 1)
res <- mirtCAT(mo = mo, local_pattern = pats, criteria = 'MI', cl = cl)
stopCluster(cl)
```

For fully crossed simulation studies (e.g., several bank sizes,
selection criteria, and stopping rules) it can be convenient to organise
the replications with the `SimDesign` package, generating the patterns
in the data-generation step, calling
[`mirtCAT()`](https://philchalmers.github.io/mirtCAT/reference/mirtCAT.md)
in the analysis step, and computing bias, RMSE, test length, and
exposure statistics in the summarise step.

``` r

library(SimDesign)
Design <- createDesign(criteria = c('MI', 'MEPV'), min_SEM = c(0.3, 0.4))

Generate <- function(condition, fixed_objects){
    Theta <- matrix(rnorm(500))
    generate_pattern(fixed_objects$mo, Theta = Theta)
}

Analyse <- function(condition, dat, fixed_objects){
    res <- mirtCAT(mo = fixed_objects$mo, local_pattern = dat,
                   criteria = condition$criteria,
                   design = list(min_SEM = condition$min_SEM),
                   progress = FALSE)
    est <- sapply(res, function(x) x$thetas)
    true <- attr(dat, 'Theta')[,1]
    c(RMSE = sqrt(mean((est - true)^2)),
      length = mean(sapply(res, function(x) length(x$items_answered))))
}

Summarise <- function(condition, results, fixed_objects) colMeans(results)

out <- runSimulation(Design, replications = 50, generate = Generate,
                     analyse = Analyse, summarise = Summarise,
                     fixed_objects = list(mo = mo), parallel = TRUE)
```
