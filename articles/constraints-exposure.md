# 5. Content balancing, exposure control, and constraints

A purely information-driven CAT has two practical problems: the content
of each test is left to chance, and the most discriminating items are
seen by nearly everyone. This tutorial covers the tools `mirtCAT`
provides for controlling *what* is administered:

- content balancing (`design$content`, `design$content_prop`),
- item exposure control (`design$exposure`),
- heuristic item constraints (`design$constraints`), and
- optimal test assembly and shadow testing via integer programming
  (`design$constr_fun`).

``` r

library(mirtCAT)

set.seed(99)
nitems <- 90
pars <- data.frame(a1 = rlnorm(nitems, .2, .3), d = rnorm(nitems, 0, 1.25))
mo <- generate.mirt_object(pars, itemtype = '2PL')

N <- 50
Theta <- matrix(rnorm(N))
pats <- generate_pattern(mo, Theta = Theta)

# exposure rates from a list of results
exposure_rates <- function(res)
    tabulate(unlist(lapply(res, function(x) x$items_answered)), nbins = nitems) / length(res)
```

## Content balancing

Suppose the bank contains items from three content areas, and each test
should contain roughly 50% algebra, 30% geometry, and 20% statistics
items. The `content` vector assigns a label to each item, and
`content_prop` gives the target proportions (which must sum to 1). At
each step the next item is chosen from the content area currently
furthest below its target, using the selection criterion within that
area.

``` r

content <- rep(c('algebra', 'geometry', 'statistics'), each = nitems / 3)
content_prop <- c(algebra = 0.5, geometry = 0.3, statistics = 0.2)

res_cb <- mirtCAT(mo = mo, local_pattern = pats, criteria = 'MI', start_item = 'MI',
                  design = list(min_items = 20, max_items = 20, content = content,
                                content_prop = content_prop),
                  progress = FALSE)

# content distribution of the first simulee's test
table(content[res_cb[[1]]$items_answered])
#> 
#>    algebra   geometry statistics 
#>         10          6          4
```

Without content balancing the composition simply follows the information
in the bank.

``` r

res_nocb <- mirtCAT(mo = mo, local_pattern = pats, criteria = 'MI', start_item = 'MI',
                    design = list(min_items = 20, max_items = 20), progress = FALSE)
prop <- function(res) prop.table(table(factor(content[unlist(lapply(res,
                          function(x) x$items_answered))], levels = names(content_prop))))
rbind(balanced = prop(res_cb), unbalanced = prop(res_nocb))
#>            algebra geometry statistics
#> balanced     0.500    0.300      0.200
#> unbalanced   0.323    0.231      0.446
```

## Item exposure control

The `exposure` element is a numeric vector with one value per item
*position* in the test (i.e., its length equals the number of items in
the bank, and element `i` applies when the `i`th item is being
selected). Two methods are supported.

### Randomesque

When the values are integers greater than or equal to 1, the next item
is drawn at random from the `exposure[i]` most optimal candidates. A
common choice is to sample from a larger set early in the test, when the
ability estimate is poor anyway, and to become more selective later.

``` r

exposure <- rep(3, nitems)
exposure[1:5] <- 8

res_rq <- mirtCAT(mo = mo, local_pattern = pats, criteria = 'MI', start_item = 'MI',
                  design = list(min_items = 20, max_items = 20, exposure = exposure),
                  progress = FALSE)
```

Note that this vector also applies to the first item when `start_item`
is a selection criterion; to force a specific first item use
`exposure[1] <- 1` together with a numeric `start_item`.

### Sympson-Hetter

When all values lie between 0 and 1, the Sympson-Hetter method is used
instead: once the most optimal item has been found it is administered
with probability `exposure[i]`, and otherwise removed from the pool for
that respondent and the next best item considered. In operational use
these probabilities are calibrated with iterative simulations so that no
item exceeds a target rate; here a single fixed value is used for
illustration.

``` r

res_sh <- mirtCAT(mo = mo, local_pattern = pats, criteria = 'MI', start_item = 'MI',
                  design = list(min_items = 20, max_items = 20,
                                exposure = rep(0.6, nitems)),
                  progress = FALSE)
```

### Comparing exposure

``` r

rates <- cbind(none = exposure_rates(res_nocb), randomesque = exposure_rates(res_rq),
               sympson_hetter = exposure_rates(res_sh))
rbind(max = apply(rates, 2, max),
      unused = colMeans(rates == 0),
      sd = apply(rates, 2, sd))
#>             none randomesque sympson_hetter
#> max    1.0000000   0.9000000      0.6400000
#> unused 0.3333333   0.3222222      0.2000000
#> sd     0.2687707   0.2679836      0.1941954
boxplot(rates, ylab = 'Exposure rate')
```

![](constraints-exposure_files/figure-html/unnamed-chunk-6-1.png)

The randomesque method mainly diversifies *which* items open the test
and the order in which items appear, but items that are optimal for most
respondents later in the test can still be heavily used. The
Sympson-Hetter method acts directly on each item’s probability of
administration, so it is better suited when a maximum exposure rate must
be guaranteed. Both come at a (usually small) cost in measurement
precision that can be quantified with the simulation approach from the
*Monte Carlo simulations* tutorial.

## Heuristic constraints

The `constraints` element is a named list of integer vectors that
restrict which items may be selected.

| Name | Meaning |
|----|----|
| `excluded` | Items that may never be administered (e.g., items a respondent saw in a previous session) |
| `independent` | Items that must never appear together in the same session (e.g., “enemy” items with overlapping content) |
| `ordered` | Once any item in the set is selected, the full set is administered in the given order |
| `unordered` | As `ordered`, but the remaining items in the set are administered in random order |
| `not_scored` | Items that are administered but not used for scoring (e.g., pilot items) |

All but `excluded` and `not_scored` may be supplied more than once in
the list.

``` r

constraints <- list(
    excluded = 1:2,                   # previously seen
    independent = c(10, 11, 12),      # enemy items: at most one of these
    independent = c(20, 21),
    ordered = c(30, 31, 32),          # a testlet presented in order
    unordered = c(40, 41, 42, 43)     # a testlet presented in any order
)

res_con <- mirtCAT(mo = mo, local_pattern = pats, criteria = 'MI', start_item = 'MI',
                   design = list(min_SEM = 0.35, constraints = constraints),
                   progress = FALSE)

# check the constraints across all simulees
items <- lapply(res_con, function(x) x$items_answered)
c(any_excluded = any(sapply(items, function(x) any(x %in% 1:2))),
  max_enemies_10_12 = max(sapply(items, function(x) sum(x %in% 10:12))),
  max_enemies_20_21 = max(sapply(items, function(x) sum(x %in% 20:21))))
#>      any_excluded max_enemies_10_12 max_enemies_20_21 
#>                 0                 1                 1

# a session in which the ordered testlet was selected
with_testlet <- Filter(function(x) any(x %in% 30:32), items)
if(length(with_testlet)) with_testlet[[1]]
#>  [1] 78 85 21 30 31 32 88 84 77 90 26  4 52 70 86
```

Note that a session will not terminate in the middle of an `ordered` or
`unordered` set unless `design$allow_constrain_breaks = TRUE`.

### Pilot items

Pilot (pre-test) items can be administered alongside the operational
items so that response data can be collected for future calibration,
without affecting the respondent’s score. The `not_scored` constraint
does exactly this. Pilot items have no known parameters, so a
placeholder set of parameters is used in `mo` and the items are
typically inserted by a `customNextItem()` function or with a selection
criterion that does not depend on their (fictional) parameters.

``` r

res <- mirtCAT(df, mo, criteria = 'MI',
               design = list(constraints = list(not_scored = c(85:90))))
```

## Optimal test assembly and shadow testing

When there are many simultaneous constraints the heuristic approach
above becomes unworkable. An alternative is to formulate item selection
as a 0-1 integer programming problem: each item has a binary indicator
\\x_j\\, and the goal is to maximize \\\sum_j c_j x_j\\ (where \\c_j\\
is, for instance, the information of item \\j\\ at \\\hat\theta\\)
subject to a set of linear constraints \\\mathbf{A}\mathbf{x} \\\\\le,
=, \ge\\\\ \mathbf{b}\\. In *shadow testing* (van der Linden, 2005) this
full-length test is re-assembled after each response, with
already-administered items forced into the solution, and the most
informative not-yet-administered item from the shadow test is given
next. This guarantees that every completed test satisfies all the
constraints.

This section builds the approach by hand, which is the most flexible
option. For the common case of content, enemy item, testlet, and
exposure requirements, `design$shadow` does this automatically from the
usual inputs; see the *Shadow testing* tutorial.

In `mirtCAT` the constraints are supplied as a function
`constr_fun(design, person, test)` returning a `data.frame` with one row
per constraint: the coefficients for each item, followed by the
direction and the right-hand side. The `lpSolve` package then solves the
problem in
[`findNextItem()`](https://philchalmers.github.io/mirtCAT/reference/findNextItem.md)
when an `objective` vector is supplied. Below each test must

1.  contain exactly 15 items,
2.  contain exactly 7 algebra, 5 geometry, and 3 statistics items,
3.  include at most one of the enemy items 10, 11, and 12, and
4.  include at most 4 “hard” items (difficulty above 1.5).

``` r

b <- -pars$d / pars$a1   # item difficulties
constr_fun <- function(design, person, test){
    mo <- extract.mirtCAT(test, 'mo')
    nitems <- extract.mirt(mo, 'nitems')
    lhs <- rbind(
        total = rep(1, nitems),
        algebra = content == 'algebra',
        geometry = content == 'geometry',
        statistics = content == 'statistics',
        enemies = 1:nitems %in% 10:12,
        hard = b > 1.5
    ) * 1
    data.frame(lhs,
               dirs = c('==', '==', '==', '==', '<=', '<='),
               rhs = c(15, 7, 5, 3, 1, 4))
}
```

The selection itself is carried out within a `customNextItem()`
function: compute the criterion for each item, pass it as the
`objective` to
[`findNextItem()`](https://philchalmers.github.io/mirtCAT/reference/findNextItem.md),
and stop once the assembled test has been fully administered.

``` r

shadowCAT <- function(design, person, test){
    n_answered <- sum(!is.na(extract.mirtCAT(person, 'items_answered')))
    if(n_answered == 15L) return(NA)
    objective <- computeCriteria(person = person, design = design, test = test,
                                 criteria = 'MI')
    findNextItem(person = person, design = design, test = test,
                 objective = objective)
}

res_shadow <- mirtCAT(mo = mo, local_pattern = pats[1:10, ],
                      design = list(constr_fun = constr_fun,
                                    customNextItem = shadowCAT),
                      progress = FALSE)
```

Every test satisfies all of the constraints simultaneously.

``` r

check <- t(sapply(res_shadow, function(x){
    it <- x$items_answered
    c(n = length(it), table(factor(content[it], levels = names(content_prop))),
      enemies = sum(it %in% 10:12), hard = sum(b[it] > 1.5))
}))
check
#>        n algebra geometry statistics enemies hard
#>  [1,] 15       7        5          3       0    0
#>  [2,] 15       7        5          3       0    0
#>  [3,] 15       7        5          3       0    0
#>  [4,] 15       7        5          3       1    0
#>  [5,] 15       7        5          3       1    0
#>  [6,] 15       7        5          3       0    0
#>  [7,] 15       7        5          3       0    0
#>  [8,] 15       7        5          3       0    1
#>  [9,] 15       7        5          3       1    0
#> [10,] 15       7        5          3       1    1
```

The same machinery can be used for non-adaptive *optimal test assembly*
by calling `findNextItem(..., all_index = TRUE)` on the object returned
by `mirtCAT(..., design_elements = TRUE)`, which returns the full set of
items solving the problem at the starting value of \\\theta\\.

``` r

CATdesign <- mirtCAT(mo = mo, design_elements = TRUE,
                     design = list(constr_fun = constr_fun))
objective <- computeCriteria(CATdesign, criteria = 'MI')
form <- findNextItem(CATdesign, objective = objective, all_index = TRUE)
sort(form)
#>  [1]  1  2  6  8 12 19 21 31 32 41 53 58 78 84 85
table(content[form])
#> 
#>    algebra   geometry statistics 
#>          7          5          3
```

Note that supplying `constr_fun` disables the heuristic `constraints`
list (other than `not_scored`), since all constraints should then be
expressed in the integer program.

## References

van der Linden, W. J. (2005). *Linear models for optimal test design*.
Springer.
