# 9. Shadow testing

Selecting the most informative item at each step can leave a CAT stuck:
by the time the last few items are chosen, there may be no way to
satisfy every content, enemy item, and exposure requirement at once.
*Shadow testing* (van der Linden, 2005) avoids this by planning ahead.
Before each item is selected,

1.  a complete test is assembled which contains the items already
    administered, satisfies every constraint, and is otherwise as
    informative as possible at the current ability estimate (the *shadow
    test*);
2.  the best item in it that has not been administered yet is given; and
3.  the ability estimate is updated, and the process repeats.

The respondent only ever sees the administered items, but because each
one comes from a complete valid test, the finished test is valid as
well.

In `mirtCAT` this is requested with `design$shadow`. The tutorial on
*Content balancing, exposure control, and constraints* shows how to
build a shadow test by hand with `constr_fun` and `customNextItem`; here
the same constraints are declared through the usual `design` inputs
instead.

``` r

library(mirtCAT)
```

## An item bank with requirements

The bank below measures two correlated traits, has three content areas,
and each item has an expected response time in seconds. The algebra
items are the most discriminating, so a purely information-driven CAT
will favour them.

``` r

set.seed(42)
nitems <- 120
content <- rep(c('algebra', 'geometry', 'statistics'), each = nitems / 3)
trait <- rep(1:2, length.out = nitems)

a <- matrix(0, nitems, 2)
a[cbind(1:nitems, trait)] <- rlnorm(nitems, ifelse(content == 'algebra', .5, .1), .25)
pars <- data.frame(a1 = a[,1], a2 = a[,2], d = rnorm(nitems, 0, 1.2))
seconds <- round(runif(nitems, 30, 120))

sigma <- matrix(c(1, .5, .5, 1), 2)
mo <- generate.mirt_object(pars, itemtype = '2PL', latent_covariance = sigma)
```

Every test should contain 15 items. The number of items per content area
is given by a matrix with a minimum and a maximum column, and one named
row for each area.

``` r

bounds <- rbind(algebra    = c(min = 4, max = 6),
                geometry   = c(min = 4, max = 6),
                statistics = c(min = 4, max = 6))
```

The existing `constraints` list declares the remaining requirements.
Items 1, 3, 5, and 7 are enemies, so at most one of them may appear,
while items 50, 51, and 52 share a reading passage and must be given
together and in order, or not at all.

``` r

constraints <- list(independent = c(1, 3, 5, 7),
                    ordered = 50:52)

design <- list(max_items = 15, content = content, constraints = constraints,
               shadow = list(content_bounds = bounds))
```

Shadow testing always requires `max_items`, because a complete test can
only be planned when its length is known.

## Watching one test unfold

Passing `design_elements = TRUE` returns the internal objects before any
item has been given, which makes it possible to step through a session
by hand. The first shadow test has already been assembled in order to
choose the first item, and it satisfies the constraints.

``` r

CATdesign <- mirtCAT(mo = mo, criteria = 'DPrule', design = design,
                     design_elements = TRUE)

(plan <- CATdesign$person$shadow$tests[[1]])
#>  [1]   7  11  12  20  24  25  43  48  64  68  94 101 102 104 118
table(content[plan])
#> 
#>    algebra   geometry statistics 
#>          6          4          5
```

The first item to be administered is the best one in this plan.

``` r

(item <- findNextItem(CATdesign))
#> [1] 12
```

Suppose the answer is incorrect. After updating, the ability estimates
drop and a new shadow test is assembled around the item that was given.
Items that no longer suit this person are replaced. With
`all_index = TRUE`,
[`findNextItem()`](https://philchalmers.github.io/mirtCAT/reference/findNextItem.md)
returns the items in the new shadow test that have not been administered
yet, from the most to the least informative.

``` r

CATdesign <- updateDesign(CATdesign, new_item = item, new_response = 0)
round(extract.mirtCAT(CATdesign$person, 'thetas'), 2)
#>         F1    F2
#> [1,] -0.21 -0.41

new_plan <- findNextItem(CATdesign, all_index = TRUE)
list(dropped = setdiff(plan, c(item, new_plan)),
     added   = setdiff(new_plan, plan))
#> $dropped
#> [1]  20  24  64  68  94 102 104
#> 
#> $added
#> [1] 33 31 77 93 73 63 89
table(content[c(item, new_plan)])
#> 
#>    algebra   geometry statistics 
#>          6          5          4
```

The content counts still hold. Change `new_response` to 1 and run these
lines again (starting from the call to
[`mirtCAT()`](https://philchalmers.github.io/mirtCAT/reference/mirtCAT.md))
to see the test adapt in the other direction.

### The complete session

A full session is run in the usual way by supplying a response pattern.
The returned object stores every shadow test that was assembled in
`shadow$tests`.

``` r

set.seed(1)
pat <- generate_pattern(mo, Theta = matrix(c(-1, 0.5), 1))
person <- mirtCAT(mo = mo, local_pattern = pat, criteria = 'DPrule', design = design)

person$items_answered
#>  [1]  12  25  11  33  20  24 118 101  48  77  64  63  94  67  83
print(person)
#>  n.items.answered   Theta_1     Theta_2 SE.Theta_1 SE.Theta_2 True.Theta_1
#>                15 -1.182143 -0.08740306  0.4705615  0.3423808           -1
#>  True.Theta_2
#>           0.5
```

In the figure each column is one shadow test, and each row an item that
was in at least one of them. Blue points are items already given or
about to be given, while grey points are only planned. Rows of grey
points that stop, or that come and go, are items which left the plan as
the ability estimates changed.

``` r

tests <- person$shadow$tests
given <- person$items_answered
rows <- c(given, setdiff(unique(unlist(tests)), given))   # order of administration first

step <- rep(seq_along(tests), lengths(tests))
item <- unlist(tests)
administered <- match(item, given) <= step   # NA for items that were never given
administered[is.na(administered)] <- FALSE

par(mar = c(4, 4, 3, 1), las = 1)
plot(step, match(item, rows), ylim = c(length(rows), 1), pch = 19, cex = 1.1,
     col = ifelse(administered, '#257de0', '#c3c2b7'), axes = FALSE,
     xlab = 'Step', ylab = 'Item')
axis(1, at = seq_along(tests), lwd = 0, cex.axis = .8)
axis(2, at = seq_along(rows), labels = rows, lwd = 0, cex.axis = .65)
legend('top', inset = c(0, -.09), xpd = TRUE, horiz = TRUE, bty = 'n', pch = 19,
       col = c('#257de0', '#c3c2b7'), legend = c('administered', 'planned only'))
```

![Shadow test at each of the 15 steps. Administered items stay in all
later shadow tests, while planned items are gradually replaced or
administered.](shadow-testing_files/figure-html/unnamed-chunk-9-1.png)

The last shadow test is exactly the test that was administered.

``` r

identical(tests[[15]], sort(given))
#> [1] TRUE
```

## Do the constraints always hold?

The following compares shadow testing to an unconstrained CAT of the
same length for 100 people.

``` r

set.seed(2)
N <- 100
Theta <- matrix(rnorm(N * 2), N) %*% chol(sigma)
pats <- generate_pattern(mo, Theta = Theta)

res_shadow <- mirtCAT(mo = mo, local_pattern = pats, criteria = 'DPrule', design = design)
res_free <- mirtCAT(mo = mo, local_pattern = pats, criteria = 'DPrule', start_item = 'DPrule',
                    design = list(min_items = 15, max_items = 15))

summarise <- function(res){
    items <- lapply(res, function(x) x$items_answered)
    counts <- sapply(items, function(x) table(factor(content[x], rownames(bounds))))
    est <- t(sapply(res, function(x) x$thetas))
    c(content_ok = mean(colSums(counts < bounds[,'min'] | counts > bounds[,'max']) == 0),
      enemies_ok = mean(sapply(items, function(x) sum(x %in% constraints$independent) <= 1)),
      passage_ok = mean(sapply(items, function(x) sum(x %in% constraints$ordered) %in% c(0, 3))),
      RMSE = sqrt(mean((est - Theta)^2)))
}
round(rbind(unconstrained = summarise(res_free), shadow = summarise(res_shadow)), 3)
#>               content_ok enemies_ok passage_ok  RMSE
#> unconstrained          0       0.36       0.98 0.437
#> shadow                 1       1.00       1.00 0.440
```

The first three columns are the proportions of tests which satisfied
each requirement. The last column shows what the constraints cost. The
most informative items cannot always be used, so some loss of precision
is expected, though in this bank it is very small.

If the constraints contradict each other then no valid test exists, and
this is reported before the session begins.

``` r

impossible <- bounds
impossible[, 'min'] <- 6      # 18 items are needed, but only 15 are allowed
mirtCAT(mo = mo, local_pattern = pats, criteria = 'DPrule',
        design = list(max_items = 15, content = content,
                      shadow = list(content_bounds = impossible)))
#> Error:
#> ! No shadow test satisfies all of the constraints. Check max_items, content, constraints, and constr_fun
```

## Adding your own constraints

Any other linear requirement can be supplied through `constr_fun`, which
returns one row per constraint: a coefficient for each item, the
direction, and the right-hand side. These rows are added to the
constraints above. Here the total expected response time is limited to
15 minutes.

``` r

constr_fun <- function(design, person, test)
    data.frame(matrix(seconds, nrow = 1), dirs = '<=', rhs = 15 * 60)

res_time <- mirtCAT(mo = mo, local_pattern = pats, criteria = 'DPrule',
                    design = c(design, constr_fun = constr_fun))

minutes <- function(res) sapply(res, function(x) sum(seconds[x$items_answered]) / 60)
rbind(without = summary(minutes(res_shadow)), with = summary(minutes(res_time)))
#>          Min.  1st Qu.   Median     Mean  3rd Qu.     Max.
#> without 15.10 16.80000 17.58333 17.57083 18.37500 19.88333
#> with    14.55 14.83333 14.91667 14.88750 14.98333 15.00000
```

## Limiting item exposure

Constraints do not prevent the best items from being given to nearly
everyone. Adding `exposure_max` sets a target for the largest proportion
of people who see any one item. Before each session a random draw
decides which items are *eligible* for that person, and items that have
been used too often become less likely to be eligible (van der Linden
and Veldkamp, 2004).

``` r

design_exp <- design
design_exp$shadow$exposure_max <- 0.3

set.seed(3)
res_exp <- mirtCAT(mo = mo, local_pattern = pats, criteria = 'DPrule', design = design_exp)

rates <- function(res)
    tabulate(unlist(lapply(res, function(x) x$items_answered)), nbins = nitems) / length(res)
r <- cbind(shadow = rates(res_shadow), with_target = rates(res_exp))
rbind(largest_rate = apply(r, 2, max), items_never_used = colSums(r == 0))
#>                  shadow with_target
#> largest_rate          1        0.41
#> items_never_used     72       44.00
```

``` r

par(mar = c(4, 4, 1, 1), las = 1)
matplot(apply(r, 2, sort, decreasing = TRUE), type = 'l', lty = 1, lwd = 2, bty = 'n',
        ylim = c(0, 1), col = c('#257de0', '#f47230'),
        xlab = 'Items, from most to least used', ylab = 'Exposure rate')
abline(h = 0.3, col = '#898781', lty = 2)
text(nitems, 0.3, 'target', pos = 3, offset = .3, col = '#666666', cex = .8, xpd = TRUE)
legend('topright', bty = 'n', lty = 1, lwd = 2, col = c('#257de0', '#f47230'),
       legend = c('shadow', 'shadow, exposure_max = 0.3'))
```

![Item exposure rates sorted from largest to smallest. With an exposure
target the highest rates fall towards 0.3 and more of the items are
used.](shadow-testing_files/figure-html/unnamed-chunk-15-1.png)

The target is approximate: rates overshoot for the first people in a run
and settle closer to the target as more are tested. The constraints
still hold, and in this bank the spread-out item usage costs little
precision.

``` r

round(rbind(shadow = summarise(res_shadow), with_target = summarise(res_exp)), 3)
#>             content_ok enemies_ok passage_ok  RMSE
#> shadow               1          1          1 0.440
#> with_target          1          1          1 0.446
```

If no valid test can be built from a person’s eligible items then
eligibility is ignored for that person, so that the other constraints
are kept. This is recorded in `shadow$relaxed`.

``` r

sum(sapply(res_exp, function(x) x$shadow$relaxed))
#> [1] 0
```

Because the eligibility probabilities depend on the previous people,
`exposure_max` is only available for off-line runs without a `cl` input.
For live sessions, run a large simulation first and pass the final
probabilities to `exposure`.

``` r

prob <- res_exp[[N]]$shadow$eligibility_prob
design_live <- c(design, list(exposure = prob))
```

## Trying it in the interface

Shadow testing works in the graphical interface without further changes.
The questions below are placeholders which show each item’s number and
content area, so the constraints can be followed while you answer. Run
this in an interactive session after the code above.

``` r

df <- data.frame(Question = paste0('Item ', 1:nitems, ' (', content, '): is this true?'),
                 Option.1 = 'Yes', Option.2 = 'No', Answer = 'Yes', Type = 'radio')

me <- mirtCAT(df = df, mo = mo, criteria = 'DPrule', design = design)

me$items_answered                    # what you were given
table(content[me$items_answered])    # the content bounds hold
me$shadow$tests[[1]]                 # the test planned before your first answer
```

Answering ‘Yes’ to everything and then ‘No’ to everything gives two very
different sets of items that both satisfy the constraints.

## Practical notes

- **Criterion.** For multidimensional tests prefer a criterion which
  includes the prior, such as `'DPrule'`. The information matrix is
  singular for the first few items otherwise, and their selection is
  arbitrary (see the *Multidimensional CATs* tutorial). Unidimensional
  tests work the same way with, for example, `criteria = 'MI'`.
- **Test length.** All sessions run to `max_items` by default, because
  minimum counts only hold for the completed test. Supplying a smaller
  `min_items` allows rules such as `min_SEM` to stop the test early, in
  which case the minimum counts may not be reached.
- **First item.** It is also selected from a shadow test, unless
  `start_item` is supplied.
- **Proportions.** `content_prop` can be used instead of
  `content_bounds`. The minimum and maximum counts are then the target
  proportions multiplied by `max_items`, rounded down and up.
- **Not available.** Shadow testing cannot be combined with `preCAT`,
  `customNextItem`, or `customStop_only`.

## References

van der Linden, W. J. (2005). *Linear models for optimal test design*.
Springer.

van der Linden, W. J., & Veldkamp, B. P. (2004). Constraining item
exposure in computerized adaptive testing with shadow tests. *Journal of
Educational and Behavioral Statistics, 29*(3), 273-291.
