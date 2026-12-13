# 1. Getting started with mirtCAT

This is the first in a series of tutorials on `mirtCAT`. It covers the
three ingredients of every `mirtCAT` application, how they fit together,
and how to run the same test either as an interactive `shiny` interface
or “off-line” from R using known response patterns. The remaining
tutorials build on these pieces:

1.  Getting started (this document)
2.  Item selection and ability estimation
3.  Stopping rules and classification
4.  Monte Carlo simulations
5.  Content balancing, exposure control, and constraints
6.  Customizing the CAT algorithm
7.  Multidimensional CATs
8.  Customizing the graphical user interface

Further worked examples, workshop material, and hosting instructions are
available on the [mirtCAT
wiki](https://github.com/philchalmers/mirtCAT/wiki).

``` r

library(mirtCAT)
```

## The three ingredients

Every call to
[`mirtCAT()`](https://philchalmers.github.io/mirtCAT/reference/mirtCAT.md)
is built from (up to) three pieces of information:

| Argument | What it describes | Required? |
|----|----|----|
| `df` | The *items*: question stems, response options, answer keys, and input types used to draw the interface | Only when a GUI is presented or when responses are character strings |
| `mo` | The *measurement model*: a single-group `mirt` model holding the item parameters used for scoring and item selection | Only when items are scored or selected adaptively |
| `design`, `criteria`, `method`, … | The *CAT design*: how items are selected, how abilities are estimated, and when to stop | Defaults are used when omitted |

Hence, a plain questionnaire needs only `df`, a simulation study needs
only `mo`, and an operational CAT will usually supply both.

## Defining the measurement model (`mo`)

The model object is a `mirt` model. It can come from calibrating real
data with
[`mirt::mirt()`](https://philchalmers.github.io/mirt/reference/mirt.html),
or, when the population item parameters are already known (e.g., from a
previous calibration or a technical manual), it can be built directly
with
[`generate.mirt_object()`](https://philchalmers.github.io/mirtCAT/reference/generate.mirt_object.md).
The column names follow those used by `mirt` (`a1`, `d`, `g`, `u`, `d1`,
`d2`, …).

``` r

set.seed(1234)
nitems <- 30
pars <- data.frame(a1 = rlnorm(nitems, meanlog = .2, sdlog = .3),
                   d = rnorm(nitems))
mo <- generate.mirt_object(pars, itemtype = '2PL')
coef(mo, simplify = TRUE, IRTpars = TRUE)$items[1:5, ]
#>                a          b g u
#> Item.1 0.8503394 -1.2963030 0 1
#> Item.2 1.3274088  0.3582868 0 1
#> Item.3 1.6910208  0.4195336 0 1
#> Item.4 0.6042850  0.8295060 0 1
#> Item.5 1.3892130  1.1726736 0 1
```

Any of the plotting and information functions from `mirt` can be applied
to this object, which is helpful for inspecting the item bank before
building a CAT.

``` r

plot(mo, type = 'info', theta_lim = c(-4, 4))
```

![](getting-started_files/figure-html/unnamed-chunk-3-1.png)

If, instead, response data are available then the model is estimated in
the usual way, for example

``` r

mod <- mirt(data, model = 1, itemtype = '2PL')
```

Note that `mo` must be a single-group model, and the item order in `mo`
must match the row order in `df`.

## Defining the items (`df`)

The `df` input is a `data.frame` with one row per item. The minimal
columns are

- `Question`: the item stem (HTML tags are allowed),
- `Option.1`, `Option.2`, …: the response options (use `NA` when an item
  has fewer options than others),
- `Type`: the `shiny` input type (`'radio'`, `'select'`, `'checkbox'`,
  `'text'`, `'textArea'`, `'slider'`, `'rankselect'`, or `'none'`),

along with optional columns such as `Answer` (the scoring key),
`Forced`, `Timer`, `Mastery`, and `Stem` (paths to external markdown or
HTML stems). The full list is described in
[`?mirtCAT`](https://philchalmers.github.io/mirtCAT/reference/mirtCAT.md).
Below a set of simple arithmetic items is constructed to match the 30
items in `mo`.

``` r

questions <- answers <- character(nitems)
choices <- matrix(NA_character_, nitems, 4)
for(i in seq_len(nitems)){
    n1 <- sample(10:50, 1)
    n2 <- sample(10:50, 1)
    ans <- n1 + n2
    questions[i] <- paste0('What is ', n1, ' + ', n2, '?')
    answers[i] <- as.character(ans)
    distractors <- ans + sample(c(-10:-1, 1:10), 3)
    choices[i, ] <- as.character(sample(c(ans, distractors)))
}

df <- data.frame(Question = questions, Option = choices, Answer = answers,
                 Type = 'radio')
head(df, 3)
#>           Question Option.1 Option.2 Option.3 Option.4 Answer  Type
#> 1 What is 18 + 39?       67       52       64       57     57 radio
#> 2 What is 30 + 41?       74       62       78       71     71 radio
#> 3 What is 25 + 20?       45       38       37       55     45 radio
```

For items without a correct answer (e.g., Likert-type rating scales) the
`Answer` column is omitted, and the categories are scored in the order
the options are given (`Option.1` = 0, `Option.2` = 1, and so on).

## Running the interface

With these two objects an adaptive test is launched with a single call.
The interface opens in a web browser, and once the session is finished
the results are returned to R.

``` r

# non-adaptive questionnaire (no scoring)
res <- mirtCAT(df)

# fixed-order test, scored with the IRT model
res <- mirtCAT(df, mo)

# adaptive test: maximum-information item selection, starting with
# the most informative item at theta = 0
res <- mirtCAT(df, mo, criteria = 'MI', start_item = 'MI')
```

The many ways of changing the look and behaviour of the interface are
covered in the *Customizing the graphical user interface* tutorial.

## Running a CAT off-line

The GUI is not needed to study how a test will behave. Passing a
complete response pattern to `local_pattern` runs exactly the same CAT
algorithm, but responses are read from the supplied pattern rather than
from a respondent. Response patterns for a given latent trait value are
generated with
[`generate_pattern()`](https://philchalmers.github.io/mirtCAT/reference/generate_pattern.md).
When `df` is supplied the patterns contain the character response
options; otherwise they contain the integer category scores.

By default a session stops once the standard error of the ability
estimate falls below 0.3 (or the bank is exhausted). This small bank
cannot quite reach that precision, so a slightly more lenient `min_SEM`
is set through the `design` list here; stopping rules are discussed
fully in the *Stopping rules and classification* tutorial.

``` r

set.seed(42)
pat <- generate_pattern(mo, Theta = 0.5, df = df)
pat[1:6]
#> [1] "67" "71" "37" "50" "81" "56"

res <- mirtCAT(df, mo, criteria = 'MI', start_item = 'MI', local_pattern = pat,
               design = list(min_SEM = 0.4))
```

Because the GUI is not needed, `df` may also be omitted entirely, in
which case the integer response patterns are used directly.

``` r

pat_int <- generate_pattern(mo, Theta = 0.5)
res_int <- mirtCAT(mo = mo, criteria = 'MI', start_item = 'MI',
                   local_pattern = pat_int, design = list(min_SEM = 0.4))
print(res_int)
#>  n.items.answered   Theta_1 SE.Theta_1 True.Theta_1
#>                 9 0.4585684  0.3991695          0.5
```

When the integer pattern is created by
[`generate_pattern()`](https://philchalmers.github.io/mirtCAT/reference/generate_pattern.md)
the generating `Theta` is stored as an attribute of the pattern, and is
therefore reported alongside the estimates.

## Inspecting the results

The returned object has class `'mirtCAT'`. The
[`print()`](https://rdrr.io/r/base/print.html) method reports the number
of items administered along with the final estimates and their standard
errors.

``` r

print(res)
#>  n.items.answered   Theta_1 SE.Theta_1
#>                10 0.5335724  0.3917629
```

The [`summary()`](https://rdrr.io/r/base/summary.html) method gives the
full history of the session, including the raw and scored responses, the
order of administration, and the ability estimates and standard errors
after each response.

``` r

summary(res)
#> $final_estimates
#>             Theta_1
#> Estimates 0.5335724
#> SEs       0.3917629
#> 
#> $terminated_early
#> [1] TRUE
#> 
#> $raw_responses
#>  [1] "3" "3" "1" "4" "4" "4" "2" "4" "1" "4"
#> 
#> $scored_responses
#>  [1] 1 0 0 1 1 1 0 0 1 0
#> 
#> $items_answered
#>  [1] 20  3 15  2 24  6  5 14 16 21
#> 
#> $thetas_history
#>         Theta_1
#>  [1,] 0.0000000
#>  [2,] 0.6316691
#>  [3,] 0.3115067
#>  [4,] 0.1517400
#>  [5,] 0.3263732
#>  [6,] 0.5147458
#>  [7,] 0.6872276
#>  [8,] 0.5997825
#>  [9,] 0.4694778
#> [10,] 0.5838307
#> [11,] 0.5335724
#> 
#> $thetas_SE_history
#>         Theta_1
#>  [1,] 1.0000000
#>  [2,] 0.6752084
#>  [3,] 0.5533862
#>  [4,] 0.5101654
#>  [5,] 0.4807138
#>  [6,] 0.4639688
#>  [7,] 0.4535674
#>  [8,] 0.4292999
#>  [9,] 0.4104732
#> [10,] 0.4029738
#> [11,] 0.3917629
```

The [`plot()`](https://rdrr.io/r/graphics/plot.default.html) method
shows the progression of the estimates with (by default) \\\pm 1\\
standard error bands, which is a useful visual check of how quickly the
test converged.

``` r

plot(res)
```

![](getting-started_files/figure-html/unnamed-chunk-11-1.png)

``` r

plot(res, SE = 1.96)  # 95% confidence intervals
```

![](getting-started_files/figure-html/unnamed-chunk-11-2.png)

Individual elements may also be extracted directly from the object, such
as `res$thetas`, `res$SE_thetas`, `res$items_answered`, or
`res$raw_responses`.

``` r

res$items_answered
#>  [1] 20  3 15  2 24  6  5 14 16 21
res$thetas
#>        Theta_1
#> [1,] 0.5335724
```

## Where to next

- *Item selection and ability estimation* shows the available `criteria`
  and `method` options, and how to step through a CAT one item at a
  time.
- *Stopping rules and classification* describes the `design` list in
  detail.
- *Monte Carlo simulations* scales the off-line approach above to many
  simulees.
