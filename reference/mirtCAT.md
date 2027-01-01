# Generate an adaptive or non-adaptive test HTML interface

Provides tools to generate an HTML interface for creating adaptive and
non-adaptive educational and psychological tests using the
[`shiny`](https://rdrr.io/pkg/shiny/man/shiny-package.html) package.
Suitable for applying unidimensional and multidimensional computerized
adaptive tests using item response theory methodology. Test scoring is
performed using the
[`mirt`](https://philchalmers.github.io/mirt/reference/mirt.html)
package. However, if no scoring is required (i.e., a standard survey)
then defining a
[`mirt`](https://philchalmers.github.io/mirt/reference/mirt.html) object
may be omitted.

## Usage

``` r
mirtCAT(
  df = NULL,
  mo = NULL,
  method = "MAP",
  criteria = "seq",
  start_item = 1,
  local_pattern = NULL,
  AnswerFuns = list(),
  design_elements = FALSE,
  cl = NULL,
  progress = FALSE,
  primeCluster = TRUE,
  customTypes = list(),
  design = list(),
  shinyGUI = list(),
  preCAT = list(),
  ...
)

# S3 method for class 'mirtCAT'
print(x, ...)

# S3 method for class 'mirtCAT'
summary(object, sort = TRUE, ...)

# S3 method for class 'mirtCAT'
plot(
  x,
  pick_theta = NULL,
  true_thetas = TRUE,
  SE = 1,
  main = NULL,
  par.strip.text = list(cex = 0.7),
  par.settings = list(strip.background = list(col = "#9ECAE1"), strip.border = list(col =
    "black")),
  scales = list(x = list(rot = 90)),
  ...
)
```

## Arguments

- df:

  a `data.frame` containing the `character` vector inputs required to
  generate GUI questions through shiny. If `factor`s are supplied
  instead of `character` vectors then the inputs will be coerced using
  the [`as.character()`](https://rdrr.io/r/base/character.html) function
  (set `stringsAsFactors = FALSE` when defining a `data.frame` to avoid
  this). Each row in the object corresponds to a unique item. The object
  supports the follow column name combinations as inputs to specify the
  type of response format, questions, options, answers, and stems:

  `Type`

  :   Indicates the type of response input to use from the shiny
      package. The supported types are: `'radio'` for radio buttons
      ([`radioButtons`](https://rdrr.io/pkg/shiny/man/radioButtons.html)),
      `'select'` for a pull-down box for selecting inputs
      ([`selectInput`](https://rdrr.io/pkg/shiny/man/selectInput.html)),
      `'rankselect'` for a set of pull-down boxes rank-ordering inputs
      ([`selectInput`](https://rdrr.io/pkg/shiny/man/selectInput.html))
      associated with each option supplied, `'text'` and `'textArea'`
      for requiring typed user input
      ([`textInput`](https://rdrr.io/pkg/shiny/man/textInput.html) and
      [`textAreaInput`](https://rdrr.io/pkg/shiny/man/textAreaInput.html)),
      `'checkbox'` for allowing multiple responses to be checked off
      ([`checkboxGroupInput`](https://rdrr.io/pkg/shiny/man/checkboxGroupInput.html)),
      `'slider'` for generating slider inputs
      ([`sliderInput`](https://rdrr.io/pkg/shiny/man/sliderInput.html)),
      or `'none'` for presenting only an item stem with no selection
      options. Note that slider inputs require additional arguments to
      be passed; see `...` instructions below).

      Additionally, if the above types are not sufficient for the
      desired output then users can create their own response formats
      and inputs via the `customTypes` list input (see below). E.g., if
      a function with the name `'MyTableQuestion'` is supplied to
      `customTypes` then supplying this type to the `df` will use this
      function for the respective item. Note that this is more advanced
      and requires a working knowledge of shiny's design, inputs, and
      specifications. This is generally for advanced users to use on an
      as-per-needed basis.

  `Question`

  :   A character vector containing all the questions or stems to be
      generated. By default these character vectors are passed to
      [`HTML`](https://rstudio.github.io/htmltools/reference/HTML.html),
      and therefore allow for HTML tags to be included directly. For
      example, the following example defines two stems, where the second
      uses an emphasis tag to provide italics.

      `Question = c('This is the first item stem.', 'This is the <em>second</em> item stem.'))`

      Alternatively, if tag constructor function are preferred these
      need only be wrapped within a final call to
      [`as.character`](https://rdrr.io/r/base/character.html) to coerce
      the shiny.tag expressions into suitable character vectors of HTML
      code. For example, the above could be expressed as

      `Question = c('This is the first item stem.', as.character(div('This is the', em('second'), 'item stem.')))`

      Moreover, because this input must be a character vector, the use
      of [`sapply`](https://rdrr.io/r/base/lapply.html) in concert with
      [`as.character`](https://rdrr.io/r/base/character.html) can apply
      this conversion to all elements (often redundantly). Here's an
      example of this format:


                              Question = sapply(list('This is the first item stem.',
                                  div('This is the', em('second'), 'item stem.'),
                                  div('This is the', strong('third'), br(), br(), 'item stem.'),
                                  div('Fourth with some code:', code('obj <- 42'))),
                              as.character)
                 

  `Option.#`

  :   Names pertaining to the possible response options for each item,
      where the \# corresponds to the specific category. For instance, a
      test with 4 unique response options for each item would contain
      the columns (`Option.1`, `Option.2`, `Option.3`, `Option.4`). If,
      however, some items have fewer categories than others then `NA`'s
      can be used for response options that do not apply.

  `Answer` or `Answer.#`

  :   (Optional) A character vector (or multiple character vectors)
      indicating the scoring key for items that have correct answer(s).
      If there is no correct answer for a question then a value of `NA`
      must be declared.

      Note that 'scoring' some item response data can be ambiguous
      depending on the stimuli provided, which requires greater
      attention. For example, when using `'rankselect'`: should partial
      scoring be used if the ranks are mostly correct; should partial
      scoring be used if the response are only off by a ranking constant
      (e.g., correct rank is 1-2-3-4-5, but the respondent ranks
      2-3-4-5-1, in which case four relative rankings are correct but 1
      is incorrect); should a 0-1 scoring be used to indicate none-all
      correct?. When this type of ambiguity exists in the
      multiple-answers cases it is strongly recommended to use the
      `AnswerFuns` argument instead for better functional control

  `Forced`

  :   (Optional) logical vector indicating whether the respondent is
      forced (`TRUE`) or not (`FALSE`) to include a response for the
      respective item. If omitted from the `df` definition this will be
      automatically set to `TRUE` for each item. For surveys, it is
      generally recommended to set this to `FALSE` to allow respondents
      the ability to not answer questions they may be uncomfortable
      answering

  `Stem`

  :   (Optional) a character vector of absolute or relative paths
      pointing external markdown (.md) or HTML (.html) files to be used
      as item stems. `NA`s are used if the item has no corresponding
      file.

  `Timer`

  :   (Optional) a numeric vector indicating a time limit (in seconds)
      for each respective item. If a response is not provided before
      this limit then the question will automatically advance to the
      next selected item. The values `NA` and `Inf` indicate no time
      limit for the respective items. Note that this option can only be
      used when `df$Forced = TRUE`

  `Mastery`

  :   (Optional) a logical vector indicating whether the item must be
      mastered prior to continuing. Naturally, this requires that one or
      more `Answers` are provided, or suitable functions for scoring are
      supplied

  `HTMLOptions`

  :   (Optional) a logical vector indicating whether the respective
      `Option.#` terms should be wrapped within an
      [`HTML`](https://rstudio.github.io/htmltools/reference/HTML.html)
      function and rendered for suitable shiny inputs (e.g., radio
      buttons). This is a short-hand wrapper to the more flexible
      `choiceNames` approach, which can be used to wrap option inputs
      with alternative functions.

  `...`

  :   In cases where `'slider'` inputs are used instead only the
      `Question` input is required along with (at minimum) a `min`,
      `max`, and `step` column. In rows where the `Type == 'slider'` the
      column names will correspond to the input arguments to
      [`sliderInput`](https://rdrr.io/pkg/shiny/man/sliderInput.html).
      Other input column options such as `step`, `round`, `pre`, `post`,
      `ticks`, `inline`, `placeholder`, `width`, and `size` are also
      supported for the respective input types.

- mo:

  single group object defined by the
  [`mirt::mirt()`](https://philchalmers.github.io/mirt/reference/mirt.html)
  function. This is required if the test is to be scored adaptively or
  non-adaptively, but not required for general questionnaires. The
  object can be constructed by using the
  [`generate.mirt_object`](https://philchalmers.github.io/mirtCAT/reference/generate.mirt_object.md)
  function if population parameters are known or by including a
  calibrated model estimated from the
  [`mirt`](https://philchalmers.github.io/mirt/reference/mirt.html)
  function with real data. Any `itemtype` with a fixed set of response
  categories is supported, except for `'ULL'`, `'lca'`, and user-defined
  items

- method:

  argument passed to
  [`mirt::fscores()`](https://philchalmers.github.io/mirt/reference/fscores.html)
  for computing new scores in the CAT stage, with the addition of a
  `'fixed'` input to keep the latent trait estimates fixed at the
  previous values. When `method = 'ML'`, if there is no variability in
  the given response pattern during the CAT (i.e., the participant is
  responding completely correctly or completely incorrectly) then the
  method will temporarily be set to MAP until sufficient response
  variability is present. Default is 'MAP'

- criteria:

  adaptive criteria used, default is to administer each item
  sequentially using `criteria = 'seq'`.

  Possible inputs for unidimensional adaptive tests include: `'MI'` for
  the maximum information, `'MEPV'` for minimum expected posterior
  variance, `'MLWI'` for maximum likelihood weighted information,
  `'MPWI'` for maximum posterior weighted information, `'MEI'` for
  maximum expected information, and `'IKLP'` as well as `'IKL'` for the
  integration based Kullback-Leibler criteria with and without the prior
  density weight, respectively, and their root-n items administered
  weighted counter-parts, `'IKLn'` and `'IKLPn'`.

  Possible inputs for multidimensional adaptive tests include: `'Drule'`
  for the maximum determinant of the information matrix, `'Trule'` for
  the maximum (potentially weighted) trace of the information matrix,
  `'Arule'` for the minimum (potentially weighted) trace of the
  asymptotic covariance matrix, `'Erule'` for the minimum value of the
  information matrix, and `'Wrule'` for the weighted information
  criteria. For each of these rules, the posterior weight for the latent
  trait scores can also be included with the `'DPrule'`, `'TPrule'`,
  `'APrule'`, `'EPrule'`, and `'WPrule'`, respectively.

  Applicable to both unidimensional and multidimensional tests are the
  `'KL'` and `'KLn'` for point-wise Kullback-Leibler divergence and
  point-wise Kullback-Leibler with a decreasing delta value
  (`delta/sqrt(n)`, where `n` is the number of items previous answered),
  respectively. The `delta` criteria is defined in the `design` object

  Non-adaptive methods applicable even when no `mo` object is passed
  are: `'random'` to randomly select items, and `'seq'` for selecting
  items sequentially.

- start_item:

  two possible inputs to determine the starting item are available.
  Passing a number will indicate the specific item to be used as the
  start item; default is 1, which selects the first item in the defined
  test/survey. If a character string is passed then the item will be
  selected from one of the item selections criteria available (see the
  `criteria` argument). For off-line runs where a `local_pattern` input
  is used then a vector of numbers/characters may be supplied and will
  be associated with each row response vector

- local_pattern:

  a character/numeric matrix of response patterns used to run the CAT
  application without generating the GUI interface. This option requires
  complete response pattern(s) to be supplied. `local_pattern` is
  required to be numeric if no `questions` are supplied, and the
  responses must be within a valid range of the defined `mo` object.
  Otherwise, it must contain character values of plausible responses
  which corresponds to the answer key and/or options supplied in `df`.
  If the object contains an attribute `'Theta'` then these values will
  be stored within the respective returned objects. See
  [`generate_pattern`](https://philchalmers.github.io/mirtCAT/reference/generate_pattern.md)
  to generate response patterns for Monte Carlo simulations

- AnswerFuns:

  a list with the length equal to the number of items in the item bank
  consisting of user-defined functions. These functions are used to
  determine whether a given response obtained from the GUI is 'correct'
  or 'incorrect' by returning a logical scalar value, while `NA`'s must
  be used to indicate `AnswerFuns` should not be used for a given item.
  Note that `AnswerFuns` is given priority over the answers provided by
  `df`, therefore any answers provided by `df` will be entirely ignored.

  For example, the following provides a customized response function for
  the first item.


         AnswerFuns <- as.list(rep(NA, nrow(df)))
         AnswerFuns[[1]] <- function(input) input == '10' || to.lower(input) == 'ten'

- design_elements:

  logical; return an object containing the test, person, and design
  elements? Primarily this is to be used with the
  [`findNextItem`](https://philchalmers.github.io/mirtCAT/reference/findNextItem.md)
  function

- cl:

  an object definition to be passed to the parallel package (see
  [`?parallel::parLapply`](https://rdrr.io/r/parallel/clusterApply.html)
  for details). If defined, and if `nrow(local_pattern) > 1`, then each
  row will be run in parallel to help decrease estimation times in
  simulation work

- progress:

  logical; print a progress bar to the console with the `pbapply`
  package for given response patterns? Useful for gauging how long Monte
  Carlo simulations will take to finish

- primeCluster:

  logical; when a `cl` object is supplied, should the cluster be primed
  first before running the simulations in parallel? Setting to `TRUE`
  will ensure that using the cluster will be optimal every time a new
  `cl` is defined. Default is `TRUE`

- customTypes:

  an optional list input containing functions for Designing Original
  Graphical Stimuli (DOGS). DOGS elements in the input list must contain
  a unique name, and the item with which it is associated must be
  declared in the a `df$Type` input. The functions defined must be of
  the form

      myDOGS <- function(inputId, df_row) ...

  and must return, at the very minimum, an associated `shiny` input
  object that makes use of the `inputId` argument (e.g.,
  [`radioButtons`](https://rdrr.io/pkg/shiny/man/radioButtons.html)).
  Any valid shiny object can be returned, including lists of shiny
  objects. As well, the `df_row` argument contains any extra information
  the users wishes to obtain from the associated row in the `df` object.

  The following is a simple example of DOGS for a true-false question
  and how it is passed:


      good_dogs <- function(inputId, df_row){
         return(list(h2('This statement is false'),
                     radioButtons(inputId = inputId, label='',
                                  choices = c('True', 'False'), selected = '')
              ))
         }

      df <- data.frame(Question = '', ..., Type = 'Doug')
      results <- mirtCAT(df=df, customTypes = list(Doug = good_dogs))

  *IMPORTANT*: When using the custom inputs the select defined `Type`
  must be unique, even when the function defined (e.g., `good_dog`
  above) is recycled. Hence, if two items were to use the `good_dog`
  function then `df` should be defined as something like
  `df$Type <- c('Doug1', 'Doug2')` with the associated
  `customTypes = list(Doug1=good_dog, Doug2=good_dog)`

- design:

  a list of design based control parameters for adaptive and
  non-adaptive tests. These can be

  `min_SEM`

  :   Default is `rep(0.3, nfact)`; minimum standard error or
      measurement to be reached for the latent traits (thetas) before
      the test is stopped. If the test is multidimensional, either a
      single value or a vector of values may be supplied to provide SEM
      criteria values for each dimension

  `delta_thetas`

  :   Default is `rep(0, nfact)`; stopping criteria based on the change
      in latent trait values (e.g., a change from `theta = 1.5` to
      `theta = 1.54` would stop the CAT if `delta_thetas = 0.05`). The
      default disables this stopping criteria

  `thetas.start`

  :   a numeric vector of starting values for the theta parameters
      (default is `rep(0, nfact)`) or an `matrix` with N rows and nfact
      columns, where N is equal to `nrow(local_pattern)`

  `min_items`

  :   minimum number of items that must be answered before the test is
      stopped. Default is `1`

  `max_items`

  :   maximum number of items that can be answered. Default is the
      length of the item bank

  `max_time`

  :   maximum time allowed for the generated GUI, measured in seconds.
      For instance, if the test should stop after 10 minutes then the
      number 600 should be passed (10 \* 60). Default is `Inf`,
      therefore no time limit

  `quadpts`

  :   Number of quadrature points used per dimension for integration (if
      required). Default is identical to scheme in
      [`fscores`](https://philchalmers.github.io/mirt/reference/fscores.html)

  `theta_range`

  :   upper and lower range for the theta integration grid. Used in
      conjunction with `quadpts` to generate an equally spaced
      quadrature grid. Default is `c(-6,6)`

  `allow_constrain_breaks`

  :   logical; should the test be allowed to terminate in the middle of
      administering the items in an (un)ordered testlet set specified in
      `constraints`? Default is `FALSE`

  `weights`

  :   weights used when `criteria == 'Wrule'`, but also will be applied
      for weighted trace functions in the T- and A-rules. The default
      weights the latent dimensions equally. Default is `rep(1, nfact)`,
      where `nfact` is the number of test dimensions

  `KL_delta`

  :   interval range used when `criteria = 'KL'` or `criteria = 'KLn'`.
      Default is `0.1`

  `content`

  :   an optional character vector indicating the type of content
      measured by an item. Must be supplied in conjunction with
      `content_prop`

  `content_prop`

  :   an optional named numeric vector indicating the distribution of
      item content proportions. A `content` vector must also be supplied
      to indicate the item content membership. For instance, if
      `content` contains three possible item content domains 'Addition',
      'Subtraction', and 'Multiplication', and the test should contain
      approximately half multiplication and a quarter of both addition
      and subtraction, then a suitable input would be

      `content_prop = c('Addition'=0.25, 'Subtraction'=0.25, 'Multiplication'=.5)`

      Note that `content_prop` must sum to 1 in order to represent valid
      population proportions.

  `classify`

  :   a numeric vector indicating cut-off value(s) for classification
      above or below some prior threshold. Default does not use the
      classification scheme

  `classify_CI`

  :   a numeric vector indicating the confident intervals used to
      classify individuals being above or below values in `classify`.
      Values must be between 0 and 1 (e.g., 0.95 gives 95% confidence
      interval)

  `sprt_lower`

  :   a numeric vector indicating lower cut-off value(s) for
      classification above or below some prior threshold using the
      sequential probability ratio test. Default does not use the
      classification scheme

  `sprt_upper`

  :   a numeric vector indicating upper cut-off value(s) for
      classification above or below some prior threshold using the
      sequential probability ratio test. Default does not use the
      classification scheme. For multidimensional tests `sprt_lower` and
      `sprt_upper` define the two hypothesized points in the latent
      trait space (each of length 1, which is recycled, or of length
      `nfact`), and the type of decision(s) made is controlled by
      `sprt_type`

  `sprt_type`

  :   a character string indicating how the SPRT classification is
      applied to multidimensional tests. The default, `'composite'`,
      makes one whole-test decision by comparing the likelihood at the
      two hypothesized points defined by `sprt_lower` and `sprt_upper`.
      Using `'dimension'` instead performs a separate SPRT for each
      dimension, where only the respective dimension is set to its
      `sprt_lower` and `sprt_upper` values while the remaining
      dimensions are fixed at their current estimates. Decisions for
      each dimension are retained once made, and the session terminates
      once a decision has been made for all dimensions. Has no effect
      for unidimensional tests

  `sprt_alpha`

  :   a numeric vector indicating the lower-bound error rate to use for
      SPRT. Default is .05

  `sprt_beta`

  :   a numeric vector indicating the upper-bound error rate to use for
      SPRT. Default is .05

  `exposure`

  :   a numeric vector specifying the amount of exposure control to
      apply for each successive item (length must equal the number of
      items). Note that this includes the first item as well when a
      selection criteria is specified, therefore if a specific first
      item should be used then the first element to `exposure` should
      be 1. The default uses no exposure control.

      If the item exposure is greater than 1 then the `n` most optimal
      criteria will be randomly sampled from. For instance, if
      `exposure[5] == 3`, and `criteria = 'MI'`, then when the fifth
      item is to be selected from the remaining pool of items the top 3
      candidate items demonstrating the largest information criteria
      will be sampled from. Naturally, the first and last elements of
      `exposure` are ignored since exposure control will be meaningless.

      If all elements in `exposure` are between 0 and 1 then the
      Sympson-Hetter exposure control method will be implemented. In
      this method, an item is administered only if it passes a
      probability simulation experiment; otherwise, it is removed from
      the item pool. Values closer to 1 are more likely to appear in the
      test, while value closer to 0 are more likely to be randomly
      discarded. If all of the remaining items in the pool have been
      discarded then the discarded items are considered again so that
      the session can continue.

  `constraints`

  :   A named list declaring various item selection constraints for
      which particular item, where each list element is a vector of item
      numbers. Unless otherwise stated, multiple elements can be
      declared (e.g., `list(ordered = c(1:5), ordered = c(7:9))` is
      perfectly acceptable). These include:

      `not_scored`

      :   declaring items that can be selected but will not be used in
          the scoring of the CAT. This is primarily useful when
          including experimental items for future CATs. Only one vector
          of `not_scored` elements can be supplied

      `excluded`

      :   items which should not actually appear in the session (useful
          when re-testing participants who have already seen some of the
          items). Only one vector of `excluded` elements can be
          supplied. A numeric `start_item` may not be an excluded item,
          though when the default `start_item = 1` is excluded the first
          non-excluded item is used instead

      `independent`

      :   declaring which items should never appear in the same CAT
          session. Use this if, for example, item 1 and item 10 have
          very similar questions types and therefore should not appear
          within the same session

      `ordered`

      :   if one item is selected during the CAT, administer this
          particular group of items in order according to the specified
          sequence

      `unordered`

      :   same as ordered, except the items in the group will be
          selected at random until the group is complete

  `customUpdateThetas`

  :   a more advanced function of the form
      `customUpdateThetas <- function(design, person, test)` to update
      the ability/latent trait estimates throughout the CAT (or more
      generally, scoring) session. The `design`, `person`, and `test`
      are the same as in `customNextItem`. The latent trait terms are
      updated directly in the `person` object, which is a
      `ReferenceClasses` type, and therefore direct assignment to the
      object will modify the internal elements. Hence, to avoid manual
      modification users can pass the latent trait estimates and their
      respective standard errors to the associated
      `person$Update_thetas(theta, theta_SE)` function. Note that the
      [`fscores()`](https://philchalmers.github.io/mirt/reference/fscores.html)
      function can be useful here to capitalize on the estimation
      algorithms implemented in `mirt`.

      For example, a minimal working function would look like the
      following (note the use of
      [`rbind()`](https://rdrr.io/r/base/cbind.html) to append the
      history terms in the `person` object):


                 myfun <- function(design, person, test){
                     mo <- extract.mirtCAT(test, 'mo')
                     responses <- extract.mirtCAT(person, 'responses')
                     tmp <- fscores(mo, response.pattern = responses)
                     person$Update_thetas(tmp[,'F1'],
                                          tmp[,'SE_F1', drop=FALSE])
                     invisible()
                  }
              

      Additionally, if the function returns a named `list` then each
      element is stored in (or replaces the respective element in) the
      `person$state` list. These elements can then be accessed in
      subsequent calls to `customNextItem`, `customStop`, and
      `customUpdateThetas` via `extract.mirtCAT(person, 'state')`, and
      are returned in the `state` element of the final `mirtCAT` object.
      This is useful for storing auxiliary quantities computed while
      scoring (e.g., posterior classification probabilities) so that
      they need not be recomputed. Returning `NULL` or
      [`invisible()`](https://rdrr.io/r/base/invisible.html) retains the
      previous behaviour.

  `customNextItem`

  :   a more advanced function of the form
      `customNextItem <- function(design, person, test)` to use a
      customized item selection method. This requires more complex
      programming and understanding of `mirtCAT`s internal elements, and
      it's recommended to initially use a
      [`browser`](https://rdrr.io/r/base/browser.html) to understand the
      state of the input arguments. When defined, all but the
      `not_scored` input to the optional `constraints` list will be
      ignored.

      Use this if you wish to program your item selection techniques
      explicitly, though this can be combined the internal
      [`findNextItem`](https://philchalmers.github.io/mirtCAT/reference/findNextItem.md)
      function with analogous inputs. Function must return a single
      integer value indicating the next item to administer or an `NA`
      value to indicate that the test should be terminated. See
      [`extract.mirtCAT`](https://philchalmers.github.io/mirtCAT/reference/extract.mirtCAT.md)
      for details on how to extract and manipulate various internal
      elements from the required functional arguments.

      Note that the latent trait estimates are updated (using `method`,
      or `customUpdateThetas` if supplied) after each response and
      before `customNextItem` is called; hence, when `NA` is returned
      the final estimates are those based on all administered items, and
      are identical to scoring the same response pattern with
      [`fscores`](https://philchalmers.github.io/mirt/reference/fscores.html)
      using the same `method`. Similarly, selecting the item with the
      largest `iteminfo(extract.item(mo, i), Theta)` among the items in
      `extract.mirtCAT(person, 'items_in_bank')` with
      `Theta = extract.mirtCAT(person, 'thetas')` reproduces
      `criteria = 'MI'`; differences will occur if a different latent
      trait estimate is used (e.g., an EAP estimate when
      `method = 'MAP'`, the default) or if the index of the maximum is
      computed with respect to the remaining items without mapping it
      back to the original item locations

  `customStop`

  :   an optional user defined function used to stop the CAT session.
      Must return a single logical value (`TRUE/FALSE`) to indicate
      whether the CAT session should be terminated (`TRUE`). This
      function must be defined with the structure
      `customStop <- function(design, person, test) ...`.

      By default this is treated as an additional stopping rule: the
      session terminates when either the internal stopping rules (e.g.,
      `max_items`, `min_SEM`, `delta_thetas`, `max_time`, classification
      criteria) are satisfied or when `customStop` returns `TRUE`. The
      function is only evaluated once at least `min_items` items have
      been administered and the internal rules have not already
      terminated the session, and a `TRUE` value will not terminate the
      session in the middle of an `ordered`/`unordered` constraint set
      (unless `allow_constrain_breaks = TRUE`). Sessions terminated by
      `customStop` are flagged with `terminated_early = TRUE`

  `customStop_only`

  :   logical; if `TRUE` the `customStop` function replaces all of the
      internal stopping rules, including `min_items`, `max_items`,
      `min_SEM`, and `max_time`, and is evaluated after every response.
      In this case the session only terminates when `customStop` returns
      `TRUE`, when `customNextItem` returns `NA`, or when all items in
      the bank have been administered. Default is `FALSE`

  `constr_fun`

  :   (WARNING: supplying this function will disable a number of the
      heuristic item selection constraints in the `constraints` list as
      a consequence; namely, all list options except for
      `"not_scored"`).

      This argument contains an optional user-defined function of the
      form `function(design, person, test)` that returns a `data.frame`
      containing the left hand side, relationship, and right hand side
      of the constraints for
      [`lp`](https://rdrr.io/pkg/lpSolve/man/lp.html). Each row
      corresponds to a constraint, while the number of columns should be
      equal to the number of items plus 2. Note that the column names of
      the returned `data.frame` object do not matter.

      For example, say that for a given test the user wants to add the
      constraint that exactly 10 items should be administered to all
      participants, and that items 1 and 2 should not be included in the
      same test. The input would then be defined as

          const_fun <- function(design, person, test){
                 nitems <- extract.mirt(test@mo, 'nitems')
                 lhs <- matrix(0, 2, nitems)
                 lhs[1, ] <- 1
                 lhs[2, c(1,2)] <- 1
                 data.frame(item=lhs, relation=c("==", "<="), value=c(10, 1))
               }

      The definition above corresponds to the constraints
      `1 * x1 + 1 * x2 + ... + 1 * xn = 10` and
      `1 * x1 + 1 * x2 + 0 * x3 + ... + 0 * xn <= 1` , where the `x`
      terms represent binary indicators for each respective item which
      the optimizer is searching through. Given some objective vector
      supplied to
      [`findNextItem`](https://philchalmers.github.io/mirtCAT/reference/findNextItem.md),
      the most optimal 10 items will be selected which satisfy these two
      constraints, meaning that 1) exactly 10 items will be
      administered, and 2) if either item 1 or 2 were selected these two
      items would never appear in the same test form (though neither is
      forced to appear in any given test). See
      [`findNextItem`](https://philchalmers.github.io/mirtCAT/reference/findNextItem.md)
      for further details and examples

  `shadow`

  :   either `TRUE` or a list, used to select items with the shadow
      testing approach (van der Linden, 2005). Default does not use
      shadow testing.

      Before each item is selected a complete test with `max_items`
      items (which must be supplied) is assembled via
      [`lp`](https://rdrr.io/pkg/lpSolve/man/lp.html). This test
      contains all previously administered items, satisfies all of the
      constraints below, and maximizes the sum of the `criteria` values
      over the remaining items. The best remaining item in this test is
      then administered. The following design elements are treated as
      constraints:

      `content`

      :   the number of items in each content domain. By default this is
          `content_prop * max_items`, rounded down for the minimum and
          up for the maximum. Alternatively,
          `shadow = list(content_bounds = ...)` accepts a two-column
          matrix with the minimum and maximum number of items, and one
          named row per content domain, in which case `content_prop` is
          not required

      `constraints`

      :   at most one item from each `independent` set (i.e., enemy
          items) is included, `ordered` and `unordered` sets are
          included completely or not at all, and `excluded` items are
          never included

      `exposure`

      :   values between 0 and 1 are the probabilities that each item is
          eligible for a given examinee, determined once before the
          first item. Alternatively, `shadow = list(exposure_max = ...)`
          accepts a target maximum exposure rate for all items, where
          the probabilities are updated after each examinee in an
          off-line run (van der Linden and Veldkamp, 2004). Observed
          rates can be slightly above the target. Eligibility is ignored
          for an examinee if no shadow test exists without the
          ineligible items. Integer values of `exposure` sample from the
          best items in the shadow test

      `constr_fun`

      :   any further constraints, which are added to those above

      The first item is also selected from a shadow test unless
      `start_item` is specified. Because constraints such as minimum
      content counts only hold for the complete test, `min_items`
      defaults to `max_items`; use a smaller value to allow the other
      stopping rules to terminate the test early. For multidimensional
      tests criteria which include the prior information (e.g.,
      `'DPrule'`) are recommended because the information matrix is
      singular for the first few items otherwise.

      The returned object contains a `shadow` list with the `eligible`
      items, their `eligibility_prob`, whether eligibility was ignored
      (`relaxed`), and the assembled shadow `tests`. For multiple
      examinees the `eligibility_prob` vector of the last one can be
      supplied to `exposure` in a live session. Not available with
      `preCAT`, `customNextItem`, or `customStop_only`

  `test_properties`

  :   a user-defined `data.frame` object to be used with a supplied
      `customNextItem` function. This should be used to define
      particular properties inherent to the test items (e.g., whether
      they are experimental, have a particular weighting scheme, should
      only be used for one particular group of individuals, and so on).
      The number of rows must be equal to the number of items in the
      item bank, and each row corresponds to the respective item. This
      input appears within the internal `design` object in a
      `test_properties` slot.

  `person_properties`

  :   a user-defined `data.frame` object to be used with a supplied
      `customNextItem` function. This should be used to define
      particular properties inherent to the individuals participants
      (e.g., known grouping variable, age, whether they've taken the
      test before (and which items they took), and so on). In off-line
      simulations, the number of rows must be equal to the number of
      participants. This input appears within the internal `design`
      object in a `person_properties` slot; for Monte Carlo simulations,
      rows should be manually indexed using the `person$ID` slot.

- shinyGUI:

  a list of GUI based parameters to be over-written. These can be

  `title`

  :   A character string for the test title. Default is `'mirtCAT'`

  `authors`

  :   A character string for the author names. Default is
      `'Author of survey'`. If the input is an empty string (`''`) then
      the author information will be omitted in the GUI

  `instructions`

  :   A two part character vector indicating how to use the GUI. Default
      is:

          c("To progress through the interface, click on the action button below.",
                 "Next")

      The second part of the character vector provides the name for the
      action button.

  `itemtimer`

  :   A character string to display the item-timer clock. Default is
      `'Item timer: '`

  `incorrect`

  :   A character string to display in case of a failed response.
      Default is
      `'The answer provided was incorrect. Please select an alternative.'`

  `failpass`

  :   A character string to display in case of a failed password input.
      Default is
      `'Incorrect Login Name/Password. Please try again (you have %s attempts remaining).'`

  `timemsg`

  :   A three part character vector indicating words for hour, minute,
      second & and. Default is
      `c('hour ','minutes ','seconds ', 'and ')`

  `firstpage`

  :   The first page of the shiny GUI. Default prints the title and
      information message.


                   list(h1('Welcome to the mirtCAT interface'),
                        sprintf('The following interface was created using the mirtCAT package v
                        To cite the package use citation(\'mirtCAT\') in R.',
                           packageVersion("mirtCAT")))
                   

      If an empty list is passed, this page will be skipped.

  `begin_message`

  :   Text to display on the page prior to beginning the CAT. Default is
      `"Click the action button to begin."` for scored tests whereby a
      `mo` object has been include, while the default is `""` for
      non-scored tests (which disables the page). When `preCAT$tutorial`
      is used this page follows the practice items, and the default
      states that these are complete

  `demographics`

  :   A person information page used in the GUI for collecting
      demographic information, generated using tools from the shiny
      package. For example, the following code asks the participants
      about their Gender:


                   list(selectInput(inputId = 'gender',
                            label = 'Please select your gender.',
                            choices = c('', 'Male', 'Female', 'Other'),
                            selected = ''))
                  

      By default, the demographics page is not included.

  `demographics_inputIDs`

  :   a character vector required if a custom demographics input is
      used. Default is `demographics_inputIDs = 'gender'`, corresponding
      to the `demographics` default

  `stem_default_format`

  :   `shiny` function used for the stems of the items. Default uses the
      [`HTML`](https://rstudio.github.io/htmltools/reference/HTML.html)
      wrapper, allowing for HTML tags to be included directly in the
      character vector definitions. To change this to something
      different, like
      [`h5`](https://rstudio.github.io/htmltools/reference/builder.html)
      for example, pass `stem_default_format = shiny::h5` to the
      `shinyGUI` list

  `temp_file`

  :   a character vector indicating where a temporary .rds file
      containing the response information should be saved while the GUI
      is running. The object will be saved after each item is
      successfully completed. This is used to save response information
      to the hard drive in case there are power outages or unexpected
      computer restarts.

      If `NULL`, no temp file will be created. Upon completion of the
      test, the temp file will be deleted. If a file already exists,
      however, then this will be used to resume the GUI at the last
      location where the session was interrupted

  `lastpage`

  :   A function printing the last message, indicating that the test has
      been completed (i.e., criteria has been met). The function
      requires exactly one argument (called `person`), where the input
      argument is the person object that has been updated throughout the
      test. The default function is

          function(person){
                              return(list(h5("You have successfully completed the interface.
                                             It is now safe to leave the application.")))
                               } 

  `css`

  :   a character string defining CSS elements to modify the GUI
      presentation elements. The input string is passed to the argument
      `tags$style(HTML(shinyGUI$css))` prior to constructing the user
      interface, and is applied after the default mirtCAT styling so
      that any rules supplied here take precedence

  `theme`

  :   a character definition for the `shinytheme` package to globally
      change the GUI theme. When omitted, the default mirtCAT styling is
      used (see
      `system.file("css", "mirtCAT.css", package = "mirtCAT")`). Use
      `theme = 'classic'` to obtain the plain Bootstrap appearance used
      in mirtCAT versions prior to 1.15

  `choiceNames`

  :   a list containing the `choiceNames` input for each respective item
      when the input is 'radio' or 'checkbox' (see
      [`radioButtons`](https://rdrr.io/pkg/shiny/man/radioButtons.html)),
      where each element is itself a list of instructions.

      This is used to modify the output of the controllers using
      suitable HTML code. If a row in `df` should not have a customized
      names then supplying the value `NULL` in the associated list
      element will use the standard inputs instead. Alternatively, if
      specified the names of the elements to this list can be used to
      match the rownames of the `df` object to avoid the use of `NULL`
      placeholders

  `choiceValues`

  :   associated values to be used along with `choiceNames` (see above)

  `time_before_answer`

  :   a numeric value representing the number of seconds that must have
      elapsed when `df$Forced = FALSE` before a response can be provided
      or skipped. This is used to control accidental skips over items
      when responses are not forced. Default is 1, indicating one full
      second

  `password`

  :   a `data.frame` object indicating the user name (optional) and
      password required prior to beginning the CAT. Possible options are

      No User Information

      :   a single row `data.frame`. Each column supplied in this case
          will be associated with a suitable password for all
          individuals. Naturally, if only 1 column is defined then there
          is only 1 global password for all users

      User Information Pairing

      :   a multi-row `data.frame` where the first column represents the
          user name and all other columns as the same as the first
          option. E.g., if two users ('name1' and 'name2') are given the
          same password '1234' then
          `password = data.frame(User = c('user1', 'user2'), Password = rep('1234', 2))`

  `max_password_attempts`

  :   number of attempts allowed to provide a correct `password` before
      the session is refused. Default is 3

  `response_msg`

  :   string to print when valid responses are required but the users
      does not provide a valid input. Default is
      `"Please provide a suitable response"`

  `ui`

  :   a shiny UI function used to define the interface. If `NULL`, the
      default one will be used. See `mirtCAT:::default_UI` for the
      internal code definition

  `fullscreen`

  :   logical; run the session in a full-screen browser window that
      covers the desktop until the window is closed? Default is `FALSE`,
      which uses the default web browser. Setting to `TRUE` requires
      Google Chrome, Microsoft Edge, or Chromium to be installed, where
      the first of these located is used. Alternatively, a character
      string with the path to one of these browsers' executable may be
      supplied.

      The window has no controls of its own, therefore a button to close
      it is added to the last page. The session can be left early by
      pressing Alt+F4 (Cmd+Q on macOS), in which case the responses
      collected up to that point are returned. Note that this is not a
      secure test environment as respondents can still switch to other
      programs. Only applies to interfaces started by `mirtCAT()`, and
      is ignored when using
      [`createShinyGUI`](https://philchalmers.github.io/mirtCAT/reference/createShinyGUI.md).

      For high-stakes tests consider hosting the interface and having
      respondents open it in a dedicated lockdown browser, such as Safe
      Exam Browser (<https://safeexambrowser.org>). See the GUI
      customization vignette for details

  `close_button`

  :   label of the button on the last page when `fullscreen` is used.
      Default is `"Close"`

  `window_switch`

  :   what to do when the respondent leaves the test window while items
      are being administered (e.g., by switching to another program or
      browser tab, or minimizing the window). Can be `'ignore'`
      (default); `'record'` to only record each instance; `'warn'` to
      also show a warning; or `'end'` to end the test, which keeps the
      responses submitted so far. Instances are returned in the
      `window_switches` element. Works with and without `fullscreen`.

      This detects switching but does not prevent it, and cannot detect
      looking at a phone or at another program that is visible beside
      the test. Pop-ups from other programs that take the focus are also
      counted, so consider allowing some instances via
      `window_switch_max`

  `window_switch_max`

  :   number of times the window may be left before
      `window_switch = 'end'` ends the test, where a warning is shown
      each time. Default is 0, which ends the test the first time

  `window_switch_msg`

  :   a two part character vector with the warning, and the message that
      replaces the last page when the test was ended for this reason

  `clipboard`

  :   how to treat copied and pasted text while items are being
      administered. Can be `'allow'` (default); `'record'` to record
      when text is copied, cut, or pasted; or `'block'` to also prevent
      text from being pasted. Text that is dragged into a response is
      treated the same as pasted text. Instances, including the blocked
      attempts, are returned in the `clipboard` element. This includes
      the text itself, and may therefore contain something that the
      respondent pasted by accident.

      Text that was retyped, dictated, or inserted by software that
      imitates typing is not detected or blocked, nor are screenshots.
      Note that `'block'` also prevents respondents from moving text
      within their own response in this way

  `clipboard_msg`

  :   message shown when `clipboard = 'block'` has prevented text from
      being pasted. Default is
      `"Pasting text is not allowed during this test."`

  `feedback_msg`

  :   a two part character vector shown after correct and incorrect
      responses to the `preCAT$tutorial` items. Default is
      `c('Correct.', 'Incorrect.')`. Use empty strings to omit

- preCAT:

  a list object which can be used to specify a pre-CAT block in which
  different test properties may be applied prior to beginning the CAT
  session, and to present practice items before the test begins (see
  `tutorial`). If the list is empty, neither is used. The `max_items`
  element is required to use a pre-CAT block:

  `min_items`

  :   minimum number of items to administer before the CAT session
      begins. Default is 0

  `max_items`

  :   max number of items to administer before the CAT session begins.
      An input greater than 0 is required to run the preCAT stage. Note
      that the `min_items` and `max_items` elements in `design` refer to
      the CAT stage only, and are therefore counted in addition to the
      items administered in the preCAT stage

  `criteria`

  :   selection criteria (see above). Default is 'random'

  `method`

  :   estimation criteria (see above). It is generally recommended to
      select a method which can deal with all-or-none response patterns,
      such as 'EAP', 'MAP', or 'WLE'. Default is 'MAP'

  `response_variance`

  :   logical; terminate the preCAT stage when there is variability in
      the response pattern (i.e., when maximum-likelihood estimation
      contains a potential optimum)? Default is FALSE

  `tutorial`

  :   a `data.frame` of practice items that show respondents how the
      items work, with the same columns as `df` (use `Type = 'none'` for
      a page with only instructions). Can be used with or without a
      pre-CAT block, which would follow it. These items are separate
      from the item bank: they are not included in `df` or `mo`, do not
      require item parameters, and have no effect on the item selection,
      scoring, number of items, or time limit of the test.

      All items are presented in order after the `demographics` page,
      and are followed by `shinyGUI$begin_message` to indicate that the
      test is about to begin. If an answer is provided then respondents
      are told whether they were correct (see `shinyGUI$feedback_msg`),
      where all of the answers must be selected for `'checkbox'` items,
      and `'rankselect'` items require the rank of each option
      (`Answer.1` for `Option.1`, and so on). Set `Mastery = TRUE` to
      repeat an item until it is correct. An additional character column
      called `Feedback` can be included with text (or HTML) to show
      after the response, regardless of what it was; use `NA` for items
      without feedback.

      Window switches and pasted text are not monitored during the
      practice items. Ignored in off-line runs (i.e., when using
      `local_pattern`)

  `tutorial_AnswerFuns`

  :   (optional) a list of functions to determine whether the responses
      to the `tutorial` items are correct, with one element per item
      (see `AnswerFuns`)

- ...:

  additional arguments to be passed to
  [`mirt`](https://philchalmers.github.io/mirt/reference/mirt.html),
  [`fscores`](https://philchalmers.github.io/mirt/reference/fscores.html),
  [`runApp`](https://rdrr.io/pkg/shiny/man/runApp.html), or
  [`lattice`](https://rdrr.io/pkg/lattice/man/Lattice.html)

- x:

  object of class `'mirtCAT'`

- object:

  object of class `'mirtCAT'`

- sort:

  logical; sort the response patterns based on the order they were
  administered? If FALSE, the raw response patterns containing NAs will
  be returned for items that were not administered

- pick_theta:

  a number indicating which theta to plot (only applicable for
  multidimensional tests). The default is to facet each theta on one
  plot, but to plot only the first factor pass `pick_theta = 1`

- true_thetas:

  logical; include a horizontal line indicating where the
  population-level theta values are? Only applicable to Monte Carlo
  simulations because this value would not be known otherwise

- SE:

  size of the standard errors to plot. The default is 1, and therefore
  plots the standard error. To obtain the 95% interval use `SE = 1.96`
  (from the z-distribution)

- main:

  title of the plot. Will default to `'CAT Standard Errors'` or
  `'CAT ##% Confidence Intervals'` depending on the SE input

- par.strip.text:

  plotting argument passed to
  [`lattice`](https://rdrr.io/pkg/lattice/man/Lattice.html)

- par.settings:

  plotting argument passed to
  [`lattice`](https://rdrr.io/pkg/lattice/man/Lattice.html)

- scales:

  plotting argument passed to
  [`lattice`](https://rdrr.io/pkg/lattice/man/Lattice.html)

## Value

Returns a list object of class `'mirtCAT'` containing the following
elements. When `local_pattern` contains more than one row a `list` of
such objects is returned instead (one per row); a single response
pattern (or a GUI session) returns the object itself. Hence, when
looping over individual simulees use, for example,
`if(inherits(res, 'mirtCAT')) res <- list(res)` to obtain a consistent
structure:

- `raw_responses`:

  A character vector indicating the raws responses to the respective
  items, where NA indicates the item was not answered

- `scored_responses`:

  An integer vector of scored responses if the `item_answers` input was
  used for each respective item

- `items_answered`:

  An integer vector indicating the order in which the items were
  answered

- `thetas`:

  A numeric vector indicating the final theta estimates

- `SE_thetas`:

  A numeric vector indicating the standard errors of the final theta
  estimates

- `thetas_history`:

  A matrix indicating the progression of updating the theta values
  during the test

- `thetas_SE_history`:

  A matrix indicating the standard errors for theta after each
  successive item was answered

- `item_time`:

  A numeric vector indicating how long the respondent took to answer
  each question (in seconds)

- `demographics`:

  A data.frame object containing the information collected on the first
  page of the shiny GUI. This is used to store the demographic
  information for each participant

- `classification`:

  A character vector indicating whether the traits could be classified
  as 'above' or 'below' the desired cutoffs

- `state`:

  (only included when non-empty) a named list of user-defined elements,
  such as those returned by a `customUpdateThetas` function

- `window_switches`:

  (only included when `shinyGUI$window_switch` is used) a data.frame
  with one row for each time the respondent left the test window,
  containing the `item` shown at the time, the `time` this occurred, the
  number of `seconds` until the respondent returned (`NA` if they did
  not return), and whether this `ended_test`

- `clipboard`:

  (only included when `shinyGUI$clipboard` is `'record'` or `'block'`) a
  data.frame with one row for each time text was copied, cut, pasted, or
  dropped into a response. Contains the `item` shown at the time, the
  `time` this occurred, the `action` (`'copy'`, `'cut'`, `'paste'`, or
  `'drop'`), whether it was `blocked`, the number of `characters`, and
  the `text` (up to the first 10,000 characters)

- `tutorial`:

  (only included when `preCAT$tutorial` is used) a data.frame with one
  row for each completed practice item, containing the `item` (row in
  `tutorial`), the last `response`, whether this was `correct` (`NA` if
  there is no answer), the number of `attempts`, and the `seconds` taken

## Details

All tests will stop once the `'min_SEM'` criteria has been reached or
classification above or below the specified cutoffs can be made. If all
questions should be answered, users should specify an extremely small
`'min_SEM'` or, equivalently, a large `'min_items'` criteria to the
`design` list input.

## HTML help files, exercises, and examples

To access examples, vignettes, and exercise files that have been
generated with `knitr` please visit
<https://github.com/philchalmers/mirtCAT/wiki>.

## Modifying the `design` object directly through `customNextItem()` (advanced)

In addition to providing a completely defined item-selection map via the
`customNextItem()` function, users may also wish to control some of the
more fine-grained elements of the `design` object to adjust the general
control parameters of the CAT (e.g., modifying the maximum number of
items to administer, stopping the CAT if something peculiar has been
detected in the response patterns, etc). Note that this feature is
rarely required for most applications, though more advanced users may
wish to modify these various low-level elements of the `design` object
directly to change the flow of the CAT to suit their specific needs.

While the `person` object is defined as a `Reference Class` (see
`setRefClass`) the design object is generally considered a fixed S4
class, meaning that, unlike the `person` object, it's elements are not
mutable. Therefore, in order to make changes directly to the `design`
object the users should follow these steps:

1.  Within the defined `customNextItem` function, the `design` object
    slots are first modified (e.g., `design@max_items <- 20L`).

2.  Along with the desired next item scalar value from
    `customNextItem()`, the scalar object should also contain an
    attribute with the name `'design'` which holds the newly defined
    `design` object (e.g.,
    `attr(ret, 'design') <- design; return(ret)`).

Following the above process the work-flow in `mirtCAT` will use the new
`design` object in place of the old one, even in Monte Carlo
simulations.

## References

Chalmers, R., P. (2012). mirt: A Multidimensional Item Response Theory
Package for the R Environment. *Journal of Statistical Software, 48*(6),
1-29. [doi:10.18637/jss.v048.i06](https://doi.org/10.18637/jss.v048.i06)

Chalmers, R. P. (2016). Generating Adaptive and Non-Adaptive Test
Interfaces for Multidimensional Item Response Theory Applications.
*Journal of Statistical Software, 71*(5), 1-39.
[doi:10.18637/jss.v071.i05](https://doi.org/10.18637/jss.v071.i05)

van der Linden, W. J. (2005). *Linear models for optimal test design*.
Springer.

van der Linden, W. J., & Veldkamp, B. P. (2004). Constraining item
exposure in computerized adaptive testing with shadow tests. *Journal of
Educational and Behavioral Statistics, 29*(3), 273-291.

Chalmers, R., P. (2012). mirt: A Multidimensional Item Response Theory
Package for the R Environment. *Journal of Statistical Software, 48*(6),
1-29. [doi:10.18637/jss.v048.i06](https://doi.org/10.18637/jss.v048.i06)

Chalmers, R. P. (2016). Generating Adaptive and Non-Adaptive Test
Interfaces for Multidimensional Item Response Theory Applications.
*Journal of Statistical Software, 71*(5), 1-39.
[doi:10.18637/jss.v071.i05](https://doi.org/10.18637/jss.v071.i05)

Chalmers, R., P. (2012). mirt: A Multidimensional Item Response Theory
Package for the R Environment. *Journal of Statistical Software, 48*(6),
1-29. [doi:10.18637/jss.v048.i06](https://doi.org/10.18637/jss.v048.i06)

Chalmers, R. P. (2016). Generating Adaptive and Non-Adaptive Test
Interfaces for Multidimensional Item Response Theory Applications.
*Journal of Statistical Software, 71*(5), 1-39.
[doi:10.18637/jss.v071.i05](https://doi.org/10.18637/jss.v071.i05)

Chalmers, R., P. (2012). mirt: A Multidimensional Item Response Theory
Package for the R Environment. *Journal of Statistical Software, 48*(6),
1-29. [doi:10.18637/jss.v048.i06](https://doi.org/10.18637/jss.v048.i06)

Chalmers, R. P. (2016). Generating Adaptive and Non-Adaptive Test
Interfaces for Multidimensional Item Response Theory Applications.
*Journal of Statistical Software, 71*(5), 1-39.
[doi:10.18637/jss.v071.i05](https://doi.org/10.18637/jss.v071.i05)

## See also

[`generate_pattern`](https://philchalmers.github.io/mirtCAT/reference/generate_pattern.md),
[`generate.mirt_object`](https://philchalmers.github.io/mirtCAT/reference/generate.mirt_object.md),
[`extract.mirtCAT`](https://philchalmers.github.io/mirtCAT/reference/extract.mirtCAT.md),
[`findNextItem`](https://philchalmers.github.io/mirtCAT/reference/findNextItem.md),
[`computeCriteria`](https://philchalmers.github.io/mirtCAT/reference/computeCriteria.md)

## Author

Phil Chalmers <rphilip.chalmers@gmail.com>

## Examples

``` r
if (FALSE) { # \dontrun{

### unidimensional scored example with generated items

# create mo from estimated parameters
set.seed(1234)
nitems <- 50
itemnames <- paste0('Item.', 1:nitems)
a <- matrix(rlnorm(nitems, .2, .3))
d <- matrix(rnorm(nitems))
dat <- simdata(a, d, 1000, itemtype = 'dich')
mod <- mirt(dat, 1)
coef(mod, simplify=TRUE)

# alternatively, define mo from population values (not run)
pars <- data.frame(a1=a, d=d)
mod2 <- generate.mirt_object(pars, itemtype='2PL')
coef(mod2, simplify=TRUE)

# simple math items
questions <- answers <- character(nitems)
choices <- matrix(NA, nitems, 5)
spacing <- floor(d - min(d)) + 1 #easier items have more variation in the options

for(i in 1:nitems){
    n1 <- sample(1:50, 1)
    n2 <- sample(51:100, 1)
    ans <- n1 + n2
    questions[i] <- paste0(n1, ' + ', n2, ' = ?')
    answers[i] <- as.character(ans)
    ch <- ans + sample(c(-5:-1, 1:5) * spacing[i,], 5)
    ch[sample(1:5, 1)] <- ans
    choices[i, ] <- as.character(ch)
}

df <- data.frame(Question=questions, Option=choices, 
                              Type = 'radio', stringsAsFactors = FALSE)
head(df)

(res <- mirtCAT(df)) #collect response only (no scoring or estimating thetas)
summary(res)

# include scoring by providing Answer key
df$Answer <- answers
(res_seq <- mirtCAT(df, mod)) #sequential scoring 
(res_random <- mirtCAT(df, mod, criteria = 'random')) #random
(res_MI <- mirtCAT(df, mod, criteria = 'MI', start_item = 'MI')) #adaptive, MI starting item

summary(res_seq)
summary(res_random)
summary(res_MI)

#-----------------------------------------
# HTML tags for better customization, coerced to characters for compatibility

# help(tags, package='shiny')
options <- matrix(c("Strongly Disagree", "Disagree", "Neutral", "Agree", "Strongly Agree"),
                  nrow = 3, ncol = 5, byrow = TRUE)
shinyStems <- list(HTML('Building CATs with mirtCAT is difficult.'),
               div(HTML('mirtCAT requires a'), br(), HTML('substantial amount of coding.')),
               div(strong('I would use'), HTML('mirtCAT in my research.')))
questions <- sapply(shinyStems, as.character)
df <- data.frame(Question=questions,
                 Option = options, 
                 Type = "radio",
                 stringsAsFactors=FALSE)

res <- mirtCAT(df)
res

#-----------------------------------------

# run locally, random response pattern given Theta
set.seed(1)
pat <- generate_pattern(mod, Theta = 0, df=df)
head(pat)

# seq scoring with character pattern for the entire test (adjust min_items)
res <- mirtCAT(df, mod, local_pattern=pat, design = list(min_items = 50)) 
summary(res)

# same as above, but using special input vector that doesn't require df input
set.seed(1)
pat2 <- generate_pattern(mod, Theta = 0)
head(pat2)
print(mirtCAT(mo=mod, local_pattern=pat2))

# run CAT, and save results to object called person (start at 10th item)
person <- mirtCAT(df, mod, item_answers = answers, criteria = 'MI', 
                  start_item = 10, local_pattern = pat)
print(person)
summary(person)

# plot the session
plot(person) #standard errors
plot(person, SE=1.96) #95 percent confidence intervals

#-----------------------------------------

### save response object to temp directory in case session ends early
wdf <- paste0(getwd(), '/temp_file.rds')
res <- mirtCAT(df, mod, shinyGUI = list(temp_file = wdf))

# resume test this way if test was stopped early (and temp files were saved)
res <- mirtCAT(df, mod, shinyGUI = list(temp_file = wdf))
print(res)

#-----------------------------------------

### practice items before the test, which do not require parameters in mod
tutorial <- data.frame(
    Question = c('<h3>Practice</h3> These questions do not count towards your score.',
                 '2 + 2 = ?', 'Select all of the even numbers.'),
    Type = c('none', 'radio', 'checkbox'),
    Option.1 = c(NA, '3', '1'), Option.2 = c(NA, '4', '2'), Option.3 = c(NA, '5', '4'),
    Answer.1 = c(NA, '4', '2'), Answer.2 = c(NA, NA, '4'),
    Mastery = c(FALSE, TRUE, FALSE),
    Feedback = c(NA, 'Only one option can be selected.', 'More than one option can be selected.'))
res <- mirtCAT(df, mod, criteria = 'MI', preCAT = list(tutorial = tutorial))
summary(res)$tutorial

} # }
```
