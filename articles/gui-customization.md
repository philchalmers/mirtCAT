# 8. Customizing the graphical user interface

[`mirtCAT()`](https://philchalmers.github.io/mirtCAT/reference/mirtCAT.md)
builds its interface with `shiny`, and almost every part of it can be
changed: the item formats (through the `df` input), the surrounding
pages, text, and styling (through the `shinyGUI` list), and, for full
control, the input widgets and page layout themselves. This tutorial is
a tour of these options, from the simplest to the most flexible.

Because the interface requires an interactive browser session, the calls
that launch the GUI are not evaluated in this document; copy them into
an R session to try them out. Code that only builds the inputs is
evaluated so that the structure of the objects can be seen.

``` r

library(mirtCAT)
```

## Item formats through `df`

### Response types

The `Type` column selects the `shiny` input used for each item, and
different items may use different types. Columns that are irrelevant for
an item are set to `NA`; for example, the `min`, `max`, and `step`
columns are only used by slider items, and are passed on to
[`shiny::sliderInput()`](https://rdrr.io/pkg/shiny/man/sliderInput.html).

``` r

df <- data.frame(
    Question = c('How would you rate your overall health?',
                 'Which of the following do you do at least weekly?',
                 'How many hours do you sleep on a typical night?',
                 'In what year were you born?',
                 'Select your highest completed level of education.'),
    Option.1 = c('Poor', 'Walk', NA, NA, 'Primary'),
    Option.2 = c('Fair', 'Run', NA, NA, 'Secondary'),
    Option.3 = c('Good', 'Cycle', NA, NA, 'Post-secondary'),
    Option.4 = c('Excellent', 'Swim', NA, NA, 'Graduate'),
    Type = c('radio', 'checkbox', 'slider', 'text', 'select'),
    min = c(NA, NA, 0, NA, NA),
    max = c(NA, NA, 14, NA, NA),
    step = c(NA, NA, 0.5, NA, NA),
    value = c(NA, NA, 7, NA, NA),
    Forced = c(TRUE, FALSE, TRUE, FALSE, TRUE)
)
df[, c('Type', 'min', 'max', 'Forced')]
#>       Type min max Forced
#> 1    radio  NA  NA   TRUE
#> 2 checkbox  NA  NA  FALSE
#> 3   slider   0  14   TRUE
#> 4     text  NA  NA  FALSE
#> 5   select  NA  NA   TRUE
```

``` r

res <- mirtCAT(df)
summary(res)
```

The `Forced` column controls whether a response is required before
continuing. For non-forced items `shinyGUI$time_before_answer` (default
1 second) prevents respondents from accidentally skipping an item by
double-clicking.

### Rich item stems

Stems are passed to
[`shiny::HTML()`](https://rstudio.github.io/htmltools/reference/HTML.html),
so HTML tags can be used directly in `Question`, or `shiny` tag
functions can be used and converted with
[`as.character()`](https://rdrr.io/r/base/character.html). Mathematics
can be written with MathJax delimiters.

``` r

stems <- sapply(list(
    'Solve for \\(x\\): \\(2x + 3 = 11\\)',
    div('Which word is', strong('closest'), 'in meaning to', em('ephemeral'), '?'),
    div(p('Consider the table below.'),
        tags$table(tags$tr(tags$th('Year'), tags$th('Sales')),
                   tags$tr(tags$td('2023'), tags$td('120')),
                   tags$tr(tags$td('2024'), tags$td('150'))),
        p('By what percentage did sales increase?'))
), as.character)
substr(stems[3], 1, 80)
#> [1] "<div>\n  <p>Consider the table below.</p>\n  <table>\n    <tr>\n      <th>Year</th>\n"
```

Longer stems, possibly including images, are often easier to maintain in
external markdown or HTML files, whose paths are given in a `Stem`
column (with `NA` for items without a file). Option labels can also
contain HTML when the `HTMLOptions` column is `TRUE`, and the
`shinyGUI$choiceNames` and `shinyGUI$choiceValues` lists allow arbitrary
`shiny` content (e.g., images) as response options for radio and
checkbox items.

``` r

df$Stem <- c(NA, 'stems/item2.md', 'stems/item3.html', NA, NA)
```

### Scoring, mastery, and timing

For scored items an `Answer` column gives the key (or `Answer.1`,
`Answer.2`, … for several correct answers). When the scoring rule is
more complex than an exact match, a list of functions can be supplied
through `AnswerFuns`, with `NA` for items using the `df` key. Each
function receives the raw input and returns `TRUE` (correct) or `FALSE`.

``` r

AnswerFuns <- as.list(rep(NA, 3))
AnswerFuns[[1]] <- function(input) input == '4'
AnswerFuns[[2]] <- function(input) tolower(trimws(input)) %in% c('paris', 'paris, france')
AnswerFuns[[3]] <- function(input) setequal(input, c('2', '3', '5'))
```

The optional `Mastery` column requires the correct answer before the
respondent may continue (useful in practice blocks), and `Timer` gives a
per-item time limit in seconds after which the session moves on
automatically.

``` r

df_scored <- data.frame(
    Question = c('Solve for \\(x\\): \\(2x + 3 = 11\\)', 'What is the capital of France?',
                 'Select all prime numbers.'),
    Option.1 = c('3', NA, '1'), Option.2 = c('4', NA, '2'),
    Option.3 = c('5', NA, '3'), Option.4 = c('7', NA, '4'), Option.5 = c(NA, NA, '5'),
    Type = c('radio', 'text', 'checkbox'),
    Mastery = c(TRUE, FALSE, FALSE),
    Timer = c(NA, 30, 60))
res <- mirtCAT(df_scored, AnswerFuns = AnswerFuns)
```

## The surrounding pages and text: `shinyGUI`

The `shinyGUI` list controls everything around the items. The most
common elements are shown below; see
[`?mirtCAT`](https://philchalmers.github.io/mirtCAT/reference/mirtCAT.md)
for the complete list. The examples that run an adaptive test use the
scored items above with a small stand-in IRT model; in practice `mo`
would be a model calibrated with
[`mirt()`](https://philchalmers.github.io/mirt/reference/mirt.html) (or
built from known parameters with
[`generate.mirt_object()`](https://philchalmers.github.io/mirtCAT/reference/generate.mirt_object.md)).

``` r

mo <- generate.mirt_object(data.frame(a1 = c(1, 1.5, 0.8), d = c(0, -0.5, 0.5)), '2PL')
```

``` r

shinyGUI <- list(
    title = 'Numeracy Assessment',
    authors = '',                             # '' hides the author box
    instructions = c('Select an answer and click the button to continue.', 'Continue'),
    firstpage = list(h2('Welcome'),
                     p('This assessment takes about 15 minutes.'),
                     p('Your responses are confidential.')),
    begin_message = 'Click Continue to begin the assessment.',
    lastpage = function(person){
        list(h3('Thank you!'),
             p(sprintf('You answered %i questions.',
                       sum(!is.na(person$items_answered)))))
    },
    response_msg = 'Please answer this question before continuing.'
)
res <- mirtCAT(df_scored, mo, criteria = 'MI', AnswerFuns = AnswerFuns, shinyGUI = shinyGUI)
```

`lastpage` is a function of the final `person` object, so the closing
page can report results (for example, a score or a classification) to
the respondent. Setting `firstpage` to an empty list removes the welcome
page.

### Practice questions before the test

Respondents who have not seen an item type before can practise with it
first. Practice items are supplied to `preCAT` in a separate `tutorial`
`data.frame`, which has the same columns as `df`. They are not part of
the item bank, so they need no parameters in `mo` and have no effect on
item selection, scoring, or the time limit of the test.

``` r

tutorial <- data.frame(
    Question = c('<h3>How this test works</h3> The next questions show each type of item.
                  They do not count towards your score.',
                 'What is the capital of France?', 'Select all prime numbers.',
                 'Choose any value.'),
    Type = c('none', 'radio', 'checkbox', 'slider'),
    Option.1 = c(NA, 'Paris', '2', NA), Option.2 = c(NA, 'Rome', '3', NA),
    Option.3 = c(NA, 'Madrid', '4', NA),
    Answer.1 = c(NA, 'Paris', '2', NA), Answer.2 = c(NA, NA, '3', NA),
    Mastery = c(FALSE, TRUE, FALSE, FALSE),
    Feedback = c(NA, 'Only one option can be selected.',
                 'More than one option can be selected.', NA),
    min = 0, max = 10, step = 1)
```

Items with an answer tell the respondent whether they were correct,
`Feedback` adds an explanation, and `Mastery` repeats the item until the
answer is correct. The `shinyGUI$begin_message` page follows the last
practice item, so that it is clear when the test itself begins.

``` r

res <- mirtCAT(df_scored, mo, criteria = 'MI', AnswerFuns = AnswerFuns,
               preCAT = list(tutorial = tutorial),
               shinyGUI = list(begin_message = 'Practice is over. The test starts now.'))
res$tutorial   # responses to the practice items
```

### Demographics

A page of questions can be presented before the test starts. Any `shiny`
inputs may be used; their `inputId`s must be listed in
`demographics_inputIDs`, and the responses are returned in the
`demographics` element of the results (and are available to custom
functions through `extract.mirtCAT(person, 'demographics')`).

``` r

shinyGUI <- list(
    demographics = list(
        textInput('participant', 'Participant ID'),
        numericInput('age', 'Age', value = NA, min = 5, max = 100),
        selectInput('language', 'Preferred language',
                    choices = c('', 'English', 'French', 'Spanish'))),
    demographics_inputIDs = c('participant', 'age', 'language'))
res <- mirtCAT(df_scored, mo, AnswerFuns = AnswerFuns, shinyGUI = shinyGUI)
res$demographics
```

### Passwords and session recovery

A `password` `data.frame` restricts access, either with a single shared
password or with user name and password pairs. `temp_file` saves the
session to disk after every response so that an interrupted session
(e.g., due to a power failure) can be resumed by running the same call
again.

``` r

shinyGUI <- list(
    password = data.frame(user = c('alice', 'bob'), password = c('1234', '5678')),
    temp_file = 'session_backup.rds')
res <- mirtCAT(df_scored, mo, criteria = 'MI', AnswerFuns = AnswerFuns, shinyGUI = shinyGUI)
```

### Translating the interface

All fixed text in the interface can be replaced, which makes it
straightforward to present the test in another language.

``` r

shinyGUI <- list(
    title = 'Évaluation',
    instructions = c('Cliquez sur le bouton pour continuer.', 'Suivant'),
    begin_message = 'Cliquez sur Suivant pour commencer.',
    response_msg = 'Veuillez fournir une réponse.',
    itemtimer = 'Temps restant : ',
    timemsg = c('heure ', 'minutes ', 'secondes ', 'et '),
    incorrect = 'Réponse incorrecte. Veuillez réessayer.',
    lastpage = function(person) list(h4('Merci, vous avez terminé.')))
```

## Look and feel

### Themes

By default `mirtCAT` uses its own styling, with a header bar, card-style
panels, and selectable response rows that also adapt to small screens.
Alternatives are

- `theme = 'classic'`: the plain Bootstrap appearance of earlier
  `mirtCAT` versions, and
- any theme name from the `shinythemes` package (e.g., `'flatly'`,
  `'cerulean'`, `'united'`), which must be installed.

``` r

res <- mirtCAT(df, shinyGUI = list(theme = 'classic'))
res <- mirtCAT(df, shinyGUI = list(theme = 'flatly'))
```

### Custom CSS

The `css` element is a character string of CSS rules applied *after* the
default styling, so it can override any part of it. The default theme is
built on a small set of CSS custom properties, so changing the colour
scheme only requires redefining these variables. The full default
stylesheet can be read with
`readLines(system.file('css', 'mirtCAT.css', package = 'mirtCAT'))`.

``` r

css <- '
.mirtcat-app {
    --mc-accent: #7a1f3d;        /* header, buttons, and selected options */
    --mc-accent-dark: #5c1730;
    --mc-accent-soft: #f6e9ee;
    --mc-bg: #faf7f8;
    font-size: 18px;              /* larger text for accessibility */
}
.mirtcat-app .mirtcat-card { max-width: 800px; }
'
res <- mirtCAT(df, shinyGUI = list(css = css))
```

The `stem_default_format` element changes the `shiny` function used to
render the stems (e.g.,
`shinyGUI = list(stem_default_format = shiny::h4)` for larger stems).

## Designing Original Graphical Stimuli (DOGS)

When none of the built-in response types fit, a custom input can be
written as a function of the form `function(inputId, df_row)` returning
`shiny` content that includes an input with the given `inputId`. The
function is passed in the `customTypes` list, and items select it by
name in the `Type` column. The `df_row` argument gives access to the
item’s row of `df`, so the same function can be reused with
item-specific content. Each item must use a unique type name, even when
the same function is recycled.

``` r

# a horizontal visual analogue scale with labelled end points
VAS <- function(inputId, df_row){
    list(div(style = 'display:flex; justify-content:space-between;',
             span(df_row$Option.1), span(df_row$Option.2)),
         sliderInput(inputId = inputId, label = '', min = 0, max = 100, value = 50,
                     ticks = FALSE, width = '100%'))
}

# a radio-button item with an image placed above the options
imageItem <- function(inputId, df_row){
    list(img(src = df_row$image, width = '60%'),
         radioButtons(inputId = inputId, label = '',
                      choices = c('A', 'B', 'C', 'D'), selected = ''))
}

df_dogs <- data.frame(
    Question = c('How much pain are you feeling right now?',
                 'How anxious do you feel right now?',
                 'Which figure completes the pattern?'),
    Option.1 = c('No pain', 'Not at all', NA),
    Option.2 = c('Worst imaginable', 'Extremely', NA),
    image = c(NA, NA, 'https://example.org/matrix-item-1.png'),
    Type = c('VAS1', 'VAS2', 'Image1'))
customTypes <- list(VAS1 = VAS, VAS2 = VAS, Image1 = imageItem)

# the functions return ordinary shiny content
VAS('test', df_dogs[1, ])[[1]]
```

No pain Worst imaginable

``` r

res <- mirtCAT(df_dogs, customTypes = customTypes)
```

When such items are to be scored, the raw input returned by the custom
widget must be mapped to a response category, which is most easily done
with `AnswerFuns` or by matching the values to the `Option.#` columns.

## A completely custom layout

For complete control over the page layout a replacement `ui` function
may be supplied in `shinyGUI$ui`. The internal default
(`mirtCAT:::default_UI`) is the best starting point, since a custom
layout must keep the same output and input identifiers (e.g., the
`"Next"` action button and the `"Main"` and `"item_stem_html"` outputs)
for the server logic to work.

``` r

print(mirtCAT:::default_UI)

myUI <- function(){
    fluidPage(
        titlePanel('A minimal layout'),
        htmlOutput('item_stem_html'),
        uiOutput('Main'),
        actionButton('Next', 'Next'),
        textOutput('currentTime'), textOutput('itemTime')
    )
}
res <- mirtCAT(df, shinyGUI = list(ui = myUI))
```

## Full-screen sessions

For in-person testing the interface can cover the whole screen until the
respondent is finished. Setting `fullscreen = TRUE` opens the session in
a full-screen Chrome, Edge, or Chromium window, and
[`mirtCAT()`](https://philchalmers.github.io/mirtCAT/reference/mirtCAT.md)
returns the results once the window is closed.

``` r

res <- mirtCAT(df, shinyGUI = list(fullscreen = TRUE))
```

A button to close the window is added to the last page (see
`close_button` to change its label). To leave a session early press
Alt+F4, or Cmd+Q on macOS, which returns the responses collected so far.
If the browser is installed in an unusual location then supply the path
to its executable instead of `TRUE`. Note that this only hides the
desktop. It is not a secure environment, as respondents can still switch
to other programs (see [High-stakes tests](#high-stakes-tests) for an
alternative).

## Detecting when respondents leave the test

`window_switch` notes each time the respondent leaves the test window
while answering items, such as by opening another program or browser
tab. This works in full-screen and ordinary browser windows, and for
hosted tests.

``` r

# record only
res <- mirtCAT(df, shinyGUI = list(window_switch = 'record'))
res$window_switches

# warn the first two times, then end the test
res <- mirtCAT(df, shinyGUI = list(window_switch = 'end', window_switch_max = 2))
```

Use `window_switch = 'warn'` to show a warning without ever ending the
test, and `window_switch_msg` to change the wording. Switching is
detected rather than prevented, and looking at a phone or at another
program visible beside the test cannot be detected. As pop-ups from
other programs can also take the focus, it is safer to allow a few
instances before ending a test.

## Preventing pasted responses

For short and long answer items the response should usually be typed by
the respondent. Setting `clipboard = 'block'` prevents text from being
pasted or dragged into a response, shows a short message (see
`clipboard_msg`), and records the attempt along with the item. Login and
demographic pages are not affected.

``` r

res <- mirtCAT(df, shinyGUI = list(clipboard = 'block', window_switch = 'record'))
res$clipboard
```

Use `clipboard = 'record'` to record the same information without
blocking anything. A paste is not evidence of cheating by itself, as
respondents may move text around within their own answer, which
`'block'` also prevents. Comparing the pasted `text` with earlier
`'copy'` and `'cut'` rows, and with `res$window_switches`, helps to tell
these apart. Since the text is stored, consider informing respondents
that it will be. Text that was retyped from another source cannot be
detected.

## Hosting the interface

[`mirtCAT()`](https://philchalmers.github.io/mirtCAT/reference/mirtCAT.md)
runs the interface locally and returns the results when the session
ends. To serve a test to many respondents over the web (e.g., on
shinyapps.io or a Shiny Server), the setup and the app are separated:
[`mirtCAT_preamble()`](https://philchalmers.github.io/mirtCAT/reference/mirtCAT_preamble.md)
takes the same arguments as
[`mirtCAT()`](https://philchalmers.github.io/mirtCAT/reference/mirtCAT.md)
plus a `final_fun` that is called with the results of each completed
session (typically to save them), and
[`createShinyGUI()`](https://philchalmers.github.io/mirtCAT/reference/createShinyGUI.md)
returns the `shiny` app object.

``` r

# app.R
library(mirtCAT)
mo <- readRDS('mo.rds')
df <- readRDS('df.rds')

final_fun <- function(person){
    file <- sprintf('results/%s.rds', format(Sys.time(), '%Y%m%d-%H%M%OS3'))
    saveRDS(person, file)
}

mirtCAT_preamble(df = df, mo = mo, criteria = 'MI', final_fun = final_fun,
                 shinyGUI = list(title = 'Numeracy Assessment'))
createShinyGUI(host_server = TRUE)
```

For a local test of the same setup, run the app with
`host_server = FALSE` and retrieve the results with
[`getPerson()`](https://philchalmers.github.io/mirtCAT/reference/getPerson.md).

``` r

mirtCAT_preamble(df = df, mo = mo, criteria = 'MI')
runApp(createShinyGUI(host_server = FALSE), port = 8000)
person <- getPerson()
summary(person)
```

Step-by-step instructions for setting up a personal server and for
hosting on shinyapps.io are available on the [mirtCAT
wiki](https://github.com/philchalmers/mirtCAT/wiki).

## High-stakes tests

The `fullscreen`, `window_switch`, and `clipboard` options discourage
cheating, but they do not lock the computer. When the results have
important consequences a dedicated lockdown browser is recommended, such
as [Safe Exam Browser](https://safeexambrowser.org) (SEB), which is
available for Windows, macOS, and iOS/iPadOS. On Windows, for example,
it disables the taskbar, the Start menu, and switching to programs that
have not been permitted.

SEB is separate software that must be installed on each testing
computer, and `mirtCAT` has no built-in support for it. As it opens a
web address, the general setup is as follows.

1.  Host the test as described in [Hosting the
    interface](#hosting-the-interface). This also keeps the item bank
    and answer key off the respondents’ computers.

2.  In SEB’s configuration tool, enter the address of the hosted test as
    the *Start URL*.

3.  Choose a *quit link*, which is an address that closes SEB when it is
    opened, and include it on the last page of the test. The address
    below is only an example, and must be the same as the one entered in
    SEB.

    ``` r

    lastpage <- function(person){
        list(h5('You have completed the test.'),
             tags$a(href = 'https://my-server.org/finished', 'Close the test'))
    }
    mirtCAT_preamble(df = df, mo = mo, criteria = 'MI', final_fun = final_fun,
                     shinyGUI = list(lastpage = lastpage))
    ```

4.  Set a *quit password*, so that SEB cannot be closed early, and an
    *administrator password*, so that respondents cannot edit the
    settings. Neither should be given to respondents. Then save the
    settings as a file for *starting an exam*, and have respondents open
    this file to begin. They will be asked for the separate *settings
    password* if you used one to encrypt it.

The names of these settings may differ between versions, so please refer
to the [SEB
documentation](https://www.safeexambrowser.org/windows/win_usermanual_en.html).
Try the complete setup on a testing computer before using it with
respondents, including that the responses are saved by `final_fun`.

Note that `mirtCAT` does not check which browser is being used. Anyone
with the address of the test could therefore open it in an ordinary
browser, so avoid sharing the address itself and supervise the session
where possible. SEB can [identify itself to the
server](https://www.safeexambrowser.org/developer/seb-config-key.html),
though this must be verified by the server that hosts the test.
