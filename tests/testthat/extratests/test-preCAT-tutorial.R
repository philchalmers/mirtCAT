context('preCAT-tutorial')

MCE <- mirtCAT:::.MCE
cleanup <- function(){
    MCE[['MASTER']] <- MCE[['COMPLETED']] <- NULL
    MCE$currentSessionName <- NULL
}
start <- function(tutorial, ..., preCAT=list(), shinyGUI=list(), df=bank){
    MCE[['MASTER']] <- NULL
    MCE$MASTER$complete <- TRUE
    MCE$MASTER$prevClick <- NA_integer_
    if(is.null(shinyGUI$time_before_answer)) shinyGUI$time_before_answer <- 0
    mirtCAT_preamble(df=df, ..., shinyGUI=shinyGUI, preCAT=c(list(tutorial=tutorial), preCAT))
    MCE$MASTER$host_server <- TRUE
}
# run code within a session, where click() supplies the responses and then presses the button, and
# shows() also checks the page that follows
run <- function(code){
    ret <- NULL
    suppressMessages(shiny::testServer(mirtCAT:::server, {
        n <- 0
        click <- function(...){
            if(...length()) session$setInputs(...)
            n <<- n + 1
            session$setInputs(Next=n)
            page()
        }
        shows <- function(pattern, ...){
            html <- click(...)
            expect_match(html, pattern)
        }
        page <- function() as.character(output$Main$html)
        session$setInputs(Next=0)
        eval(code)
        ret <<- getPerson()
    }))
    ret
}

set.seed(1)
nitems <- 12
mod <- generate.mirt_object(data.frame(a1=rlnorm(nitems, .2, .3), d=rnorm(nitems)), '2PL')
bank <- data.frame(Question=paste0('Real', 1:nitems, '.'), Option.1='a', Option.2='b', Answer='a',
                   Type='radio', stringsAsFactors=FALSE)
practice <- data.frame(Question=c('Read this.', 'Pick b.', 'Pick x and z.', 'Slide it.'),
                       Type=c('none', 'radio', 'checkbox', 'slider'),
                       Option.1=c(NA, 'a', 'x', NA), Option.2=c(NA, 'b', 'y', NA),
                       Option.3=c(NA, NA, 'z', NA),
                       Answer.1=c(NA, 'b', 'x', NA), Answer.2=c(NA, NA, 'z', NA),
                       Mastery=c(NA, TRUE, FALSE, FALSE), min=0, max=10, step=1,
                       Feedback=c(NA, 'Only one can be picked.', NA, 'Any value is fine.'),
                       stringsAsFactors=FALSE)
# answer the first k items of the test
answer <- function(k) bquote(for(i in 1:.(k)){
    item <- max(which(!is.na(MCE[[sessionName]]$person$items_answered)))
    item <- MCE[[sessionName]]$person$items_answered[item]
    do.call(click, setNames(list(c('a', 'b')[i %% 2 + 1]), paste0('Item.', item)))
})

test_that('inputs are validated', {
    on.exit(cleanup())
    expect_error(start('a'), 'must be a data.frame')
    expect_error(start(practice[0, ]), 'at least one row')
    expect_error(start(practice['Type']), 'Question and Type')
    expect_error(start(transform(practice, Mastery=TRUE)), 'require an answer. See row: 1, 4')
    expect_error(start(practice, preCAT=list(tutorial_AnswerFuns=list(1))), 'one element for each row')
    expect_error(start(NULL, preCAT=list(tutorial_AnswerFuns=list(1))), 'requires a tutorial')
    expect_error(start(practice, preCAT=list(criteria='seq')), 'max_items must be specified')
    expect_error(start(practice, shinyGUI=list(feedback_msg='yes')), 'length 2')
})

test_that('practice items are presented before the test with feedback', {
    on.exit(cleanup())
    start(practice, mo=mod, criteria='MI')
    res <- run(quote({
        expect_match(page(), 'Welcome')
        shows('Read this')
        shows('Pick b')
        shows('suitable response')
        html <- click(Practice.2='a')
        expect_match(html, 'Please select an alternative')
        expect_match(html, 'value="a" checked')
        html <- click(Practice.2='b')
        expect_match(html, 'Correct.')
        expect_match(html, 'Only one can be picked.')
        expect_match(html, '<fieldset disabled')
        shows('Pick x and z')
        html <- click(Practice.3=c('x', 'y'))
        expect_match(html, 'Incorrect.')
        expect_equal(lengths(regmatches(html, gregexpr('checked="checked"', html))), 2L)
        shows('Slide it')
        html <- click(Practice.4=7)
        expect_match(html, 'Any value is fine.')
        expect_false(grepl('orrect', html))
        shows('practice questions are complete')
        expect_true(all(is.na(MCE[[sessionName]]$person$items_answered)))
        shows('Real')
    }))
    expect_equal(res$tutorial$item, 1:4)
    expect_equal(res$tutorial$response, c(NA, 'b', 'x; y', '7'))
    expect_equal(res$tutorial$correct, c(NA, TRUE, FALSE, NA))
    expect_equal(res$tutorial$attempts, c(1, 2, 1, 1))
    expect_equal(summary(res)$tutorial, res$tutorial)
    expect_equal(length(res$raw_responses), nitems)
})

test_that('the test is not affected by the practice items', {
    on.exit(cleanup())
    fit <- function(tutorial, code){
        start(tutorial, mo=mod, criteria='MEPV', design=list(min_items=6, max_items=6))
        run(code)
    }
    keep <- c('raw_responses', 'scored_responses', 'items_answered', 'thetas', 'SE_thetas',
              'thetas_history', 'thetas_SE_history')
    base <- fit(NULL, bquote({click(); click(); .(answer(6))}))
    expect_null(base$tutorial)
    # up to the first item of the test
    pre <- quote({click(); click(); click(Practice.2='b'); click(); click(Practice.3='x'); 
        click(); click(Practice.4=1); click(); click()})
    res <- fit(practice, bquote({.(pre); .(answer(6))}))
    expect_equal(sum(!is.na(res$raw_responses)), 6L)
    expect_equal(res[keep], base[keep])

    # also with a regular preCAT block, a survey, and a customNextItem function
    block <- list(max_items=3, criteria='seq')
    start(practice, mo=mod, criteria='MI', preCAT=block)
    expect_equal(run(bquote({.(pre); .(answer(2))}))$items_answered, 1:3)
    start(practice)
    expect_equal(run(bquote({.(pre); .(answer(2))}))$items_answered, 1:3)
    start(practice, mo=mod, design=list(customNextItem=function(design, person, test) 9L))
    expect_equal(run(bquote({.(pre); click(Item.1='a')}))$items_answered, c(1L, 9L))
})

test_that('off-line runs ignore the tutorial', {
    pat <- matrix(rep(0:1, 6), 1L)
    run_local <- function(preCAT) mirtCAT(mo=mod, local_pattern=pat, criteria='MI', preCAT=preCAT)
    expect_equal(run_local(list(tutorial=practice)), run_local(list()))
})

test_that('scoring of the remaining types', {
    on.exit(cleanup())
    df <- data.frame(Question=c('Rank', 'Type', 'Fun', 'Skip', 'Select'), 
                     Type=c('rankselect', 'text', 'text', 'text', 'select'),
                     Option.1='A', Option.2='B', Answer.1=c('2', 'yes', NA, NA, 'B'),
                     Answer.2=c('1', 'Yes', NA, NA, NA), Forced=c(TRUE, TRUE, TRUE, FALSE, TRUE),
                     stringsAsFactors=FALSE)
    funs <- list(NA, NA, function(input) grepl('cat', input), NA, NA)
    start(df, preCAT=list(tutorial_AnswerFuns=funs), 
          shinyGUI=list(feedback_msg=c('', ''), begin_message=''))
    res <- run(quote({
        click()
        shows('suitable response', Practice.1='1')
        shows('unique rankings', Practice.1='1', Practice.1_2='1')
        shows('Type', Practice.1='2', Practice.1_2='1')
        shows('suitable response', Practice.2='')
        shows('Fun', Practice.2='Yes')
        shows('Skip', Practice.3='dog')
        shows('Select', Practice.4='')
        shows('Real1', Practice.5='B')      # no page in between
    }))
    expect_equal(res$tutorial$response, c('2; 1', 'Yes', 'dog', NA, 'B'))
    expect_equal(res$tutorial$correct, c(TRUE, TRUE, FALSE, NA, TRUE))
})

test_that('accidental clicks do not skip pages', {
    on.exit(cleanup())
    start(practice, shinyGUI=list(time_before_answer=.5))
    run(quote({
        click()
        shows('Read this')
        Sys.sleep(.6)
        shows('Pick b')
        shows('value="b" checked', Practice.2='b')
        expect_equal(nrow(MCE[[sessionName]]$person$tutorial), 1L)
    }))
})

test_that('practice items with a Timer advance on their own', {
    on.exit(cleanup())
    df <- data.frame(Question=c('Quick', 'Next one'), Type='radio', Option.1='a', Option.2='b',
                     Answer=c('a', NA), Timer=c(1, NA), stringsAsFactors=FALSE)
    start(df, design=list(max_time=100))
    res <- run(quote({
        shows('Quick')
        session$elapse(250)
        expect_match(output$itemTime, 'Item timer')
        expect_false(grepl('remaining', output$currentTime))   # begins with the test
        Sys.sleep(1)
        session$elapse(800)
        expect_match(page(), 'Incorrect.')
        shows('Next one')
        click(Practice.2='a')
        begun <- MCE[[sessionName]]$initial_start_time
        shows('Real1')
        expect_gt(as.numeric(MCE[[sessionName]]$initial_start_time - begun, units='secs'), 1)
        session$elapse(1100)
        expect_match(output$currentTime, 'Time remaining')
    }))
    expect_equal(res$tutorial$response, c(NA, 'a'))
    expect_equal(res$tutorial$correct, c(FALSE, NA))
})

test_that('interrupted sessions continue where they stopped', {
    tf <- tempfile(fileext='.rds')
    on.exit({cleanup(); unlink(tf)})
    gui <- list(temp_file=tf)
    start(practice, shinyGUI=gui)
    run(quote({click(); click(); click(Practice.2='b')}))
    start(practice, shinyGUI=gui)
    run(quote({
        shows('Pick x and z')
        click(Practice.3=c('x', 'z')); click(); click(Practice.4=2); click()
        shows('Real1')
        click(Item.1='a')
    }))
    start(practice, shinyGUI=gui)
    res <- run(quote(shows('Real2')))
    expect_equal(res$tutorial$correct, c(NA, TRUE, TRUE, NA))
    expect_equal(res$items_answered, 1:2)
})

test_that('custom response types and stems can be practised', {
    tf <- tempfile(fileext='.md')
    on.exit({cleanup(); unlink(tf)})
    writeLines('Some *stem* text', tf)
    df <- data.frame(Question=c('', 'With a stem'), Type=c('mine', 'none'), Stem=c(NA, tf),
                     Feedback=c('Well done.', NA), stringsAsFactors=FALSE)
    types <- list(mine=function(inputId, df_row) 
        shiny::textInput(inputId, 'My own type', placeholder=df_row$Feedback))
    start(df, customTypes=types)
    res <- run(quote({
        shows('My own type')
        shows('mirtcat-feedback', Practice.1='abc')
        shows('<em>stem</em>')
        click()
    }))
    expect_equal(res$tutorial$response, c('abc', NA))
})
