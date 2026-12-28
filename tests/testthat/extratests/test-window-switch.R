context('window_switch')

df <- data.frame(Question=c('Q1', 'Q2', 'Q3'), Option.1='yes', Option.2='no', Type='radio',
                 stringsAsFactors=FALSE)
MCE <- mirtCAT:::.MCE
cleanup <- function(){
    MCE[['MASTER']] <- MCE[['COMPLETED']] <- NULL
    MCE$currentSessionName <- NULL
}
start <- function(...){
    MCE[['MASTER']] <- NULL
    MCE$MASTER$complete <- TRUE
    MCE$MASTER$prevClick <- NA_integer_
    mirtCAT_preamble(df=df, shinyGUI=list(..., time_before_answer=0))
    MCE$MASTER$host_server <- TRUE
}
# run code within a session, where leave() and back() mimic the reports from the page
run <- function(code){
    ret <- NULL
    suppressMessages(shiny::testServer(mirtCAT:::server, {
        leave <- function(id) session$setInputs(mirtcat_switch=list(id=id, seconds=NULL))
        back <- function(id, seconds) session$setInputs(mirtcat_switch=list(id=id, seconds=seconds))
        page <- function() as.character(output$Main$html)
        session$setInputs(Next=0)
        eval(code)
        ret <<- getPerson()
    }))
    ret
}

test_that('window_switch inputs are validated', {
    on.exit(cleanup())
    gui <- function(...){
        start(...)
        MCE$MASTER$shinyGUI
    }
    expect_equal(gui()$window_switch, 'ignore')
    expect_equal(gui(window_switch='end', window_switch_max=2)$window_switch_max, 2)
    expect_error(gui(window_switch='stop'), 'window_switch must be')
    expect_error(gui(window_switch=TRUE), 'window_switch must be')
    expect_error(gui(window_switch='end', window_switch_max=-1), 'non-negative')
    expect_error(gui(window_switch='warn', window_switch_max=1), 'only used when')
    expect_error(gui(window_switch='warn', window_switch_msg='a'), 'length 2')
})

test_that('switches are recorded only while items are administered', {
    on.exit(cleanup())
    start(window_switch='record')
    res <- run(quote({
        leave(1)                     # first page
        session$setInputs(Next=1)
        back(1, 5)
        leave(2); back(2, 3.5)
        session$setInputs(Item.1='yes'); session$setInputs(Next=2)
        leave(3)
    }))
    expect_equal(res$window_switches$item, 1:2)
    expect_equal(res$window_switches$seconds, c(3.5, NA))
    expect_false(any(res$window_switches$ended_test))
    expect_s3_class(res$window_switches$time, 'POSIXct')
    expect_equal(nrow(summary(res)$window_switches), 2L)

    # nothing recorded
    start(window_switch='record')
    expect_equal(nrow(run(quote(session$setInputs(Next=1)))$window_switches), 0L)
    start()
    expect_null(run(quote({session$setInputs(Next=1); leave(1)}))$window_switches)
})

test_that('test ends after the allowed number of switches', {
    on.exit(cleanup())
    start(window_switch='end', window_switch_max=1, window_switch_msg=c('stay here', 'it is over'))
    res <- run(quote({
        session$setInputs(Next=1)
        session$setInputs(Item.1='no'); session$setInputs(Next=2)
        leave(1)
        expect_match(page(), 'Q2')
        back(1, 1)
        leave(2)
        expect_match(page(), 'it is over')
        back(2, 4)
        leave(3)                     # test is already over
    }))
    expect_equal(res$window_switches$ended_test, c(FALSE, TRUE))
    expect_equal(res$window_switches$seconds, c(1, 4))
    expect_equal(res$raw_responses, c('no', NA, NA))
})

test_that('switches are kept when a session is resumed', {
    tf <- tempfile(fileext='.rds')
    on.exit({cleanup(); unlink(tf)})
    start(window_switch='record', temp_file=tf)
    run(quote({session$setInputs(Next=1); leave(1); back(1, 2)}))
    start(window_switch='record', temp_file=tf)
    res <- run(quote({
        leave(1)                     # not resumed yet
        session$setInputs(Next=1)
        leave(2); back(2, 6)
    }))
    expect_equal(res$window_switches$seconds, c(2, 6))
})
