context('clipboard')

test_that('clipboard use is recorded with the item being administered', {
    df <- data.frame(Question=c('Q1', 'Q2'), Type=c('text', 'textArea'), stringsAsFactors=FALSE)
    MCE <- mirtCAT:::.MCE
    on.exit({MCE[['MASTER']] <- MCE[['COMPLETED']] <- NULL; MCE$currentSessionName <- NULL})
    run <- function(...){
        MCE[['MASTER']] <- NULL
        MCE$MASTER$complete <- TRUE
        MCE$MASTER$prevClick <- NA_integer_
        mirtCAT_preamble(df=df, shinyGUI=list(..., time_before_answer=0))
        MCE$MASTER$host_server <- TRUE
        ret <- NULL
        suppressMessages(shiny::testServer(mirtCAT:::server, {
            clip <- function(action, text, characters = nchar(text))
                session$setInputs(mirtcat_clipboard=list(action=action, characters=characters,
                                                         text=text))
            session$setInputs(Next=0)
            clip('copy', 'first page')
            session$setInputs(Next=1)
            clip('copy', 'Q1')
            clip('paste', 'Q1')
            session$setInputs(Item.1='Q1'); session$setInputs(Next=2)
            clip('drop', 'line 1\nline 2', 20000)
            session$setInputs(Item.2='b'); session$setInputs(Next=3)
            clip('copy', 'last page')
            ret <<- getPerson()
        }))
        ret
    }
    res <- run(clipboard='record')
    expect_equal(res$clipboard$item, c(1L, 1L, 2L))
    expect_equal(res$clipboard$action, c('copy', 'paste', 'drop'))
    expect_equal(res$clipboard$text, c('Q1', 'Q1', 'line 1\nline 2'))
    expect_equal(res$clipboard$characters, c(2L, 2L, 20000L))
    expect_equal(nrow(summary(res)$clipboard), 3L)
    expect_equal(res$raw_responses, c('Q1', 'b'))
    expect_null(run()$clipboard)
    expect_false(any(res$clipboard$blocked))
    expect_error(run(clipboard=TRUE), 'clipboard must be')

    res <- run(clipboard='block')
    expect_equal(res$clipboard$blocked, c(FALSE, TRUE, TRUE))
})
