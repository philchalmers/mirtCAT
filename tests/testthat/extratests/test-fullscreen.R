context('fullscreen')

df <- data.frame(Question=c('Q1', 'Q2'), Option.1='yes', Option.2='no', Type='radio',
                 stringsAsFactors=FALSE)

test_that('fullscreen input is validated', {
    MCE <- mirtCAT:::.MCE
    on.exit(MCE[['MASTER']] <- NULL)
    gui <- function(...){
        mirtCAT_preamble(df=df, shinyGUI=list(...))
        MCE$MASTER$shinyGUI
    }
    expect_identical(gui()$fullscreen, FALSE)
    expect_identical(gui(fullscreen=TRUE)$fullscreen, TRUE)
    expect_identical(gui(fullscreen=TRUE, close_button='Fermer')$close_button, 'Fermer')
    expect_error(gui(fullscreen=NA), 'must be TRUE, FALSE')
    expect_error(gui(fullscreen=1), 'must be TRUE, FALSE')
    expect_error(gui(fullscreen=c(TRUE, FALSE)), 'must be TRUE, FALSE')
})

test_that('browser is located, with an informative error otherwise', {
    f1 <- tempfile(); f2 <- tempfile()
    file.create(f1, f2)
    on.exit(unlink(c(f1, f2)))
    find <- mirtCAT:::findKioskBrowser
    expect_equal(find(TRUE, c('', tempfile(), f1, f2)), f1)
    expect_equal(find(f2), normalizePath(f2))
    expect_error(find(TRUE, c('', tempfile())), 'none could be located')
    expect_error(find(tempfile()), 'cannot be located')
    expect_error(find(tempdir()), 'cannot be located')
    # fails before a session is started
    expect_error(mirtCAT(df, shinyGUI=list(fullscreen=tempfile())), 'cannot be located')
    expect_type(mirtCAT:::kioskBrowsers(), 'character')
})

test_that('close button only appears on the last page of local full-screen sessions', {
    skip_if_not_installed('shiny')
    MCE <- mirtCAT:::.MCE
    on.exit({MCE[['MASTER']] <- MCE[['COMPLETED']] <- NULL; MCE$currentSessionName <- NULL})
    lastpage <- function(fullscreen, host_server){
        MCE[['MASTER']] <- NULL
        MCE$MASTER$complete <- TRUE
        MCE$MASTER$prevClick <- NA_integer_
        mirtCAT_preamble(df=df, shinyGUI=list(fullscreen=fullscreen, time_before_answer=0))
        MCE$MASTER$host_server <- host_server
        pages <- character()
        suppressMessages(shiny::testServer(mirtCAT:::server, {
            session$setInputs(Next=0)
            pages <<- as.character(output$Main$html)
            for(k in 1:4){
                if(k == 2) session$setInputs(Item.1='yes')
                if(k == 3) session$setInputs(Item.2='yes')
                session$setInputs(Next=k)
                pages <<- c(pages, as.character(output$Main$html))
                if(MCE[[MCE$currentSessionName]]$STOP) break
            }
        }))
        expect_match(tail(pages, 1L), 'successfully completed')
        grepl('mirtcat-close', pages)
    }
    shown <- lastpage(TRUE, FALSE)
    expect_true(tail(shown, 1L))
    expect_false(any(head(shown, -1L)))
    expect_false(any(lastpage(FALSE, FALSE)))
    expect_false(any(lastpage(TRUE, TRUE)))
})
