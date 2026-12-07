context('GUI-resume')

test_that('temp_file resumes at last administered adaptive item (issue #58)', {
    skip_if_not_installed('shiny')
    MCE <- mirtCAT:::.MCE
    on.exit({MCE[['MASTER']] <- MCE[['COMPLETED']] <- NULL; MCE$currentSessionName <- NULL})
    set.seed(1234)
    nitems <- 26
    pars <- data.frame(a1=1, d=runif(nitems, -3, 3))
    mod <- generate.mirt_object(pars, '2PL')
    df <- data.frame(Question=LETTERS, Option.1='a', Option.2='b', Option.3='c',
                     Option.4='d', Answer='a', Type='radio', stringsAsFactors=FALSE)
    tf <- tempfile(fileext='.rds')
    on.exit(unlink(tf), add=TRUE)
    start <- function(){
        MCE[['MASTER']] <- NULL
        MCE$MASTER$complete <- TRUE
        MCE$MASTER$prevClick <- NA_integer_
        mirtCAT_preamble(df=df, mo=mod, criteria='MI',
                         shinyGUI=list(temp_file=tf, time_before_answer=0))
        MCE$MASTER$host_server <- TRUE
    }
    shown <- function(html){
        m <- regmatches(html, regexpr('</head>\\s*[A-Z]\\s', html))
        gsub('</head>|\\s', '', m)
    }
    answer_wrong <- function(session){
        sn <- MCE$currentSessionName
        it <- mirtCAT:::last_item(MCE[[sn]]$person$items_answered)
        if(it > 0L)
            do.call(session$setInputs, setNames(list('b'), MCE[[sn]]$test@itemnames[it]))
    }

    # first session: answer incorrectly until 4 items have been administered
    start()
    suppressMessages(shiny::testServer(mirtCAT:::server, {
        session$setInputs(Next=0)
        for(k in 1:8){
            answer_wrong(session)
            session$setInputs(Next=k)
            output$Main
            if(sum(!is.na(MCE[[MCE$currentSessionName]]$person$items_answered)) == 4L) break
        }
    }))
    saved <- readRDS(tf)
    administered <- na.omit(saved$items_answered)
    expect_equal(length(administered), 4L)
    pending <- administered[4L]
    expect_true(pending != 4L) # adaptive item differs from sequential position

    # second session: should resume at the pending adaptive item
    start()
    suppressMessages(shiny::testServer(mirtCAT:::server, {
        session$setInputs(Next=0)
        output$Main
        session$setInputs(Next=1)
        expect_equal(shown(as.character(output$Main$html)), LETTERS[pending])
        expect_equal(MCE[[MCE$currentSessionName]]$item, pending)
        answer_wrong(session)
        session$setInputs(Next=2)
        output$Main
        person <- MCE[[MCE$currentSessionName]]$person
        expect_equal(person$responses[pending], 0L)
        expect_equal(sum(!is.na(person$items_answered)), 5L)
    }))
})
