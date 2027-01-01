context('fix-gui-countdown')

test_that('max_time countdown is measured in seconds after the first minute', {
    MCE <- mirtCAT:::.MCE
    on.exit({MCE[['MASTER']] <- MCE[['COMPLETED']] <- NULL; MCE$currentSessionName <- NULL})
    df <- data.frame(Question=LETTERS[1:5], Option.1='a', Option.2='b', Type='radio',
                     stringsAsFactors=FALSE)
    MCE$MASTER$complete <- TRUE
    MCE$MASTER$prevClick <- NA_integer_
    mirtCAT_preamble(df=df, design=list(max_time=600))
    MCE$MASTER$host_server <- TRUE
    suppressMessages(shiny::testServer(mirtCAT:::server, {
        session$setInputs(Next=0)
        my <- MCE[[MCE$currentSessionName]]
        remaining <- function(elapsed){
            my$initial_start_time <- Sys.time() - elapsed
            session$elapse(1000)
            as.integer(regmatches(output$currentTime, gregexpr('[0-9]+', output$currentTime))[[1L]])
        }
        # previously 9 minutes and 59 seconds, and 9 minutes and 57 seconds
        expect_equal(remaining(90)[1L], 8L)
        expect_equal(remaining(200)[1L], 6L)
        expect_false(my$design@stop_now)
        # previously only stopped after 600 minutes
        expect_equal(remaining(605), c(0L, 0L))
        expect_true(my$design@stop_now)
    }))
})
