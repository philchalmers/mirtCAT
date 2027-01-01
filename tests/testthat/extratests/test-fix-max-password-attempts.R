context('fix-max-password-attempts')

test_that('max_password_attempts is accepted and respected', {
    MCE <- mirtCAT:::.MCE
    on.exit({MCE[['MASTER']] <- MCE[['COMPLETED']] <- NULL; MCE$currentSessionName <- NULL})
    df <- data.frame(Question=LETTERS[1:3], Option.1='a', Option.2='b', Type='radio',
                     stringsAsFactors=FALSE)
    # number of failed attempts until the session is refused
    attempts <- function(...){
        MCE[['MASTER']] <- NULL
        MCE$MASTER$complete <- TRUE
        MCE$MASTER$prevClick <- NA_integer_
        mirtCAT_preamble(df=df, shinyGUI=list(password=data.frame('1234'), ...))
        MCE$MASTER$host_server <- TRUE
        n <- 0
        suppressMessages(shiny::testServer(mirtCAT:::server, {
            session$setInputs(Next=0)
            output$Main
            session$setInputs(PaSsWoRd='wrong')
            repeat {
                n <<- n + 1
                session$setInputs(Next=n)
                if(grepl('Please restart the application', as.character(output$Main$html)) || n > 9) break
            }
        }))
        n
    }
    expect_equal(attempts(), 3)
    # previously an invalid input
    expect_equal(attempts(max_password_attempts=5), 5)
    expect_equal(attempts(max_password_attempts=1L), 1)
})
