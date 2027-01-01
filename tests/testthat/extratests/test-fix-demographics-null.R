context('fix-demographics-null')

test_that('unanswered demographic inputs are stored as NA', {
    MCE <- mirtCAT:::.MCE
    on.exit({MCE[['MASTER']] <- MCE[['COMPLETED']] <- NULL; MCE$currentSessionName <- NULL})
    df <- data.frame(Question=LETTERS[1:3], Option.1='a', Option.2='b', Type='radio',
                     stringsAsFactors=FALSE)
    demographics <- list(shiny::textInput('occupation', 'Occupation'),
                         shiny::radioButtons('gender', 'Gender', c('M', 'F', 'Other'), 
                                             selected=character(0)),
                         shiny::numericInput('age', 'Age', value=NA))
    collect <- function(...){
        MCE[['MASTER']] <- NULL
        MCE$MASTER$complete <- TRUE
        MCE$MASTER$prevClick <- NA_integer_
        mirtCAT_preamble(df=df, shinyGUI=list(demographics=demographics, 
                                              demographics_inputIDs=c('occupation', 'gender', 'age')))
        MCE$MASTER$host_server <- TRUE
        ret <- NULL
        suppressMessages(shiny::testServer(mirtCAT:::server, {
            session$setInputs(Next=0)
            session$setInputs(Next=1)
            session$setInputs(...)
            session$setInputs(Next=2)
            output$Main
            ret <<- MCE[[MCE$currentSessionName]]$person$demographics
        }))
        ret
    }
    # previously an error when an input was NULL
    res <- collect(occupation='x', age=30)
    expect_equal(names(res), c('occupation', 'gender', 'age'))
    expect_equal(res$occupation, 'x')
    expect_true(is.na(res$gender))
    expect_equal(res$age, 30)
    expect_true(all(is.na(collect())))

    res <- collect(occupation='x', gender='F', age=30)
    expect_equal(as.list(res), list(occupation='x', gender='F', age=30))
})
