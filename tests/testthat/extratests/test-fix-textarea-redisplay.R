context('fix-textarea-redisplay')

test_that('typed text is kept when an item is displayed again', {
    MCE <- mirtCAT:::.MCE
    on.exit({MCE[['MASTER']] <- MCE[['COMPLETED']] <- NULL; MCE$currentSessionName <- NULL})
    for(type in c('text', 'textArea')){
        df <- data.frame(Question=LETTERS[1:3], Type=type, stringsAsFactors=FALSE)
        MCE[['MASTER']] <- NULL
        MCE$MASTER$complete <- TRUE
        MCE$MASTER$prevClick <- NA_integer_
        # answered too quickly, therefore the same item is displayed again
        mirtCAT_preamble(df=df, shinyGUI=list(time_before_answer=1000))
        MCE$MASTER$host_server <- TRUE
        suppressMessages(shiny::testServer(mirtCAT:::server, {
            session$setInputs(Next=0)
            session$setInputs(Next=1)
            session$setInputs(Item.1='my long answer')
            session$setInputs(Next=2)
            # previously empty for textArea
            expect_match(as.character(output$Main$html), 'my long answer', info=type)
            # the input is renamed each time the item is displayed again
            session$setInputs(`1.TeMpInTeRnAlItem.1`='my longer answer')
            session$setInputs(Next=3)
            expect_match(as.character(output$Main$html), 'my longer answer', info=type)
        }))
    }
})
