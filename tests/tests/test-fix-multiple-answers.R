context('fix-multiple-answers')

df <- data.frame(Question = letters[1:4], Option.1 = '1', Option.2 = '2', Option.3 = '3',
                 Type = 'checkbox', Answer.1 = '1', Answer.2 = c('2', '2', NA, NA),
                 stringsAsFactors = FALSE)

test_that('off-line runs accept items with several answers', {
    # previously: 'the condition has length > 1'
    res <- mirtCAT(df, local_pattern = matrix(c('2', '3', '1', '2'), 1))
    expect_equal(res$scored_responses, c(1, 0, 1, 0))

    expect_error(generate_pattern(generate.mirt_object(data.frame(a1 = rep(1, 4), d = 0), '2PL'),
                                  Theta = 0, df = df),
                 'Only one correct answer is supported')
})

test_that('GUI scores items with several answers', {
    MCE <- get('.MCE', asNamespace('mirtCAT'))
    on.exit(MCE$MASTER <- NULL)
    mirtCAT_preamble(df = df, shinyGUI = list(firstpage = list(), begin_message = '',
                                              time_before_answer = 0))
    MCE$MASTER$host_server <- TRUE
    suppressMessages(shiny::testServer(mirtCAT:::server, {
        session$setInputs(Next = 0)
        session$setInputs(Item.1 = c('1', '2'), Next = 1)
        session$setInputs(Item.2 = c('1', '3'), Next = 2)
        session$setInputs(Item.3 = '1', Next = 3)
        person <- MCE[[sessionName]]$person
        expect_equal(person$responses[1:3], c(2L, 1L, 1L))
        expect_equal(person$raw_responses[1:3], c('1; 2', '1; 3', '1'))
        expect_equal(person$items_answered[1:4], 1:4)
    }))
})
