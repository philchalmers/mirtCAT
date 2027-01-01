context('fix-resume-precat')

MCE <- mirtCAT:::.MCE
cleanup <- function(){
    MCE[['MASTER']] <- MCE[['COMPLETED']] <- NULL
    MCE$currentSessionName <- NULL
}
set.seed(1)
nitems <- 20
mod <- generate.mirt_object(data.frame(a1=rlnorm(nitems, .2, .3), d=rnorm(nitems)), '2PL')
df <- data.frame(Question=paste0('Q', 1:nitems), Option.1='a', Option.2='b', Answer='a',
                 Type='radio', stringsAsFactors=FALSE)

# run a session until n items have been administered, or until it ends. Returns the session 
run <- function(temp_file, n = Inf, ...){
    MCE[['MASTER']] <- NULL
    MCE$MASTER$complete <- TRUE
    MCE$MASTER$prevClick <- NA_integer_
    mirtCAT_preamble(df=df, mo=mod, criteria='MI', ...,
                     shinyGUI=list(temp_file=temp_file, time_before_answer=0))
    MCE$MASTER$host_server <- TRUE
    ret <- NULL
    suppressMessages(shiny::testServer(mirtCAT:::server, {
        my <- MCE[[MCE$currentSessionName]]
        session$setInputs(Next=0)
        for(k in 1:50){
            item <- mirtCAT:::last_item(my$person$items_answered)
            if(item > 0L && !my$resume_file)
                do.call(session$setInputs, setNames(list(c('a', 'b')[item %% 2 + 1]), 
                                                    my$test@itemnames[item]))
            session$setInputs(Next=k)
            output$Main
            if(my$STOP || sum(!is.na(my$person$items_answered)) >= n) break
        }
        ret <<- list(design=my$design, items=as.integer(na.omit(my$person$items_answered)),
                     finished=my$STOP)
    }))
    ret
}

test_that('sessions resumed after the preCAT stage continue in the CAT stage', {
    tf <- tempfile(fileext='.rds')
    on.exit({cleanup(); unlink(tf)})
    args <- list(preCAT=list(max_items=3, criteria='seq'), design=list(min_items=4, max_items=6, min_SEM=.01))
    full <- do.call(run, c(list(tf), args))
    expect_true(full$finished)
    expect_equal(length(full$items), 9L)

    # interrupted in the preCAT stage, on its last item, and in the CAT stage
    for(n in c(2, 3, 4, 7)){
        first <- do.call(run, c(list(tf, n=n), args))
        expect_false(first$finished)
        expect_equal(first$items, full$items[1:n])
        # previously never left the preCAT stage when n > 3, giving the remaining items in sequence
        second <- do.call(run, c(list(tf), args))
        expect_true(second$finished, info=paste(n))
        expect_equal(second$items, full$items, info=paste(n))
        for(what in c('stage', 'criteria', 'method', 'min_items', 'max_items'))
            expect_equal(slot(second$design, what), slot(full$design, what), info=paste(n, what))
        expect_false(file.exists(tf))
    }
})

test_that('unordered sets keep their order in resumed sessions', {
    tf <- tempfile(fileext='.rds')
    on.exit({cleanup(); unlink(tf)})
    design <- list(constraints=list(unordered=1:12), max_items=12)
    first <- run(tf, n=6, design=design, start_item=1)
    second <- run(tf, n=7, design=design, start_item=1)
    expect_equal(second$design@constraints, first$design@constraints)
})

test_that('the preCAT stage ends when max_items has been exceeded', {
    x <- mirtCAT(mo=mod, criteria='MI', design_elements=TRUE, 
                 preCAT=list(max_items=3, criteria='seq'))
    design <- mirtCAT:::Next.stage(x$design, person=x$person, test=x$test, item=2L)
    expect_equal(design@stage, 1L)
    # previously only when equal to max_items
    design <- mirtCAT:::Next.stage(x$design, person=x$person, test=x$test, item=5L)
    expect_equal(design@stage, 2L)
    expect_equal(design@criteria, 'MI')
})
