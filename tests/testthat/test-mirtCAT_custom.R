context('custom')

test_that('custom functions', {
    set.seed(1234)
    nitems <- 100
    pars <- data.frame(a1=rlnorm(nitems, .2, .3), d=rnorm(nitems))
    mod <- generate.mirt_object(pars, '2PL')
    Theta <- matrix(c(-1.5, 0, 1.5))
    pats <- generate_pattern(mod, Theta=Theta)

    # iteminfo() based selection reproduces criteria = 'MI'
    customMI <- function(design, person, test){
        wna <- extract.mirtCAT(person, 'items_in_bank')
        th <- extract.mirtCAT(person, 'thetas')
        info <- sapply(wna, function(i) iteminfo(extract.item(mod, i), th))
        wna[which.max(info)]
    }
    r1 <- mirtCAT(mo=mod, local_pattern=pats, criteria='MI', start_item=1,
                  design=list(max_items=20))
    r2 <- mirtCAT(mo=mod, local_pattern=pats, start_item=1,
                  design=list(max_items=20, customNextItem=customMI))
    for(i in 1:3){
        expect_equal(r1[[i]]$items_answered, r2[[i]]$items_answered)
        expect_equal(r1[[i]]$thetas, r2[[i]]$thetas)
    }

    # early termination via NA uses all administered items for final estimate
    customNA <- function(design, person, test){
        if(sum(!is.na(extract.mirtCAT(person, 'items_answered'))) >= 10L) return(NA)
        customMI(design, person, test)
    }
    r3 <- mirtCAT(mo=mod, local_pattern=pats, start_item=1,
                  design=list(customNextItem=customNA, min_SEM=0))
    for(i in 1:3){
        expect_equal(length(r3[[i]]$items_answered), 10L)
        sc <- r3[[i]]$scored_responses
        fs <- fscores(mod, response.pattern=sc, method='MAP')
        expect_equal(as.numeric(r3[[i]]$thetas), as.numeric(fs[,'F1']), tolerance=1e-4)
        expect_equal(nrow(r3[[i]]$thetas_history), 11L)
    }

    # extra named elements from customUpdateThetas are retained in person$state
    cuts <- c(-.5, .5)
    myUpdate <- function(design, person, test){
        mo <- extract.mirtCAT(test, 'mo')
        responses <- extract.mirtCAT(person, 'responses')
        tmp <- fscores(mo, response.pattern=responses, method='EAP')
        person$Update_thetas(tmp[,'F1'], tmp[,'SE_F1', drop=FALSE])
        p <- pnorm(cuts, tmp[,'F1'], tmp[,'SE_F1'])
        post_probs <- c(A=p[1], B=p[2]-p[1], C=1-p[2])
        old <- extract.mirtCAT(person, 'state')
        list(post_probs=post_probs, nupdates=if(is.null(old$nupdates)) 1L else old$nupdates + 1L)
    }
    seen <- new.env()
    seen$n <- 0L
    myStop <- function(design, person, test){
        state <- extract.mirtCAT(person, 'state')
        expect_true(!is.null(state$post_probs))
        seen$n <- seen$n + 1L
        max(state$post_probs) >= .85
    }
    r4 <- mirtCAT(mo=mod, local_pattern=pats, start_item=1, criteria='MI',
                  design=list(customUpdateThetas=myUpdate, customStop=myStop))
    expect_true(seen$n > 0L)
    for(i in 1:3){
        expect_equal(r4[[i]]$state$nupdates, length(r4[[i]]$items_answered))
        expect_true(max(r4[[i]]$state$post_probs) >= .85)
        expect_equal(sum(r4[[i]]$state$post_probs), 1)
    }

    # default scoring does not add a state element
    expect_null(r1[[1]]$state)

    # unnamed list returns are rejected
    badUpdate <- function(design, person, test) list(1)
    expect_error(mirtCAT(mo=mod, local_pattern=pats[1,,drop=FALSE], start_item=1,
                         design=list(customUpdateThetas=badUpdate, max_items=3)),
                 'must return a named list')
})

test_that('design inputs passed to mirtCAT() and seq with MI start', {
    a <- c(1.0889, 0.7613, 0.9268, 0.9623, 0.8624, 0.8233)
    b <- c(-2.3741, -3.6125, -2.3842, -2.2826, -2.0918, -1.2865)
    mod <- generate.mirt_object(data.frame(a1=a, d=-a*b), itemtype='2PL')
    set.seed(123)
    pat <- generate_pattern(mod, Theta=matrix(0))
    customMI <- function(design, person, test){
        wna <- extract.mirtCAT(person, 'items_in_bank')
        if(!length(wna)) return(NA)
        th <- extract.mirtCAT(person, 'thetas')
        info <- sapply(wna, function(i) iteminfo(extract.item(mod, i), th))
        wna[which.max(info)]
    }

    # design elements supplied at the top level are no longer silently ignored
    expect_error(mirtCAT(mo=mod, local_pattern=pat, start_item='MI',
                         customNextItem=customMI, design=list(max_items=6)),
                 'design = list')
    expect_error(mirtCAT(mo=mod, local_pattern=pat, max_items=6), 'max_items')

    # seq criteria with a non-sequential (MI) starting item administers all items
    res <- mirtCAT(mo=mod, local_pattern=pat, start_item='MI', method='EAP',
                   design=list(max_items=6))
    expect_equal(res$items_answered, c(6L, 1:5))

    # customNextItem within design reproduces criteria = 'MI'
    r1 <- mirtCAT(mo=mod, local_pattern=pat, start_item='MI', method='EAP',
                  criteria='MI', design=list(max_items=6))
    r2 <- mirtCAT(mo=mod, local_pattern=pat, start_item='MI', method='EAP',
                  design=list(max_items=6, customNextItem=customMI))
    expect_equal(r1$items_answered, r2$items_answered)
})
