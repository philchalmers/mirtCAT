context('shadow-testing')

# two-dimensional bank with cross-loadings and three content domains
make_bank <- function(nitems, seed = 1){
    set.seed(seed)
    a <- matrix(rlnorm(nitems*2, .1, .3), nitems)
    a[1:nitems %% 3 == 1, 2] <- 0
    a[1:nitems %% 3 == 2, 1] <- 0
    generate.mirt_object(data.frame(a1=a[,1], a2=a[,2], d=rnorm(nitems)), '2PL',
                         latent_covariance = matrix(c(1, .5, .5, 1), 2))
}
nitems <- 60
mod <- make_bank(nitems)
content <- rep(c('A', 'B', 'C'), each=20)
set.seed(2)
Theta <- mirt:::mirt_rmvnorm(8, sigma=matrix(c(1, .5, .5, 1), 2))
pats <- generate_pattern(mod, Theta=Theta)

test_that('every test satisfies the content, enemy, set, and user constraints', {
    bounds <- rbind(C=c(2, 3), A=c(5, 8), B=c(2, 12))   # order should not matter
    constr_fun <- function(design, person, test){
        lhs <- matrix(0, 1, 60)
        lhs[1, 41:60] <- 1:20
        data.frame(lhs, '<=', 25)
    }
    enemies <- list(independent=c(1, 5, 9, 13), independent=21:30)
    res <- mirtCAT(mo=mod, local_pattern=pats, criteria='DPrule',
                   design=list(max_items=12, content=content, constr_fun=constr_fun,
                               constraints=c(enemies, list(ordered=c(33, 31, 35), excluded=c(2, 40))),
                               shadow=list(content_bounds=bounds)))
    for(x in res){
        items <- x$items_answered
        expect_equal(length(items), 12L)
        expect_false(anyDuplicated(items) > 0)
        counts <- table(factor(content[items], c('A', 'B', 'C')))
        expect_true(all(counts >= bounds[names(counts), 1] & counts <= bounds[names(counts), 2]))
        for(set in enemies) expect_true(sum(items %in% set) <= 1)
        expect_true(sum((1:20)[items[items > 40] - 40]) <= 25)
        expect_false(any(c(2, 40) %in% items))
        loc <- match(c(33, 31, 35), items)
        expect_true(all(is.na(loc)) || all(diff(loc) == 1))
        # administered items stay in each shadow test, and the last test is the one administered
        for(i in seq_along(x$shadow$tests)){
            expect_equal(length(x$shadow$tests[[i]]), 12L)
            expect_true(all(items[seq_len(i)] %in% x$shadow$tests[[i]]))
        }
        expect_equal(x$shadow$tests[[12]], sort(items))
    }

    # the heuristic content balancing input is translated to bounds
    res <- mirtCAT(mo=mod, local_pattern=pats, criteria='DPrule',
                   design=list(max_items=10, content=content, shadow=TRUE,
                               content_prop=c(A=.5, B=.25, C=.25)))
    for(x in res){
        counts <- table(factor(content[x$items_answered], c('A', 'B', 'C')))
        expect_equal(counts[['A']], 5)
        expect_true(all(counts[c('B', 'C')] %in% 2:3))
    }
})

test_that('ordered sets are administered completely', {
    # the set must be used to satisfy the content bounds
    bounds <- rbind(A=c(0, 12), B=c(3, 3), C=c(0, 12))
    res <- mirtCAT(mo=mod, local_pattern=pats, criteria='DPrule',
                   design=list(max_items=6, content=content,
                               constraints=list(ordered=c(33, 31, 35), excluded=setdiff(21:40, c(31, 33, 35))),
                               shadow=list(content_bounds=bounds)))
    for(x in res){
        loc <- match(c(33, 31, 35), x$items_answered)
        expect_equal(diff(loc), c(1, 1))
    }
})

test_that('without constraints the usual selections are obtained', {
    # when unconstrained the best item is always in the shadow test
    for(crit in c('DPrule', 'TPrule', 'APrule', 'KL')){
        r1 <- mirtCAT(mo=mod, local_pattern=pats, criteria=crit, start_item=crit,
                      design=list(max_items=8, min_items=8))
        r2 <- mirtCAT(mo=mod, local_pattern=pats, criteria=crit,
                      design=list(max_items=8, shadow=TRUE))
        for(i in seq_along(r1)){
            expect_equal(r1[[i]]$items_answered, r2[[i]]$items_answered)
            expect_equal(r1[[i]]$thetas, r2[[i]]$thetas)
        }
    }
})

test_that('shadow tests match a complete enumeration', {
    small <- make_bank(12, seed=3)
    cont <- rep(c('A', 'B'), each=6)
    des <- mirtCAT(mo=small, criteria='DPrule', design_elements=TRUE, start_item=8,
                   design=list(max_items=5, content=cont, constraints=list(independent=c(1, 7, 9)),
                               shadow=list(content_bounds=rbind(A=c(3, 3), B=c(2, 2)))))
    des <- updateDesign(des, new_item=8, new_response=1)
    obj <- computeCriteria(des, criteria='DPrule')
    all_tests <- combn(12, 5)
    ok <- apply(all_tests, 2, function(x)
        8 %in% x && sum(x <= 6) == 3 && sum(c(1, 7, 9) %in% x) <= 1)
    value <- apply(all_tests, 2, function(x) sum(obj[setdiff(x, 8)]))
    best <- setdiff(all_tests[, ok][, which.max(value[ok])], 8)
    expect_setequal(findNextItem(des, all_index=TRUE), best)
    expect_equal(findNextItem(des), best[which.max(obj[best])])
    expect_equal(findNextItem(des, objective=unname(obj)), best[which.max(obj[best])])
})

test_that('item exposure', {
    set.seed(10)
    pat <- generate_pattern(mod, Theta=mirt:::mirt_rmvnorm(60, sigma=diag(2)))

    # eligibility probabilities of 0 and 1
    exposure <- rep(1, nitems)
    exposure[1:30] <- 0
    res <- mirtCAT(mo=mod, local_pattern=pat[1:5, ], criteria='DPrule',
                   design=list(max_items=8, exposure=exposure, shadow=TRUE))
    for(x in res) expect_true(all(x$items_answered > 30) && !x$shadow$relaxed)

    # constraints take priority when no shadow test exists for the eligible items
    res <- mirtCAT(mo=mod, local_pattern=pat[1:5, ], criteria='DPrule',
                   design=list(max_items=8, exposure=exposure, content=content,
                               shadow=list(content_bounds=rbind(A=c(4, 4), B=c(2, 2), C=c(2, 2)))))
    for(x in res){
        expect_equal(as.vector(table(content[x$items_answered])), c(4, 2, 2))
        expect_true(x$shadow$relaxed)
    }

    # target rate
    rate <- function(res) max(tabulate(unlist(lapply(res, function(x) x$items_answered)), nitems))/length(res)
    r1 <- mirtCAT(mo=mod, local_pattern=pat, criteria='DPrule', design=list(max_items=8, shadow=TRUE))
    r2 <- mirtCAT(mo=mod, local_pattern=pat, criteria='DPrule',
                  design=list(max_items=8, shadow=list(exposure_max=.3)))
    expect_true(rate(r1) > .6)
    # target plus three standard errors
    expect_true(rate(r2) < .3 + 3*sqrt(.3*.7/60))

    # sample from the best items
    res <- mirtCAT(mo=mod, local_pattern=pat[1:20, ], criteria='DPrule',
                   design=list(max_items=8, exposure=rep(3, nitems), shadow=TRUE))
    first <- sapply(res, function(x) x$items_answered[1])
    expect_equal(length(unique(first)), 3L)
})

test_that('start items, stopping rules, and unidimensional tests', {
    bounds <- rbind(A=c(3, 3), B=c(3, 3), C=c(2, 2))
    res <- mirtCAT(mo=mod, local_pattern=pats, criteria='DPrule', start_item=45,
                   design=list(max_items=8, content=content, shadow=list(content_bounds=bounds)))
    for(x in res){
        expect_equal(x$items_answered[1], 45L)
        expect_equal(as.vector(table(content[x$items_answered])), c(3, 3, 2))
    }

    # early termination only when min_items is supplied
    res <- mirtCAT(mo=mod, local_pattern=pats, criteria='DPrule',
                   design=list(max_items=10, min_items=3, min_SEM=.9, shadow=TRUE))
    expect_true(all(sapply(res, function(x) length(x$items_answered)) == 3L))

    set.seed(1)
    uni <- generate.mirt_object(data.frame(a1=rlnorm(30, .2, .3), d=rnorm(30)), '2PL')
    pat <- generate_pattern(uni, Theta=matrix(c(-1, 1)))
    res <- mirtCAT(mo=uni, local_pattern=pat, criteria='MI',
                   design=list(max_items=6, content=rep(c('A', 'B'), 15),
                               shadow=list(content_bounds=rbind(A=c(4, 4), B=c(2, 2)))))
    for(x in res) expect_equal(sum(x$items_answered %% 2), 4)
})

test_that('invalid inputs', {
    run <- function(..., criteria='DPrule', start_item=criteria, preCAT=list())
        mirtCAT(mo=mod, local_pattern=pats, criteria=criteria, start_item=start_item,
                preCAT=preCAT, design=list(...))
    expect_error(run(shadow=TRUE), 'max_items')
    expect_error(run(max_items=5, shadow='yes'), 'shadow must be')
    expect_error(run(max_items=5, shadow=list(rmax=.2)), 'only supports')
    expect_error(run(max_items=5, shadow=TRUE, customNextItem=function(design, person, test) 1),
                 'customNextItem')
    expect_error(run(max_items=5, shadow=TRUE, preCAT=list(max_items=3)), 'preCAT')
    expect_error(run(max_items=5, content=content, shadow=list(content_bounds=rbind(A=c(1, 2)))),
                 'one named row')
    expect_error(run(max_items=5, shadow=list(exposure_max=.05)), 'too small')
    # infeasible constraints are found before the session starts
    expect_error(run(max_items=5, content=content,
                     shadow=list(content_bounds=rbind(A=c(4, 5), B=c(4, 5), C=c(0, 5)))),
                 'No shadow test')
    expect_error(run(max_items=5, content=content, start_item=1,
                     shadow=list(content_bounds=rbind(A=c(0, 0), B=c(0, 5), C=c(0, 5)))),
                 'No shadow test')
})

test_that('shadow testing in the GUI', {
    skip_if_not_installed('shiny')
    MCE <- mirtCAT:::.MCE
    on.exit({MCE[['MASTER']] <- MCE[['COMPLETED']] <- NULL; MCE$currentSessionName <- NULL})
    df <- data.frame(Question=paste0('Q', 1:nitems), Option.1='a', Option.2='b', Answer='a',
                     Type='radio', stringsAsFactors=FALSE)
    bounds <- rbind(A=c(1, 1), B=c(2, 2), C=c(2, 2))
    MCE[['MASTER']] <- NULL
    MCE$MASTER$complete <- TRUE
    MCE$MASTER$prevClick <- NA_integer_
    mirtCAT_preamble(df=df, mo=mod, criteria='DPrule', shinyGUI=list(time_before_answer=0),
                     design=list(max_items=5, content=content, exposure=rep(.5, nitems),
                                 shadow=list(content_bounds=bounds)))
    MCE$MASTER$host_server <- TRUE
    # each hosted session draws its own eligible items
    run_session <- function(){
        MCE$currentSessionName <- NULL
        person <- NULL
        suppressMessages(shiny::testServer(mirtCAT:::server, {
            session$setInputs(Next=0)
            for(k in 1:12){
                sn <- MCE$currentSessionName
                it <- mirtCAT:::last_item(MCE[[sn]]$person$items_answered)
                if(it > 0L)
                    do.call(session$setInputs, setNames(list('b'), MCE[[sn]]$test@itemnames[it]))
                session$setInputs(Next=k)
                output$Main
                person <<- MCE[[sn]]$person
                if(MCE[[sn]]$design@stop_now) break
            }
        }))
        person
    }
    set.seed(1)
    p1 <- run_session()
    p2 <- run_session()
    for(p in list(p1, p2)){
        items <- as.integer(na.omit(p$items_answered))
        expect_equal(as.vector(table(content[items])), c(1, 2, 2))
        expect_true(all(p$shadow$eligible[items]))
    }
    expect_false(identical(p1$shadow$eligible, p2$shadow$eligible))
    expect_error(mirtCAT_preamble(df=df, mo=mod, criteria='DPrule',
                                  design=list(max_items=5, shadow=list(exposure_max=.5))),
                 'off-line')
})
