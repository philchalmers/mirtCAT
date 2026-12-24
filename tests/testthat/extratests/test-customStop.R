context('customStop')

test_that('customStop additive and customStop_only modes', {
    set.seed(1234)
    nitems <- 50
    pars <- data.frame(a1=rlnorm(nitems, .2, .3), d=rnorm(nitems))
    mod <- generate.mirt_object(pars, '2PL')
    pats <- generate_pattern(mod, Theta=matrix(c(-1, 0, 1)))
    nadmin <- function(res) sapply(res, function(x) length(x$items_answered))

    never <- function(design, person, test) FALSE
    after7 <- function(design, person, test)
        sum(!is.na(extract.mirtCAT(person, 'items_answered'))) >= 7L
    always <- function(design, person, test) TRUE

    # default: built-in max_items still stops when customStop never returns TRUE
    res <- mirtCAT(mo=mod, local_pattern=pats, criteria='MI',
                   design=list(min_SEM=0, max_items=15, customStop=never))
    expect_equal(nadmin(res), rep(15L, 3))
    expect_false(any(sapply(res, function(x) x$terminated_early)))

    # default: built-in min_SEM still stops
    ref <- mirtCAT(mo=mod, local_pattern=pats, criteria='MI', design=list(min_SEM=.4))
    res <- mirtCAT(mo=mod, local_pattern=pats, criteria='MI',
                   design=list(min_SEM=.4, customStop=never))
    expect_equal(nadmin(res), nadmin(ref))

    # default: customStop can stop early
    res <- mirtCAT(mo=mod, local_pattern=pats, criteria='MI',
                   design=list(min_SEM=0, max_items=15, customStop=after7))
    expect_equal(nadmin(res), rep(7L, 3))
    expect_true(all(sapply(res, function(x) x$terminated_early)))

    # default: min_items respected
    res <- mirtCAT(mo=mod, local_pattern=pats, criteria='MI',
                   design=list(min_SEM=0, min_items=5, customStop=always))
    expect_equal(nadmin(res), rep(5L, 3))

    # customStop_only: max_items and min_items ignored
    res <- mirtCAT(mo=mod, local_pattern=pats, criteria='MI',
                   design=list(min_SEM=0, max_items=5, customStop=after7,
                               customStop_only=TRUE))
    expect_equal(nadmin(res), rep(7L, 3))
    res <- mirtCAT(mo=mod, local_pattern=pats, criteria='MI',
                   design=list(min_items=5, customStop=always, customStop_only=TRUE))
    expect_equal(nadmin(res), rep(1L, 3))
    # customStop_only: min_SEM ignored; stops when bank exhausted
    res <- mirtCAT(mo=mod, local_pattern=pats, criteria='MI',
                   design=list(min_SEM=.9, customStop=never, customStop_only=TRUE))
    expect_equal(nadmin(res), rep(nitems, 3))

    # updateDesign() path uses the same rules
    CATdesign <- mirtCAT(mo=mod, criteria='MI', design_elements=TRUE,
                         design=list(min_SEM=0, max_items=2, customStop=never))
    CATdesign <- updateDesign(CATdesign, new_item=1, new_response=1)
    expect_false(CATdesign$design@stop_now)
    CATdesign <- updateDesign(CATdesign, new_item=2, new_response=0)
    expect_true(CATdesign$design@stop_now)

    # input checks
    expect_error(mirtCAT(mo=mod, local_pattern=pats,
                         design=list(customStop_only=TRUE)), 'requires a customStop')
    expect_error(mirtCAT(mo=mod, local_pattern=pats,
                         design=list(customStop=never, customStop_only='yes')),
                 'single logical')
    expect_error(mirtCAT(mo=mod, local_pattern=pats[1,,drop=FALSE],
                         design=list(customStop=function(design, person, test) NA)),
                 'single TRUE or FALSE')
})
