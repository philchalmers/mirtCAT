context('fix-excluded-bank-size')

test_that('excluded items are accounted for with preCAT and customStop_only', {
    set.seed(1)
    nitems <- 40
    pars <- data.frame(a1 = rlnorm(nitems, .2, .3), d = rnorm(nitems))
    mod <- generate.mirt_object(pars, '2PL')
    set.seed(2)
    pat <- generate_pattern(mod, Theta = matrix(0))

    # previously: 'Ran out of items to administer'
    res <- mirtCAT(mo = mod, local_pattern = pat, criteria = 'MI', start_item = 11,
                   preCAT = list(max_items = 5),
                   design = list(constraints = list(excluded = 1:10), min_SEM = .01))
    expect_equal(length(res$items_answered), 30L)
    expect_false(any(res$items_answered %in% 1:10))

    res <- mirtCAT(mo = mod, local_pattern = pat, criteria = 'MI', start_item = 11,
                   design = list(constraints = list(excluded = 1:10),
                                 customStop = function(design, person, test) FALSE,
                                 customStop_only = TRUE))
    expect_equal(length(res$items_answered), 30L)
    expect_false(any(res$items_answered %in% 1:10))
})
