context('fix-sympson-hetter')

test_that('Sympson-Hetter exposure control does not exhaust the item bank', {
    set.seed(1)
    nitems <- 40
    pars <- data.frame(a1 = rlnorm(nitems, .2, .3), d = rnorm(nitems))
    mod <- generate.mirt_object(pars, '2PL')
    set.seed(2)
    pat <- generate_pattern(mod, Theta = matrix(0))

    # previously: 'Ran out of items to administer'
    res <- mirtCAT(mo = mod, local_pattern = pat, criteria = 'MI',
                   design = list(exposure = rep(0, nitems), max_items = 3))
    expect_equal(length(res$items_answered), 3L)

    set.seed(3)
    res <- mirtCAT(mo = mod, local_pattern = pat, criteria = 'MI',
                   design = list(exposure = rep(.3, nitems), max_items = 25, min_SEM = .01))
    expect_equal(length(res$items_answered), 25L)
    expect_equal(length(unique(res$items_answered)), 25L)

    # items with exposure = 1 are always administered when selected
    set.seed(4)
    res1 <- mirtCAT(mo = mod, local_pattern = pat, criteria = 'MI',
                    design = list(exposure = rep(1, nitems), max_items = 10))
    res2 <- mirtCAT(mo = mod, local_pattern = pat, criteria = 'MI', design = list(max_items = 10))
    expect_equal(res1$items_answered, res2$items_answered)
})
