context('fix-precat-item-count')

test_that('preCAT administers max_items items and min_items is not double counted', {
    set.seed(1)
    nitems <- 40
    pars <- data.frame(a1 = rlnorm(nitems, .2, .3), d = rnorm(nitems))
    mod <- generate.mirt_object(pars, '2PL')
    pat <- generate_pattern(mod, Theta = matrix(0))

    # 5 sequential preCAT items followed by 10 CAT items
    res <- mirtCAT(mo = mod, local_pattern = pat, criteria = 'MI',
                   preCAT = list(max_items = 5, criteria = 'seq'),
                   design = list(max_items = 10))
    expect_equal(res$items_answered[1:5], 1:5)
    expect_false(res$items_answered[6] == 6L)
    expect_equal(length(res$items_answered), 15L)

    # loose SEM criteria: stop at 5 preCAT + 3 CAT items
    res <- mirtCAT(mo = mod, local_pattern = pat, criteria = 'MI',
                   preCAT = list(min_items = 2, max_items = 5, criteria = 'seq'),
                   design = list(min_items = 3, min_SEM = 5))
    expect_equal(length(res$items_answered), 8L)
})
