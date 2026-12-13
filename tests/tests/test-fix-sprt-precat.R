context('fix-sprt-precat')

test_that('SPRT classification does not terminate the preCAT stage', {
    set.seed(1)
    nitems <- 40
    pars <- data.frame(a1 = rlnorm(nitems, .2, .3), d = rnorm(nitems))
    mod <- generate.mirt_object(pars, '2PL')
    pat <- matrix(0L, 1, nitems)
    res <- mirtCAT(mo = mod, local_pattern = pat, criteria = 'MI',
                   preCAT = list(max_items = 10, criteria = 'seq'),
                   design = list(sprt_lower = -.5, sprt_upper = .5))
    # previously stopped after 5 items, inside the preCAT stage
    expect_true(length(res$items_answered) > 10L)
    expect_equal(res$items_answered[1:9], 1:9)
    expect_equal(res$classification, 'below cutoff')

    # consistent with the CI classification rule
    res2 <- mirtCAT(mo = mod, local_pattern = pat, criteria = 'MI',
                    preCAT = list(max_items = 10, criteria = 'seq'),
                    design = list(classify = 0, classify_CI = .9))
    expect_true(length(res2$items_answered) > 10L)
})
