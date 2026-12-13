context('fix-delta-thetas-not-scored')

test_that('not_scored items do not trigger the delta_thetas stopping rule', {
    set.seed(1)
    nitems <- 40
    pars <- data.frame(a1 = rlnorm(nitems, .2, .3), d = rnorm(nitems))
    mod <- generate.mirt_object(pars, '2PL')
    set.seed(2)
    pat <- generate_pattern(mod, Theta = matrix(0))
    res0 <- mirtCAT(mo = mod, local_pattern = pat, criteria = 'seq',
                    design = list(delta_thetas = 0.01))
    res <- mirtCAT(mo = mod, local_pattern = pat, criteria = 'seq',
                   design = list(delta_thetas = 0.01, constraints = list(not_scored = 3)))
    # previously terminated immediately after the unscored item 3
    expect_true(length(res$items_answered) > 3L)
    expect_true(length(res0$items_answered) > 3L)
})
