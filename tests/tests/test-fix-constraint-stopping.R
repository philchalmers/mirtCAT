context('fix-constraint-stopping')

test_that('ordered sets that cross max_items finish and then stop', {
    set.seed(1)
    nitems <- 40
    pars <- data.frame(a1 = rlnorm(nitems, .2, .3), d = rnorm(nitems))
    mod <- generate.mirt_object(pars, '2PL')
    set.seed(2)
    pat <- generate_pattern(mod, Theta = matrix(0))

    # previously: 'Ran out of items to administer'
    res <- mirtCAT(mo = mod, local_pattern = pat, criteria = 'seq',
                   design = list(max_items = 5, min_SEM = .001,
                                 constraints = list(ordered = 4:8)))
    expect_equal(res$items_answered, 1:8)

    res <- mirtCAT(mo = mod, local_pattern = pat, criteria = 'seq',
                   design = list(max_items = 5, min_SEM = .001, allow_constrain_breaks = TRUE,
                                 constraints = list(ordered = 4:8)))
    expect_equal(res$items_answered, 1:5)
})

test_that('independent constraints do not block stopping when ordered sets exist', {
    set.seed(1)
    nitems <- 40
    pars <- data.frame(a1 = rlnorm(nitems, .2, .3), d = rnorm(nitems))
    mod <- generate.mirt_object(pars, '2PL')
    set.seed(2)
    pat <- generate_pattern(mod, Theta = matrix(0))
    res <- mirtCAT(mo = mod, local_pattern = pat, criteria = 'seq',
                   design = list(max_items = 3, min_SEM = .001,
                                 constraints = list(independent = c(3, 20), ordered = 30:32)))
    expect_equal(res$items_answered, 1:3)
})
