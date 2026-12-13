context('fix-not-scored-loglik')

test_that('not_scored items are excluded from the SPRT and MLWI likelihoods', {
    set.seed(1)
    nitems <- 40
    pars <- data.frame(a1 = rlnorm(nitems, .2, .3), d = rnorm(nitems))
    mod <- generate.mirt_object(pars, '2PL')

    CATdesign <- mirtCAT(mo = mod, criteria = 'seq', design_elements = TRUE,
                         design = list(sprt_lower = -.5, sprt_upper = .5,
                                       constraints = list(not_scored = 1:3)))
    for(i in 1:3) CATdesign <- updateDesign(CATdesign, new_item = i, new_response = 0L)
    LL <- mirtCAT:::personLogLik(CATdesign$person, CATdesign$test, matrix(c(-.5, .5)),
                                 not_scored = CATdesign$design@items_not_scored)
    # previously the unscored responses contributed a log-ratio of -1.66
    expect_equal(LL, c(0, 0))
    expect_equal(CATdesign$person$classify_decision, 'no decision')

    # MLWI with only unscored responses equals MLWI with no responses
    CATdesign2 <- mirtCAT(mo = mod, criteria = 'MLWI', design_elements = TRUE)
    crit0 <- computeCriteria(CATdesign2, criteria = 'MLWI')
    CATdesign2 <- mirtCAT(mo = mod, criteria = 'MLWI', design_elements = TRUE,
                          design = list(constraints = list(not_scored = 1:3)))
    for(i in 1:3) CATdesign2 <- updateDesign(CATdesign2, new_item = i, new_response = 0L)
    crit <- computeCriteria(CATdesign2, criteria = 'MLWI')
    expect_equal(crit[-(1:3)] / sum(crit[-(1:3)]), crit0[-(1:3)] / sum(crit0[-(1:3)]))
})
