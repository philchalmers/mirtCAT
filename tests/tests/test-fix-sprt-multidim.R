context('fix-sprt-multidim')

test_that('SPRT classification works for multidimensional tests', {
    set.seed(10)
    nitems <- 40
    a <- matrix(rlnorm(nitems * 2, .2, .3), ncol = 2)
    mod <- generate.mirt_object(data.frame(a1 = a[, 1], a2 = a[, 2], d = rnorm(nitems)), '2PL')
    pat <- generate_pattern(mod, Theta = matrix(c(-1.5, -1.5), 1))
    # previously: "'length = 2' in coercion to 'logical(1)'"
    res <- mirtCAT(mo = mod, local_pattern = pat, criteria = 'Drule',
                   design = list(sprt_lower = c(-.5, -.5), sprt_upper = c(.5, .5)))
    expect_true(res$classification %in% c('below cutoff', 'above cutoff'))
    expect_equal(res$classify_values, c(-.5, -.5, .5, .5))
    expect_true(length(res$items_answered) < nitems)

    # log-likelihood ratio evaluated at the hypothesized points
    CATdesign <- mirtCAT(mo = mod, criteria = 'Drule', design_elements = TRUE,
                         design = list(sprt_lower = -.5, sprt_upper = .5))
    for(i in 1:3) CATdesign <- updateDesign(CATdesign, new_item = i, new_response = 0L)
    LL <- sapply(c(-.5, .5), function(th) sum(sapply(1:3, function(i)
        log(probtrace(extract.item(mod, i), matrix(c(th, th), 1))[1]))))
    expect_equal(as.vector(mirtCAT:::personLogLik(CATdesign$person, CATdesign$test,
                                                     matrix(c(.5, .5), 1)) -
                     mirtCAT:::personLogLik(CATdesign$person, CATdesign$test,
                                            matrix(c(-.5, -.5), 1))), LL[2] - LL[1])

    expect_error(mirtCAT(mo = mod, criteria = 'Drule', design_elements = TRUE,
                         design = list(sprt_lower = c(-1, 0, 1), sprt_upper = 1)),
                 'length 1 or nfact')
    expect_error(mirtCAT(mo = mod, criteria = 'Drule', design_elements = TRUE,
                         design = list(sprt_lower = -1)), 'must both be supplied')
})
