context('fix-sprt-multidim-type')

test_that('sprt_type switches between composite and per-dimension SPRT decisions', {
    set.seed(10)
    nitems <- 60
    a <- matrix(0, nitems, 2)
    a[1:30, 1] <- rlnorm(30, .2, .3)
    a[31:60, 2] <- rlnorm(30, .2, .3)
    mod <- generate.mirt_object(data.frame(a1 = a[, 1], a2 = a[, 2], d = rnorm(nitems)), '2PL')
    pat <- generate_pattern(mod, Theta = matrix(c(-2, 2), 1))

    # default: one whole-test decision
    res <- mirtCAT(mo = mod, local_pattern = pat, criteria = 'Drule',
                   design = list(sprt_lower = -.5, sprt_upper = .5))
    expect_equal(length(res$classification), 1L)
    res2 <- mirtCAT(mo = mod, local_pattern = pat, criteria = 'Drule',
                    design = list(sprt_lower = -.5, sprt_upper = .5, sprt_type = 'composite'))
    expect_equal(res$items_answered, res2$items_answered)

    # one decision per dimension
    res <- mirtCAT(mo = mod, local_pattern = pat, criteria = 'Drule',
                   design = list(sprt_lower = -.5, sprt_upper = .5, sprt_type = 'dimension'))
    expect_equal(res$classification, c('below cutoff', 'above cutoff'))
    expect_true(length(res$items_answered) < nitems)
    # items from both dimensions were needed to classify both dimensions
    expect_true(any(res$items_answered <= 30) && any(res$items_answered > 30))

    # per-dimension cut-offs
    res <- mirtCAT(mo = mod, local_pattern = pat, criteria = 'Drule',
                   design = list(sprt_lower = c(-3, 1), sprt_upper = c(-2.5, 1.5),
                                 sprt_type = 'dimension'))
    expect_equal(length(res$classification), 2L)

    # identical to the composite test for unidimensional models
    mod1 <- generate.mirt_object(data.frame(a1 = a[1:30, 1], d = rnorm(30)), '2PL')
    pat1 <- generate_pattern(mod1, Theta = matrix(1.5))
    r1 <- mirtCAT(mo = mod1, local_pattern = pat1, criteria = 'MI',
                  design = list(sprt_lower = -.5, sprt_upper = .5))
    r2 <- mirtCAT(mo = mod1, local_pattern = pat1, criteria = 'MI',
                  design = list(sprt_lower = -.5, sprt_upper = .5, sprt_type = 'dimension'))
    expect_equal(r1$items_answered, r2$items_answered)
    expect_equal(r1$classification, r2$classification)

    expect_error(mirtCAT(mo = mod, criteria = 'Drule', design_elements = TRUE,
                         design = list(sprt_lower = -.5, sprt_upper = .5, sprt_type = 'each')),
                 'sprt_type must be either')
})
