context('fix-content-prop-names')

test_that('content_prop names must match the content categories', {
    set.seed(1)
    nitems <- 30
    pars <- data.frame(a1 = rlnorm(nitems, .2, .3), d = rnorm(nitems))
    mod <- generate.mirt_object(pars, '2PL')
    cont <- rep(c('A', 'B', 'C'), length.out = nitems)
    # previously these were silently accepted with NA proportions
    expect_error(mirtCAT(mo = mod, criteria = 'MI', design_elements = TRUE,
                         design = list(content = cont, content_prop = c(a = .2, B = .3, C = .5))),
                 'content_prop must be a named vector')
    expect_error(mirtCAT(mo = mod, criteria = 'MI', design_elements = TRUE,
                         design = list(content = cont, content_prop = c(B = .5, C = .5))),
                 'content_prop must be a named vector')
    expect_error(mirtCAT(mo = mod, criteria = 'MI', design_elements = TRUE,
                         design = list(content = cont, content_prop = c(.2, .3, .5))),
                 'content_prop must be a named vector')
    # any order of the names is fine
    CATdesign <- mirtCAT(mo = mod, criteria = 'MI', design_elements = TRUE,
                         design = list(content = cont, content_prop = c(C = .5, A = .2, B = .3)))
    expect_equal(CATdesign$design@content_prop, c(A = .2, B = .3, C = .5))
})
