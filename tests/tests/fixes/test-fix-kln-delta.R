context('fix-kln-delta')

test_that('KLn and IKLn use a delta that decreases with the number of items', {
    set.seed(1)
    nitems <- 20
    pars <- data.frame(a1 = rlnorm(nitems, .2, .3), d = rnorm(nitems))
    mod <- generate.mirt_object(pars, '2PL')
    CATdesign <- mirtCAT(mo = mod, criteria = 'KLn', design_elements = TRUE,
                         design = list(KL_delta = 0.5))
    for(i in 1:4)
        CATdesign <- updateDesign(CATdesign, new_item = i, new_response = i %% 2)
    n <- 4
    # KLn with delta = KL_delta / sqrt(n) is equivalent to KL with that delta
    kln <- computeCriteria(CATdesign, criteria = 'KLn')
    CATdesign$design@KL_delta <- 0.5 / sqrt(n)
    kl <- computeCriteria(CATdesign, criteria = 'KL')
    expect_equal(kln, kl)
    iklnP <- computeCriteria(CATdesign, criteria = 'IKL')
    CATdesign$design@KL_delta <- 0.5
    ikln <- computeCriteria(CATdesign, criteria = 'IKLn')
    expect_equal(ikln, iklnP)

    # a start item based on KLn (no responses) is well defined
    CATdesign <- mirtCAT(mo = mod, criteria = 'KLn', design_elements = TRUE, start_item = 'KLn')
    expect_true(is.finite(CATdesign$design@start_item))
})
