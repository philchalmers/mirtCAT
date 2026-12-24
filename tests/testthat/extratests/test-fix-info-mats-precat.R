context('fix-info-mats-precat')

test_that('multidimensional information matrices include the preCAT items', {
    set.seed(10)
    nitems <- 40
    a <- matrix(rlnorm(nitems * 2, .2, .3), ncol = 2)
    mod <- generate.mirt_object(data.frame(a1 = a[, 1], a2 = a[, 2], d = rnorm(nitems)), '2PL')
    pat <- generate_pattern(mod, Theta = matrix(c(0, 0), 1))
    CATdesign <- mirtCAT(mo = mod, criteria = 'Drule', design_elements = TRUE,
                         preCAT = list(max_items = 3, criteria = 'seq'))
    for(i in 1:3) CATdesign <- updateDesign(CATdesign, new_item = i, new_response = pat[i])
    theta <- CATdesign$person$thetas
    expected <- Reduce('+', lapply(1:3, function(i)
        mirtCAT:::FI(extract.item(mod, i), Theta = theta)))
    # previously the zero matrix until the first CAT item was answered
    expect_equal(CATdesign$person$info_thetas, expected)
})
