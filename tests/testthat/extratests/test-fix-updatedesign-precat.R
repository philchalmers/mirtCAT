context('fix-updatedesign-precat')

test_that('updateDesign() moves from the preCAT to the CAT stage', {
    set.seed(1)
    nitems <- 20
    pars <- data.frame(a1 = rlnorm(nitems, .2, .3), d = rnorm(nitems))
    mod <- generate.mirt_object(pars, '2PL')
    CATdesign <- mirtCAT(mo = mod, criteria = 'MI', design_elements = TRUE,
                         preCAT = list(max_items = 3, criteria = 'seq'))
    for(i in 1:2){
        CATdesign <- updateDesign(CATdesign, new_item = i, new_response = 1L)
        expect_equal(CATdesign$design@stage, 1L)
        expect_equal(findNextItem(CATdesign), i + 1L)
    }
    CATdesign <- updateDesign(CATdesign, new_item = 3, new_response = 0L)
    # previously remained in stage 1 with criteria = 'seq'
    expect_equal(CATdesign$design@stage, 2L)
    expect_equal(CATdesign$design@criteria, 'MI')
    expect_equal(findNextItem(CATdesign), findNextItem(CATdesign, criteria = 'MI'))
})
