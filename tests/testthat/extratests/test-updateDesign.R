context('updateDesign')

test_that('updateDesign validates new_response (issue #55)', {
    set.seed(1)
    nitems <- 10
    pars <- data.frame(a1 = rlnorm(nitems, .2, .3), d = rnorm(nitems))
    mod <- generate.mirt_object(pars, itemtype = '2PL')
    CATdesign <- mirtCAT(mo = mod, criteria = 'MI', design_elements = TRUE,
                         start_item = 2)
    expect_error(updateDesign(CATdesign, new_item = 2, new_response = 2),
                 'new_response for item 2 must be an integer between 0 and 1')
    expect_error(updateDesign(CATdesign, new_item = 2, new_response = -1),
                 'new_response for item 2')
    expect_error(updateDesign(CATdesign, new_item = 2, new_response = .5),
                 'new_response for item 2')
    out <- updateDesign(CATdesign, new_item = 2, new_response = 1)
    expect_equal(out$person$responses[2], 1L)
    expect_equal(out$person$items_answered[1], 2L)
    out <- updateDesign(out, new_item = 5, new_response = 0)
    expect_equal(out$person$responses[5], 0L)
})
